module Tender.App
  ( Updated
  , init
  , keyMessage
  , locationText
  , update
  ) where

import Prelude

import Data.Monoid (guard)

import Data.Array (cons, drop, elem, filter, head, length, null, snoc, uncons)
import Data.Bifunctor (lmap)
import Data.String (trim)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))
import Flame (Update)
import Tender.Api (createSession, decide, findPlaces, getRestaurants, heartbeat, joinSession, setCeiling, setCraving, setPlace, setVibe, undo)
import Tender.Swipe (flyOut)
import Tender.Swipe as Swipe
import Tender.Browser (LocationProblem(..), confirmLeave, existingSession, geolocation, leaveField, reload, rememberSession, rememberUser, rememberedUser, shareLink, startNewSession, tabHidden, vibrate)
import Tender.Types (Restaurant)
import Tender.Effects (after, copiedFor, errorText, failed, firstHeartbeat, orFail, perform, placeChangedFor, pollEvery, pollVibe, retryLater, savedVibe, seconds, shareInvite, swipeFailed, toastFor, toastSlide)
import Tender.Message (Message(..))
import Tender.Model (Lobby, Model(..), NoLocation, Screen(..), Sheet(..), Swiper, canUndo, likedFirst, locOf, markMatched, newLobby, newMatches, newPicker, newSwiper, pickerOf, remember, sheetOpen, tidy, toPlace, toggle, unsaved, withPicker, withoutDetails)

-- | The next model, and the effects that send `update` more messages
type Updated = Tuple Model (Array (Aff (Maybe Message)))

-- | What went wrong finding the user's location, and what they can do
locationText :: LocationProblem -> String
locationText = case _ of
  Blocked -> "Location is blocked for this site. Allow it from the icon at the left of the address bar, then try again."
  DeviceOff -> "Your browser allows Tender to see your location, but your device isn't sharing it with the browser. Turn on location for your browser in your device's settings."
  NotAllowed -> "Tender didn't get permission to see your location. Try again and allow it when your browser asks."
  Unavailable -> "Your device couldn't work out where you are."
  TimedOut -> "Finding your location took too long."
  Unsupported -> "This browser can't share your location with Tender."

-- | Fly the card in front off to its side and send the decision on it
swipeCard :: Swiper -> Restaurant -> Boolean -> Updated
swipeCard swiper r liked =
  let
    decision = { id: r.id, liked }
  in
    Active swiper { waiting = true } (Swiping r) /\
      [ do
          liftEffect $ flyOut (if liked then Swipe.Right else Swipe.Left)
          decide swiper.user r.id liked <#> Just <<< either (swipeFailed decision) (Decided decision)
      ]

-- | Show the next restaurant, or say there are none left
advance :: Swiper -> Updated
advance swiper = case uncons swiper.upcoming of
  Nothing -> Active swiper { returned = Nothing } NoneLeft /\ []
  Just { head, tail } -> Active swiper { upcoming = tail, photo = 0, sheet = withoutDetails swiper.sheet, returned = Nothing } (Swiping head) /\ []

-- | Mention a match over whatever screen follows
withToast :: Restaurant -> Updated -> Model
withToast m (shown /\ _) = case shown of
  Active s screen -> Active s { toast = Just { match: m, leaving: false } } screen
  other -> other

-- | What a key does, if anything. Escape closes whatever is on top: in the
-- | lobby the big QR code, then the place lookup, then the vibe box; while
-- | swiping the match screen, then a sheet. Undo and the arrow keys don't
-- | reach past an open sheet.
keyMessage :: Model -> String -> Maybe Message
keyMessage model key = case model, key of
  InLobby lobby, "Escape"
    | lobby.bigQR -> Just ToggleQR
    | isJust lobby.picker -> Just ClosePicker
    | lobby.vibeOpen -> Just CloseVibe
  Active _ (Matched _), "Escape" -> Just Continue
  Active swiper _, "Escape" -> closing <$> swiper.sheet
  Active swiper _, _ | sheetOpen swiper -> Nothing
  Active _ _, "Backspace" -> Just Undo
  Active _ _, "z" -> Just Undo
  Active _ (Swiping _), "ArrowRight" -> Just Like
  Active _ (Swiping _), "ArrowLeft" -> Just Dislike
  _, _ -> Nothing

-- | The message that closes the sheet
closing :: Sheet -> Message
closing = case _ of
  MatchesSheet -> ToggleMatches
  SessionSheet -> ToggleSession
  DetailsSheet -> ToggleDetails

-- | Initial state of the app
init :: Model
init = Loading

-- | `update` is called to handle events
update :: Update Model Message
update model = case model, _ of
  _, FailedToLoad e -> ServerError e /\ []
  _, KeyPressed key -> maybe (model /\ []) (update model) (keyMessage model key)
  _, Retry -> model /\ [ perform reload ]
  _, NewSession -> model /\
    [ liftEffect do
        leave <- confirmLeave
        when leave startNewSession
        pure Nothing
    ]
  _, DetermineSession -> model /\
    [ Just <$> do
        found <- liftEffect existingSession
        session <- maybe createSession (pure <<< Right) found
        case session of
          Left e -> pure $ failed e
          Right s -> liftEffect do
            rememberSession s
            JoinSession s <$> shareLink s
    ]
  _, JoinSession session link ->
    InLobby (newLobby session link) /\ [ pollVibe session ]
  _, Started session user located ->
    let
      loc = either (const Nothing) Just located
      -- Only reached when nobody else in the session has a location either
      noLocation problem e = LocationFailed session user problem (errorText e)
    in
      Active (newSwiper session user loc) Fetching
        /\
          [ Just <<< either (either noLocation (const failed) located) Loaded <$> getRestaurants user loc Nothing
          , after firstHeartbeat Heartbeat
          ]
  _, LocationFailed session user problem serverSaid ->
    NeedLocation { session, user, message: locationText problem <> " " <> serverSaid, picker: Nothing } /\ []
  _, ClosePicker -> withPicker model (const Nothing) /\ []
  _, PlaceQuery q -> withPicker model (map _ { query = q }) /\ []
  _, FindPlaces -> case pickerOf model of
    -- The backend says if it's too short or long, as it checks anyway
    Just p | not p.searching ->
      withPicker model (map _ { searching = true, problem = Nothing })
        /\ [ Just <<< PlacesFound <<< lmap errorText <$> findPlaces (trim p.query) ]
    _ -> model /\ []
  _, PlacesFound found ->
    withPicker model (map \p -> either (\e -> p { searching = false, problem = Just e }) (\fs -> p { searching = false, results = Just fs }) found) /\ []
  InLobby lobby, message -> inLobby lobby message
  NeedLocation n, message -> needingLocation n message
  Active swiper screen, message -> inSession swiper screen message
  -- Anything else is a stale message, e.g. from a double click
  _, _ -> model /\ []

-- | Waiting in the lobby: the vibe, the place, the invite, then starting
inLobby :: Lobby -> Message -> Updated
inLobby lobby@{ session, link, vibe } = case _ of
  -- The lobby checks the vibe every few seconds so everyone sees the same
  -- chips, and stops once swiping starts. A place someone else changed is
  -- pointed out for a few seconds, except on the first check, which only
  -- brings what the lobby already had.
  VibePolled v ->
    let
      changed = not (null lobby.vibe.choices) && v.place /= lobby.vibe.place
    in
      InLobby lobby { vibe = v, placeChanged = changed || lobby.placeChanged }
        /\ ([ after pollEvery PollVibe ] <> if changed then [ after placeChangedFor PlaceSeen ] else [])
  PlaceSeen -> InLobby lobby { placeChanged = false } /\ []
  PollVibe -> InLobby lobby /\ [ pollVibe session ]
  VibeSaved v -> InLobby lobby { vibe = v } /\ []
  ToggleChip id | not lobby.vibe.locked ->
    let
      chosen = if elem id lobby.vibe.chips then filter (_ /= id) lobby.vibe.chips else snoc lobby.vibe.chips id
    in
      InLobby lobby { vibe = lobby.vibe { chips = chosen } }
        /\ [ setVibe lobby.session chosen <#> savedVibe ]
  -- Shared like the chips: shown at once, then saved
  SetCeiling most | not lobby.vibe.locked ->
    InLobby lobby { vibe = lobby.vibe { ceiling = most } }
      /\ [ setCeiling lobby.session most <#> savedVibe ]
  -- The vibe box: tapping in shows the chips as suggestions. The craving is
  -- saved on Enter, Done or Start swiping, not on every keystroke, and the
  -- lobby's regular check leaves what's being typed alone.
  --
  -- Picking a suggestion stands in for typing it. The typed text was only
  -- filtering the suggestions, so it goes, and so does the keyboard: on
  -- iPhones tapping a button leaves the cursor in the box.
  PickChip id | not lobby.vibe.locked ->
    let
      picked /\ effects = inLobby lobby { draft = "" } (ToggleChip id)
    in
      picked /\ (effects <> [ perform (leaveField "vibe-box") ])
  OpenVibe | not lobby.vibe.locked && not lobby.vibeOpen ->
    InLobby lobby { vibeOpen = true, draft = fromMaybe "" lobby.vibe.craving } /\ []
  DraftCraving typed -> InLobby lobby { draft = typed } /\ []
  SaveCraving | unsaved lobby ->
    InLobby lobby { vibe = lobby.vibe { craving = tidy lobby.draft } }
      /\ [ setCraving lobby.session lobby.draft <#> savedVibe ]
  CloseVibe ->
    let
      saved /\ effects = inLobby lobby SaveCraving
    in
      case saved of
        InLobby l -> InLobby l { vibeOpen = false } /\ (effects <> [ perform (leaveField "vibe-box") ])
        other -> other /\ effects
  ShareInvite -> InLobby lobby /\ [ shareInvite (pure link) ]
  LinkCopied ->
    InLobby lobby { copied = true } /\ [ after copiedFor HideCopied ]
  HideCopied -> InLobby lobby { copied = false } /\ []
  ToggleQR -> InLobby lobby { bigQR = not lobby.bigQR } /\ []
  -- Join the session and find where to search from: the chosen place, or
  -- the user's location. Without either the user still joins and gets the
  -- session's location. A craving still being typed is saved first, so the
  -- search uses it.
  StartSwiping -> InLobby lobby /\
    [ do
        when (unsaved lobby) $ void $ setCraving session lobby.draft
        located <- maybe geolocation (pure <<< Right <<< locOf) vibe.place
        returning <- liftEffect $ rememberedUser session
        joined <- joinSession session returning
        case joined of
          Right u -> liftEffect (rememberUser session u) $> Just (Started session u located)
          Left e -> pure $ Just $ failed e
    ]
  -- Choosing where the group is eating, from the lobby or when there's no location
  OpenPicker | not lobby.vibe.locked -> InLobby lobby { picker = Just newPicker } /\ []
  ChoosePlace f | not lobby.vibe.locked ->
    let
      place = toPlace f
    in
      InLobby lobby { picker = Nothing, vibe = lobby.vibe { place = Just place } }
        /\ [ setPlace lobby.session (Just place) <#> savedVibe ]
  ClearPlace | not lobby.vibe.locked ->
    InLobby lobby { picker = Nothing, vibe = lobby.vibe { place = Nothing } }
      /\ [ setPlace lobby.session Nothing <#> savedVibe ]
  _ -> InLobby lobby /\ []

-- | Joined, but with nowhere to search from yet
needingLocation :: NoLocation -> Message -> Updated
needingLocation n@{ session, user } = case _ of
  RetryLocation ->
    Loading /\ [ Just <<< Started session user <$> geolocation ]
  OpenPicker -> NeedLocation n { picker = Just newPicker } /\ []
  -- Nobody has a location yet, so the session isn't locked and this sticks
  ChoosePlace f ->
    let
      place = toPlace f
    in
      Loading /\ [ setPlace session (Just place) $> Just (Started session user (Right (locOf place))) ]
  _ -> NeedLocation n /\ []

-- | Swiping, or between cards
inSession :: Swiper -> Screen -> Message -> Updated
inSession swiper screen = case screen, _ of
  -- Inviting more people from the session sheet once swiping
  _, ShareInvite -> Active swiper screen /\ [ shareInvite (liftEffect (shareLink swiper.session)) ]
  _, LinkCopied ->
    Active swiper { copied = true } screen /\ [ after copiedFor HideCopied ]
  _, HideCopied -> Active swiper { copied = false } screen /\ []
  Fetching, Loaded found ->
    advance swiper
      { upcoming = likedFirst found.othersLiked found.restaurants
      , othersLiked = found.othersLiked
      , vibe = found.vibe
      , craving = found.craving
      , ceiling = found.ceiling
      , radius = found.radius
      , maxRadius = found.maxRadius
      }
  _, Widened found ->
    let
      grown = swiper
        { upcoming = swiper.upcoming <> likedFirst found.othersLiked found.restaurants
        , othersLiked = found.othersLiked <> swiper.othersLiked
        , radius = found.radius
        , maxRadius = found.maxRadius
        , widening = false
        }
    in
      case screen of
        NoneLeft -> advance grown
        _ -> Active grown screen /\ []
  (Swiping r), SearchFurther | swiper.radius < swiper.maxRadius && not swiper.widening ->
    Active swiper { widening = true } (Swiping r) /\ [ Just <<< orFail Widened <$> getRestaurants swiper.user swiper.loc (Just swiper.radius) ]
  NoneLeft, SearchFurther | swiper.radius < swiper.maxRadius ->
    Active swiper Fetching /\ [ Just <<< orFail Loaded <$> getRestaurants swiper.user swiper.loc (Just swiper.radius) ]
  (Swiping r), Like -> swipeCard swiper r true
  (Swiping r), Dislike -> swipeCard swiper r false
  -- Ignored if it's late and the card has already gone, so a doubled response can't skip one
  (Swiping r), Decided d answer | r.id == d.id ->
    let
      liked = if d.liked then cons r swiper.liked else swiper.liked
      swipe = { restaurant: r, liked: d.liked, matched: d.liked && elem r.id answer.matches }
      { new, swiper: next } = newMatches answer.matches swiper { upcoming = likedFirst answer.othersLiked swiper.upcoming, othersLiked = answer.othersLiked, liked = liked, people = answer.people, history = remember swipe swiper.history, waiting = false }
    in
      -- Celebrate the first match, newest first; later ones get a toast so
      -- swiping isn't interrupted. Any others are in the list of matches.
      case head new of
        Just m
          | null swiper.matches -> Active next (Matched m) /\ [ perform vibrate ]
          | otherwise -> withToast m (advance next) /\ [ perform vibrate, after toastFor (HideToast m.id) ]
        Nothing -> advance next
  -- Late, but who's here and how far along is still news
  _, Decided _ answer -> Active swiper { people = answer.people, waiting = false } screen /\ []
  -- The card has already flown off, so carry on with the next and keep trying
  -- quietly. Only a vanished session is worth stopping for.
  _, NotSent d ->
    let
      queued = swiper { unsent = snoc swiper.unsent d, waiting = false }
      retry = guard (null swiper.unsent) [ retryLater ]
    in
      case screen of
        Swiping r | r.id == d.id ->
          let
            next = queued { liked = if d.liked then cons r queued.liked else queued.liked, history = remember { restaurant: r, liked: d.liked, matched: false } queued.history }
            shown /\ effects = advance next
          in
            shown /\ (effects <> retry)
        _ -> Active queued screen /\ retry
  _, RetryUnsent -> case head swiper.unsent of
    Nothing -> Active swiper screen /\ []
    Just d -> Active swiper screen /\
      [ decide swiper.user d.id d.liked >>= either (const retryLater) (const (pure (Just Resent))) ]
  _, Resent ->
    Active swiper { unsent = drop 1 swiper.unsent } screen /\ if length swiper.unsent > 1 then [ pure (Just RetryUnsent) ] else []
  (Swiping r), NextPhoto ->
    Active swiper { photo = min (swiper.photo + 1) (max 0 (length r.photos - 1)) } (Swiping r) /\ []
  (Swiping r), ToggleDetails ->
    Active swiper { sheet = toggle DetailsSheet swiper.sheet } (Swiping r) /\ []
  (Swiping r), PreviousPhoto ->
    Active swiper { photo = max 0 (swiper.photo - 1) } (Swiping r) /\ []
  -- Taking back the newest swipe. Not optimistic: the card comes back once
  -- the server has forgotten the decision.
  _, Undo | canUndo swiper screen -> case head swiper.history of
    Just swipe -> Active swiper { waiting = true } screen /\
      [ undo swiper.user swipe.restaurant.id <#> Just <<< Undid swipe <<< either (const Nothing) Just ]
    Nothing -> Active swiper screen /\ []
  -- Taken back: the card in front goes back on the pile, and the swiped one
  -- comes back from the side it left
  _, Undid swipe (Just r) | r.undone ->
    let
      pile = case screen of
        Swiping current -> cons current swiper.upcoming
        _ -> swiper.upcoming
    in
      Active
        swiper
          { upcoming = pile
          , history = drop 1 swiper.history
          , liked = filter (\l -> l.id /= swipe.restaurant.id) swiper.liked
          , othersLiked = r.othersLiked
          , people = r.people
          , waiting = false
          , returned = Just swipe
          , photo = 0
          , sheet = withoutDetails swiper.sheet
          }
        (Swiping swipe.restaurant)
        /\ []
  -- It made a match after all, since someone else liked it meanwhile: it
  -- stays, and the match is news
  _, Undid _ (Just r) ->
    let
      { new, swiper: next } = newMatches r.matches swiper { history = markMatched swiper.history, people = r.people, othersLiked = r.othersLiked, waiting = false }
    in
      case head new of
        Just m -> Active next { toast = Just { match: m, leaving: false } } screen /\ [ perform vibrate, after toastFor (HideToast m.id) ]
        Nothing -> Active next screen /\ []
  _, Undid _ Nothing -> Active swiper { waiting = false } screen /\ []
  (Matched _), Continue -> advance swiper
  -- One loop for the whole session, started with it. Skipped while the page
  -- is hidden, so a phone in a pocket shows as away; a failed heartbeat just
  -- waits for the next.
  _, Heartbeat -> Active swiper screen /\
    [ do
        hidden <- liftEffect tabHidden
        if hidden then after (seconds swiper.heartbeatIn) Heartbeat
        else Just <<< HeardBack <<< either (const Nothing) Just <$> heartbeat swiper.user
    ]
  -- Out of cards, new matches are celebrated here; while swiping, each
  -- decision brings them instead
  _, HeardBack heard ->
    let
      -- The backend says when to come back; after a failure, the last it said
      withPeople = maybe swiper (\h -> swiper { people = h.people, heartbeatIn = h.next }) heard
      { new, swiper: next } = case screen, heard of
        NoneLeft, Just h -> newMatches h.matches withPeople
        _, _ -> { new: [], swiper: withPeople }
      again = after (seconds next.heartbeatIn) Heartbeat
    in
      case head new of
        Just m -> Active next (Matched m) /\ [ perform vibrate, again ]
        Nothing -> Active next screen /\ [ again ]
  -- Slides away first, then goes; a newer toast is left alone
  _, HideToast id | map (\t -> t.match.id) swiper.toast == Just id ->
    Active swiper { toast = map _ { leaving = true } swiper.toast } screen /\ [ after toastSlide (ToastGone id) ]
  _, ToastGone id | map (\t -> t.match.id) swiper.toast == Just id ->
    Active swiper { toast = Nothing } screen /\ []
  _, ToggleSession ->
    Active swiper { sheet = toggle SessionSheet swiper.sheet } screen /\ []
  _, DismissWarning ->
    Active swiper { warningDismissed = true } screen /\ []
  _, ToggleMatches ->
    Active swiper { sheet = toggle MatchesSheet swiper.sheet } screen /\ []
  _, _ -> Active swiper screen /\ []
