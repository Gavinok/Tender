-- | A session once swiping has started: the deck, swipes and undo, matches,
-- | who's here, and the sheets over the cards
module Tender.App.Session
  ( inSession
  ) where

import Prelude

import Data.Array (cons, drop, elem, filter, head, length, notElem, null, snoc, uncons)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Monoid (guard)
import Data.Tuple.Nested ((/\))
import Tender.Effects (Effect(..), Updated, reportShown, retryEvery, seconds, toastFor, toastSlide, undoFor, vibeNewsFor)
import Tender.Message (Message(..), SessionMessage(..))
import Tender.Model (DraftStatus(..), Model(..), Screen(..), Searching(..), Sheet(..), Swiper, VibeNews(..), Wanted, changed, cravingField, editable, loadingDraft, newsRev, reloading, canUndo, draftOf, likedFirst, markMatched, newMatches, remember, toggle, withoutDetails)
import Tender.Types (Restaurant, Revision)
import Tender.Vibe (Chip)

-- | Fly the card in front off to its side and send the decision on it
swipeCard :: Swiper -> Restaurant -> Boolean -> Updated
swipeCard swiper r liked =
  let
    decision = { id: r.id, liked }
  in
    Active swiper { outbox { waiting = true } } (Swiping r) /\ [ SendSwipe swiper.user decision ]

-- | What the group asked for, as a search or a change of vibe reports it
wantedOf :: ∀ r. { vibe :: Array Chip, craving :: Maybe String, ceiling :: Maybe Int, rev :: Revision | r } -> Wanted
wantedOf { vibe, craving, ceiling, rev } = { vibe, craving, ceiling, rev }

-- | Show the next restaurant, or say there are none left. As the cards run
-- | low, get more at the same radius while there are more.
advance :: Swiper -> Updated
advance swiper = topUp case uncons swiper.upcoming of
  Nothing -> Active swiper { returned = Nothing } NoneLeft /\ []
  Just { head, tail } -> Active swiper { upcoming = tail, photo = 0, sheet = withoutDetails swiper.sheet, returned = Nothing } (Swiping head) /\ []

-- | Get more once this few cards are left, so they're there before the last
lowOnCards :: Int
lowOnCards = 5

-- | Ask for more if the cards are running low and there are more to get
topUp :: Updated -> Updated
topUp = case _ of
  Active s screen /\ effects
    | s.reach.more && isNothing s.searching && length s.upcoming < lowOnCards ->
        Active s { searching = Just GettingMore } screen /\ (effects <> [ GetMore s.user s.loc ])
  other -> other

-- | Where the search reached, as a search reports it
reachOf :: ∀ r. { radius :: Number, maxRadius :: Number, more :: Boolean | r } -> { radius :: Number, maxRadius :: Number, more :: Boolean }
reachOf { radius, maxRadius, more } = { radius, maxRadius, more }

-- | Mention a match over whatever screen follows
withToast :: Restaurant -> Updated -> Model
withToast m (shown /\ _) = case shown of
  Active s screen -> Active s { toast = Just { match: m, leaving: false } } screen
  other -> other

-- | Swiping, or between cards. A case per message, so the compiler checks
-- | each is handled; each says which screens it applies to.
inSession :: Swiper -> Screen -> SessionMessage -> Updated
inSession swiper screen = case _ of
  Loaded found -> case screen of
    Fetching ->
      advance swiper
        { upcoming = likedFirst found.othersLiked found.restaurants
        , othersLiked = found.othersLiked
        , wanted = wantedOf found
        , reach = reachOf found
        }
    _ -> unchanged []
  Widened found
    -- Searched with a vibe that has since changed: those places don't fit
    | stale found -> Active swiper { searching = afterWidening } screen /\ []
    | otherwise ->
        let
          grown = swiper
            { upcoming = swiper.upcoming <> likedFirst found.othersLiked found.restaurants
            , othersLiked = found.othersLiked <> swiper.othersLiked
            , reach = reachOf found
            , searching = afterWidening
            }
        in
          case screen of
            NoneLeft -> advance grown
            _ -> Active grown screen /\ []
  -- Someone changed the vibe. The card in front stays until it's swiped;
  -- the rest are from the new search, which leaves out ones already decided.
  Reloaded found
    | stale found -> Active swiper { searching = afterReloading } screen /\ []
    | otherwise ->
        let
          fresh = likedFirst found.othersLiked found.restaurants
          upcoming = case screen of
            Swiping r -> filter (\x -> x.id /= r.id) fresh
            _ -> fresh
          -- Said in the news, as a change can bring this person few or none
          brought = { places: length upcoming, afterThis: isSwiping screen }
          next = swiper
            { upcoming = upcoming
            , othersLiked = found.othersLiked
            , wanted = wantedOf found
            , reach = reachOf found
            , searching = afterReloading
            , vibeNews = Just news
            }
          -- This person's own change can be undone, so it stays up longer
          news = case swiper.searching of
            Just (Reloading (Just own)) | own.rev == found.rev -> YouChanged found.rev own.before brought
            _ -> TheyChanged found.rev brought
          heard = [ After (if isYours news then undoFor else vibeNewsFor) (Session (VibeNewsSeen found.rev)) ]
        in
          case screen of
            Swiping _ -> topUp (Active next screen /\ heard)
            Matched _ -> topUp (Active next screen /\ heard)
            _ -> map (_ <> heard) (advance next)
  -- The cards stay as they are; the revision wasn't taken, so the next
  -- heartbeat searches again
  ReloadFailed ->
    Active swiper { searching = afterReloading } screen
      /\ [ reportShown here "/api/restaurants" "Couldn't search again with the new vibe" ]
  -- Behind what's left, leaving out any already in the cards. From before
  -- the vibe changed or the search widened, they don't fit now.
  GotMore found
    | stale found || found.radius /= swiper.reach.radius -> Active swiper { searching = afterGettingMore } screen /\ []
    | otherwise ->
        let
          held = map _.id swiper.upcoming <> case screen of
            Swiping r -> [ r.id ]
            _ -> []
          grown = swiper
            { upcoming = swiper.upcoming <> likedFirst found.othersLiked (filter (\r -> notElem r.id held) found.restaurants)
            , othersLiked = found.othersLiked
            , reach = reachOf found
            , searching = afterGettingMore
            }
        in
          case screen of
            NoneLeft -> advance grown
            _ -> topUp (Active grown screen /\ [])
  -- Searching further is the next step instead
  MoreFailed ->
    Active swiper { searching = afterGettingMore, reach { more = false } } screen
      /\ [ reportShown here "/api/restaurants" "Couldn't get more restaurants" ]
  -- Left alone if the vibe changed again since
  VibeNewsSeen rev
    | map newsRev swiper.vibeNews == Just rev -> Active swiper { vibeNews = Nothing } screen /\ []
    | otherwise -> unchanged []
  SearchFurther -> case screen of
    Swiping r | swiper.reach.radius < swiper.reach.maxRadius && isNothing swiper.searching ->
      Active swiper { searching = Just Widening } (Swiping r) /\ [ Widen swiper.user swiper.loc swiper.reach.radius ]
    NoneLeft | swiper.reach.radius < swiper.reach.maxRadius ->
      Active swiper Fetching /\ [ SearchPast swiper.user swiper.loc swiper.reach.radius ]
    _ -> unchanged []
  Like -> case screen of
    Swiping r -> swipeCard swiper r true
    _ -> unchanged []
  Dislike -> case screen of
    Swiping r -> swipeCard swiper r false
    _ -> unchanged []
  Decided d answer -> case screen of
    Swiping r | r.id == d.id ->
      let
        liked = if d.liked then cons r swiper.liked else swiper.liked
        swipe = { restaurant: r, liked: d.liked, matched: d.liked && elem r.id answer.matches }
        { new, swiper: next } = newMatches answer.matches swiper { upcoming = likedFirst answer.othersLiked swiper.upcoming, othersLiked = answer.othersLiked, liked = liked, presence { people = answer.people }, history = remember swipe swiper.history, outbox { waiting = false } }
      in
        -- Celebrate the first match, newest first; later ones get a toast so
        -- swiping isn't interrupted. Any others are in the list of matches.
        case head new of
          Just m
            | null swiper.matches -> Active next (Matched m) /\ [ Vibrate ]
            | otherwise -> withToast m (advance next) /\ [ Vibrate, After toastFor (Session (HideToast m.id)) ]
          Nothing -> advance next
    -- Late, and the card has already gone, so a doubled response can't skip
    -- one. Who's here and how far along is still news.
    _ -> Active swiper { presence { people = answer.people }, outbox { waiting = false } } screen /\ []
  -- The card has already flown off, so carry on with the next and keep trying
  -- quietly. Only a vanished session is worth stopping for.
  NotSent d ->
    let
      queued = swiper { outbox { unsent = snoc swiper.outbox.unsent d, waiting = false } }
      retry = guard (null swiper.outbox.unsent) [ After retryEvery (Session RetryUnsent) ]
      notSent = reportShown here "/api/decision" "A swipe couldn't be sent"
    in
      case screen of
        Swiping r | r.id == d.id ->
          let
            next = queued { liked = if d.liked then cons r queued.liked else queued.liked, history = remember { restaurant: r, liked: d.liked, matched: false } queued.history }
            shown /\ effects = advance next
          in
            shown /\ (effects <> retry <> [ notSent ])
        _ -> Active queued screen /\ (retry <> [ notSent ])
  RetryUnsent -> case head swiper.outbox.unsent of
    Just d -> unchanged [ Resend swiper.user d ]
    Nothing -> unchanged []
  -- On to the next unsent swipe, if there is one
  Resent -> inSession swiper { outbox { unsent = drop 1 swiper.outbox.unsent } } screen RetryUnsent
  NextPhoto -> case screen of
    Swiping r -> Active swiper { photo = min (swiper.photo + 1) (max 0 (length r.photos - 1)) } screen /\ []
    _ -> unchanged []
  PreviousPhoto -> case screen of
    Swiping _ -> Active swiper { photo = max 0 (swiper.photo - 1) } screen /\ []
    _ -> unchanged []
  -- Taking back the newest swipe. Not optimistic: the card comes back once
  -- the server has forgotten the decision.
  Undo -> case head swiper.history of
    Just swipe | canUndo swiper screen -> Active swiper { outbox { waiting = true } } screen /\ [ TakeBack swiper.user swipe ]
    _ -> unchanged []
  Undid swipe (Just r)
    -- Taken back: the card in front goes back on the pile, and the swiped
    -- one comes back from the side it left
    | r.undone ->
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
              , presence { people = r.people }
              , outbox { waiting = false }
              , returned = Just swipe
              , photo = 0
              , sheet = withoutDetails swiper.sheet
              }
            (Swiping swipe.restaurant)
            /\ []
    -- It made a match after all, since someone else liked it meanwhile: it
    -- stays, and the match is news
    | otherwise ->
        let
          { new, swiper: next } = newMatches r.matches swiper { history = markMatched swiper.history, presence { people = r.people }, othersLiked = r.othersLiked, outbox { waiting = false } }
        in
          case head new of
            Just m -> Active next { toast = Just { match: m, leaving: false } } screen /\ [ Vibrate, After toastFor (Session (HideToast m.id)) ]
            Nothing -> Active next screen /\ []
  Undid _ Nothing -> Active swiper { outbox { waiting = false } } screen /\ []
  Continue -> case screen of
    Matched _ -> advance swiper
    _ -> unchanged []
  -- One loop for the whole session, started with it. Skipped while the page
  -- is hidden, so a phone in a pocket shows as away; a failed heartbeat just
  -- waits for the next.
  Heartbeat -> unchanged [ SendHeartbeat swiper.user swiper.presence.heartbeatIn ]
  -- Out of cards, new matches are celebrated here; while swiping, each
  -- decision brings them instead
  HeardBack heard ->
    let
      -- The backend says when to come back; after a failure, the last it said
      withPeople = maybe swiper (\h -> swiper { presence { people = h.people, heartbeatIn = h.next }, changesLeft = Just h.vibeChangesLeft }) heard
      { new, swiper: next } = case screen, heard of
        NoneLeft, Just h -> newMatches h.matches withPeople
        _, _ -> { new: [], swiper: withPeople }
      again = After (seconds next.presence.heartbeatIn) (Session Heartbeat)
      -- Someone changed the vibe since the cards came: search with it,
      -- unless that search is already on its way
      changed = case heard of
        Just h -> h.vibeRev > swiper.wanted.rev && not (reloading swiper.searching)
        Nothing -> false
      latest = if changed then next { searching = Just (Reloading Nothing) } else next
      searchAgain = guard changed [ SearchAgain swiper.user swiper.loc ]
    in
      case head new of
        Just m -> Active latest (Matched m) /\ ([ Vibrate, again ] <> searchAgain)
        Nothing -> Active latest screen /\ ([ again ] <> searchAgain)
  -- Slides away first, then goes; a newer toast is left alone
  HideToast id
    | showing id -> Active swiper { toast = map _ { leaving = true } swiper.toast } screen /\ [ After toastSlide (Session (ToastGone id)) ]
    | otherwise -> unchanged []
  ToastGone id
    | showing id -> Active swiper { toast = Nothing } screen /\ []
    | otherwise -> unchanged []
  ToggleMatches -> Active swiper { sheet = toggle MatchesSheet swiper.sheet } screen /\ []
  ToggleSession -> Active swiper { sheet = toggle SessionSheet swiper.sheet } screen /\ []
  ToggleDetails -> case screen of
    Swiping _ -> Active swiper { sheet = toggle DetailsSheet swiper.sheet } screen /\ []
    _ -> unchanged []
  DismissWarning -> Active swiper { warningDismissed = true } screen /\ []
  -- Changing the vibe for everyone: the editor opens at once, and fills in
  -- with the group's vibe as it is now and what's on offer
  -- From the session sheet or the out-of-restaurants screen; trying again
  -- after a failure keeps where it came from
  EditVibe ->
    let
      from = case swiper.sheet of
        Just (VibeEditor d) -> d.returnTo
        other -> other
    in
      Active swiper { sheet = Just (VibeEditor (loadingDraft from swiper.wanted)) } screen /\ [ LoadVibe swiper.session ]
  -- Late, once the editor it was asked for is gone: nothing to fill in
  VibeLoaded v -> case swiper.sheet of
    Just (VibeEditor d) | d.status == Opening -> Active swiper { sheet = Just (VibeEditor (draftOf v) { returnTo = d.returnTo }) } screen /\ []
    _ -> unchanged []
  VibeLoadFailed why -> case swiper.sheet of
    Just (VibeEditor d) | d.status == Opening -> Active swiper { sheet = Just (VibeEditor d { status = CouldNotOpen why }) } screen /\ [ reportShown here "/api/vibe/:session" why ]
    _ -> unchanged []
  EditChip id -> editing \d -> d { chips = if elem id d.chips then filter (_ /= id) d.chips else snoc d.chips id, status = Editing }
  EditCraving typed -> editing _ { craving = typed, status = Editing }
  EditCeiling most -> editing _ { ceiling = most, status = Editing }
  CravingDone -> unchanged [ LeaveField cravingField ]
  -- Only a change is sent: the same vibe again would cost the group nothing
  -- but still be a wasted tap
  ApplyVibe -> case swiper.sheet of
    Just (VibeEditor d) | editable d && changed d ->
      Active swiper { sheet = Just (VibeEditor d { status = Saving }) } screen
        /\ [ StoreWanted swiper.session { chips: d.chips, craving: d.craving, ceiling: d.ceiling } ]
    _ -> unchanged []
  -- Changed: back to the cards, searching with it as everyone else will.
  -- With the search on its way, the next heartbeat doesn't start another.
  -- Also the answer to an undo, which is a change like any other
  VibeApplied w
    | w.rev > swiper.wanted.rev ->
        Active swiper { sheet = closeEditor, searching = Just (Reloading (Just { rev: w.rev, before: swiper.wanted })) } screen
          /\ [ SearchAgain swiper.user swiper.loc ]
    | otherwise -> Active swiper { sheet = closeEditor } screen /\ []
  -- In the editor the draft stays, so it can be tried again; an undo that
  -- was refused says so over the cards
  VibeRefused why -> case swiper.sheet of
    Just (VibeEditor d) | d.status == Saving -> Active swiper { sheet = Just (VibeEditor d { status = Refused why }) } screen /\ [ reportShown here "/api/wanted/:session" why ]
    _ ->
      Active swiper { vibeNews = Just (UndoRefused swiper.wanted.rev why) } screen
        /\ [ After vibeNewsFor (Session (VibeNewsSeen swiper.wanted.rev)), reportShown here "/api/wanted/:session" why ]
  CancelEdit -> case swiper.sheet of
    Just (VibeEditor d) -> Active swiper { sheet = d.returnTo } screen /\ []
    _ -> unchanged []
  -- Only the latest change, and only once the cards are from it
  UndoVibeChange -> case swiper.vibeNews of
    Just (YouChanged rev before _) | rev == swiper.wanted.rev && not (reloading swiper.searching) ->
      Active swiper { vibeNews = Nothing } screen
        /\ [ StoreWanted swiper.session { chips: map _.id before.vibe, craving: fromMaybe "" before.craving, ceiling: before.ceiling } ]
    _ -> unchanged []
  ShowInviteCode -> unchanged [ ReadInviteLink swiper.session ]
  -- Late, once the session sheet it was asked from is gone: nothing to show over
  InviteCodeShown link
    | swiper.sheet == Just SessionSheet -> Active swiper { sheet = Just (InviteCode link) } screen /\ []
    | otherwise -> unchanged []
  -- Only from the code itself, so a late one doesn't open the session sheet
  HideInviteCode -> case swiper.sheet of
    Just (InviteCode _) -> Active swiper { sheet = Just SessionSheet } screen /\ []
    _ -> unchanged []
  where
  here = Active swiper screen

  unchanged effects = Active swiper screen /\ effects

  afterWidening = case swiper.searching of
    Just Widening -> Nothing
    other -> other
  afterReloading = case swiper.searching of
    Just (Reloading _) -> Nothing
    other -> other
  afterGettingMore = case swiper.searching of
    Just GettingMore -> Nothing
    other -> other
  closeEditor = case swiper.sheet of
    Just (VibeEditor _) -> Nothing
    other -> other
  isYours = case _ of
    YouChanged _ _ _ -> true
    _ -> false
  isSwiping = case _ of
    Swiping _ -> true
    _ -> false

  -- A search reply from before the vibe last changed
  stale :: ∀ r. { rev :: Revision | r } -> Boolean
  stale found = found.rev < swiper.wanted.rev
  -- Edits wait while the vibe loads or the change is on its way
  editing change = case swiper.sheet of
    Just (VibeEditor d) | editable d -> Active swiper { sheet = Just (VibeEditor (change d)) } screen /\ []
    _ -> unchanged []
  showing id = map (\t -> t.match.id) swiper.toast == Just id
