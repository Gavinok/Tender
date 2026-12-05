module Tender.View (view) where

import Prelude

import Data.Array (elem, head, length)
import Data.Foldable (fold, foldMap)
import Data.Maybe (Maybe(..), isJust)
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Message (InviteMessage(..), LobbyMessage(..), Message(..), PickerMessage(..), SessionMessage(..))
import Tender.Model (Model(..), Screen(..), Searching(..), Sheet(..), Swiper, canUndo, undoable)
import Tender.Types (photoUrl)
import Tender.View.Card (actionBar, detailsSheet, restaurantCard)
import Tender.View.Layout (page)
import Tender.View.Lobby (LobbyMessages, bigCode, lobby)
import Tender.View.Match (announcement, celebration, matchesSheet, toast)
import Tender.View.Notice (broughtBack, notice, vibeToast)
import Tender.View.PlacePicker (PickerMessages, placePicker)
import Tender.View.Presence (sessionButton, waitingOn)
import Tender.View.Session (searchFurther, sessionSheet, wantedParts)
import Tender.View.VibeEditor (vibeEditor)
import Tender.View.States (cardSkeleton, needLocation, outOfRestaurants, problem, setting)

-- | Undo, when the newest swipe can be taken back now
undoIn :: Swiper -> Screen -> Maybe Message
undoIn swiper screen = if canUndo swiper screen then Just (Session Undo) else Nothing

-- | What undo would take back, e.g. "Undo nope on Pho Real"
undoLabel :: Swiper -> String
undoLabel swiper = case head swiper.history of
  Just swipe
    | swipe.matched -> "Can't undo a match on " <> swipe.restaurant.name
    | otherwise -> fold [ "Undo ", if swipe.liked then "like" else "nope", " on ", swipe.restaurant.name ]
  Nothing -> "Nothing to undo"

pickerMessages :: PickerMessages Message
pickerMessages = { open: Picker OpenPicker, clear: Picker ClearPlace, query: Picker <<< PlaceQuery, find: Picker FindPlaces, choose: Picker <<< ChoosePlace, close: Picker ClosePicker }

-- | `view` updates the app markup whenever the model is updated
view :: Model -> Html Message
view = case _ of
  Loading -> page { matches: Nothing, newSession: Nothing, session: Nothing, fill: false } [ setting ]
  ServerError e -> outside false [ problem e Retry ]
  NeedLocation { message, picker } ->
    outside false
      [ case picker of
          Just p -> HE.div [ HA.class' "flex flex-1 flex-col justify-center" ] [ placePicker p pickerMessages ]
          Nothing -> needLocation message { retry: RetryLocation, choose: Picker OpenPicker }
      ]
  InLobby l -> outside true [ lobby l lobbyMessages ]
  Active swiper screen -> inSession swiper screen

-- | A page outside a session: the header has only the New button.
-- | `fill` lets the content take the whole screen.
outside :: Boolean -> Array (Html Message) -> Html Message
outside fill = page { matches: Nothing, newSession: Just NewSession, session: Nothing, fill }

lobbyMessages :: LobbyMessages Message
lobbyMessages =
  { share: Invite ShareInvite
  , start: Lobby StartSwiping
  , bigQR: Lobby ToggleQR
  , vibe: { toggle: Lobby <<< ToggleChip, pick: Lobby <<< PickChip, open: Lobby OpenVibe, close: Lobby CloseVibe, draft: Lobby <<< DraftCraving, price: Lobby <<< SetCeiling }
  , picker: pickerMessages
  }

-- | In a session: the matches and who's here in the header, the notices,
-- | what's in front, then a toast and a sheet over it
inSession :: Swiper -> Screen -> Html Message
inSession swiper screen =
  page { matches: Just { count: length swiper.matches, open: Session ToggleMatches }, newSession: Nothing, session: Just (sessionButton swiper.presence.people (Session ToggleSession)), fill: true } $
    [ announcement
        ( case screen of
            Matched r -> Just r
            _ -> Nothing
        )
    , notice swiper
    , broughtBack swiper
    , inFront swiper screen
    ]
      <> foldMap (\t -> [ HE.div_ [ toast t { open: Session ToggleMatches, dismiss: Session (HideToast t.match.id) } ] ]) swiper.toast
      <> foldMap (\news -> [ HE.div_ [ vibeToast { belowAnother: isJust swiper.toast } swiper.wanted news ] ]) swiper.vibeNews
      <> foldMap (pure <<< openSheet swiper screen) swiper.sheet

-- | The card and the buttons, the match, or what to do when there are none left
inFront :: Swiper -> Screen -> Html Message
inFront swiper screen = case screen of
  Fetching -> cardSkeleton
  -- More nearby are on their way, so it isn't the end yet
  NoneLeft | swiper.searching == Just GettingMore -> cardSkeleton
  NoneLeft ->
    outOfRestaurants swiper.matches
      { startOver: NewSession
      , waiting: waitingOn swiper.presence.people
      , fits: wantedParts swiper.wanted
      -- Stays while the undo is on its way, so a tap is seen to have
      -- done something and the buttons below don't move up under a thumb
      , undo: if undoable swiper then Just { busy: swiper.outbox.waiting, run: Session Undo } else Nothing
      , changeVibe: Session EditVibe
      -- Only once there are no more nearby: farther is the last resort
      , further:
          if swiper.reach.radius < swiper.reach.maxRadius && not swiper.reach.more then
            Just { label: searchFurther swiper, search: Session SearchFurther }
          else Nothing
      }
  Swiping r ->
    HE.div [ HA.class' "flex max-h-[52rem] min-h-0 flex-1 flex-col gap-4" ]
      -- The card is keyed so each restaurant gets a fresh element. Flame
      -- needs keyed elements kept apart from unkeyed siblings.
      [ HE.div [ HA.class' "flex min-h-0 flex-1 flex-col" ] [ restaurantCard { likedByOthers: elem r.id swiper.othersLiked, vibe: swiper.wanted.vibe, photo: swiper.photo, toggleDetails: Session ToggleDetails, returned: _.liked <$> swiper.returned } r ]
      , actionBar { nope: Session Dislike, like: Session Like, undo: undoIn swiper screen, undoLabel: undoLabel swiper }
      -- Start loading the next photo so it's there when this card goes
      , HE.div [ HA.class' "hidden" ]
          (map (\url -> HE.img [ HA.src url, HA.alt "" ]) (foldMap pure (head swiper.upcoming >>= (_.photos >>> head) >>= photoUrl)))
      ]
  Matched r -> celebration r (Session Continue)

-- | The sheet that's open. The details belong to the card in front.
openSheet :: Swiper -> Screen -> Sheet -> Html Message
openSheet swiper screen = case _, screen of
  MatchesSheet, _ -> matchesSheet swiper.matches (Session ToggleMatches)
  SessionSheet, _ -> sessionSheet swiper
  DetailsSheet, Swiping r -> detailsSheet swiper.wanted.vibe (Session ToggleDetails) r
  DetailsSheet, _ -> HE.text ""
  VibeEditor draft, _ -> vibeEditor swiper.changesLeft draft
  InviteCode link, _ -> bigCode link (Session HideInviteCode)
