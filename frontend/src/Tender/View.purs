module Tender.View (view) where

import Prelude

import Data.Foldable (fold, foldMap)

import Data.Array (elem, head, length)
import Data.Maybe (Maybe(..))
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Message (Message(..))
import Tender.Model (Model(..), Screen(..), Sheet(..), Swiper, canUndo)
import Tender.Types (Found, photoUrl)
import Tender.View.Card (actionBar, detailsSheet, restaurantCard)
import Tender.View.Layout (page)
import Tender.View.PlacePicker (placePicker)
import Tender.View.Presence (sessionButton, waitingOn)
import Tender.View.Lobby (lobby)
import Tender.View.Match (announcement, celebration, matchesSheet, toast)
import Tender.View.Notice (broughtBack, notice)
import Tender.View.Session (searchFurther, sessionSheet)
import Tender.View.States (cardSkeleton, needLocation, outOfRestaurants, problem, setting)

-- | Undo, when the newest swipe can be taken back now
undoIn :: Swiper -> Screen -> Maybe Message
undoIn swiper screen = if canUndo swiper screen then Just Undo else Nothing

-- | What undo would take back, e.g. "Undo nope on Pho Real"
undoLabel :: Swiper -> String
undoLabel swiper = case head swiper.history of
  Just swipe
    | swipe.matched -> "Can't undo a match on " <> swipe.restaurant.name
    | otherwise -> fold [ "Undo ", if swipe.liked then "like" else "nope", " on ", swipe.restaurant.name ]
  Nothing -> "Nothing to undo"

pickerMessages :: { open :: Message, clear :: Message, query :: String -> Message, find :: Message, choose :: Found -> Message, close :: Message }
pickerMessages = { open: OpenPicker, clear: ClearPlace, query: PlaceQuery, find: FindPlaces, choose: ChoosePlace, close: ClosePicker }

-- | `view` updates the app markup whenever the model is updated
view :: Model -> Html Message
view (ServerError e) = page { matches: Nothing, newSession: Just NewSession, session: Nothing, fill: false } [ problem e Retry ]

view (NeedLocation { message, picker }) =
  page { matches: Nothing, newSession: Just NewSession, session: Nothing, fill: false }
    [ case picker of
        Just p -> HE.div [ HA.class' "flex flex-1 flex-col justify-center" ] [ placePicker p pickerMessages ]
        Nothing -> needLocation message { retry: RetryLocation, choose: OpenPicker }
    ]

view Loading = page { matches: Nothing, newSession: Nothing, session: Nothing, fill: false } [ setting ]

view (InLobby l) = page { matches: Nothing, newSession: Just NewSession, session: Nothing, fill: true } [ lobby l { share: ShareInvite, start: StartSwiping, bigQR: ToggleQR, vibe: { toggle: ToggleChip, pick: PickChip, open: OpenVibe, close: CloseVibe, draft: DraftCraving, price: SetCeiling }, picker: pickerMessages } ]

view (Active swiper screen) =
  page { matches: Just { count: length swiper.matches, open: ToggleMatches }, newSession: Nothing, session: Just (sessionButton swiper.people ToggleSession), fill: true } $
    [ announcement
        ( case screen of
            Matched r -> Just r
            _ -> Nothing
        )
    , notice swiper
    , broughtBack swiper
    ]
      <>
        [ case screen of
            Fetching -> cardSkeleton
            NoneLeft ->
              outOfRestaurants swiper.matches
                { startOver: NewSession
                , waiting: waitingOn swiper.people
                , ceiling: swiper.ceiling
                , undo: undoIn swiper screen
                , further:
                    if swiper.radius < swiper.maxRadius then
                      Just { label: searchFurther swiper, search: SearchFurther }
                    else Nothing
                }
            Swiping r ->
              HE.div [ HA.class' "flex max-h-[52rem] min-h-0 flex-1 flex-col gap-4" ]
                -- The card is keyed so each restaurant gets a fresh element. Flame
                -- needs keyed elements kept apart from unkeyed siblings.
                [ HE.div [ HA.class' "flex min-h-0 flex-1 flex-col" ] [ restaurantCard { likedByOthers: elem r.id swiper.othersLiked, vibe: swiper.vibe, photo: swiper.photo, toggleDetails: ToggleDetails, returned: _.liked <$> swiper.returned } r ]
                , actionBar { nope: Dislike, like: Like, undo: undoIn swiper screen, undoLabel: undoLabel swiper }
                -- Start loading the next photo so it's there when this card goes
                , HE.div [ HA.class' "hidden" ]
                    (map (\url -> HE.img [ HA.src url, HA.alt "" ]) (foldMap pure (head swiper.upcoming >>= (_.photos >>> head) >>= photoUrl)))
                ]
            Matched r -> celebration r Continue
        ]
      <> foldMap (\t -> [ HE.div_ [ toast t { open: ToggleMatches, dismiss: HideToast t.match.id } ] ]) swiper.toast
      <> case swiper.sheet, screen of
        Just MatchesSheet, _ -> [ matchesSheet swiper.matches ToggleMatches ]
        Just SessionSheet, _ -> [ sessionSheet swiper ]
        Just DetailsSheet, Swiping r -> [ detailsSheet swiper.vibe ToggleDetails r ]
        _, _ -> []
