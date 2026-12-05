-- | The notices above the cards: unsent swipes, a missing location, and
-- | what screen readers hear when a swipe is taken back
module Tender.View.Notice
  ( notice
  , vibeToast
  , broughtBack
  ) where

import Prelude

import Data.Array (null)
import Data.Foldable (foldMap)
import Data.Maybe (isNothing)
import Data.String (joinWith)
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Message (Message(..), SessionMessage(..))
import Tender.Model (Swiper, VibeNews(..), Wanted, newsRev)
import Tender.View.Icon (Icon(..), icon)
import Tender.View.Session (wantedParts)

-- | Read out when a swipe is taken back, as the card's return is only seen
broughtBack :: ∀ a. Swiper -> Html a
broughtBack swiper =
  HE.p [ HA.class' "sr-only", HA.createAttribute "role" "status" ]
    [ HE.text (foldMap (\swipe -> "Brought back " <> swipe.restaurant.name) swiper.returned) ]

-- | The most important notice, if any: unsent swipes stay until they're
-- | sent, while the location warning can be dismissed
notice :: Swiper -> Html Message
notice swiper
  | not (null swiper.outbox.unsent) = offlineNotice
  | isNothing swiper.loc && not swiper.warningDismissed = locationWarning (Session DismissWarning)
  | otherwise = HE.text ""

-- | Why the places might be far away, when the browser couldn't find the user
locationWarning :: ∀ a. a -> Html a
locationWarning dismiss =
  HE.div [ HA.class' "mb-3 flex items-center gap-2 rounded-xl border-2 border-ink bg-star/30 px-3 py-2 text-sm font-bold", HA.createAttribute "role" "status" ]
    [ icon MapPin "h-5 w-5 shrink-0"
    , HE.span [ HA.class' "flex-1" ] [ HE.text "Couldn't get your location. Showing places near where your group started." ]
    , HE.button [ HA.class' "-my-2 -mr-2 grid h-11 w-11 shrink-0 place-items-center rounded-lg hover:bg-ink/10", HA.onClick dismiss, HA.createAttribute "aria-label" "Dismiss" ] [ icon Close "h-5 w-5" ]
    ]

-- | News that the vibe changed, floating over the top of the cards like a
-- | match's toast, so the card doesn't move under a swiping thumb. Below the
-- | match's toast when both are up. This person's own change can be undone.
vibeToast :: { belowAnother :: Boolean } -> Wanted -> VibeNews -> Html Message
vibeToast { belowAnother } wanted news =
  HE.div
    [ HA.class' ("fixed inset-x-4 z-10 mx-auto flex max-w-md animate-toast-in items-center gap-1 rounded-xl border-2 border-ink bg-star text-sm font-bold shadow-pop " <> if belowAnother then "top-20" else "top-4")
    , HA.createAttribute "role" "status"
    ]
    ( [ HE.p [ HA.class' "min-w-0 flex-1 py-2 pl-4" ] [ HE.text said ] ]
        <> undo
        <>
          [ HE.button [ HA.type' "button", HA.class' "grid h-11 w-11 shrink-0 place-items-center", HA.onClick (Session (VibeNewsSeen (newsRev news))), HA.createAttribute "aria-label" "Dismiss" ]
              [ icon Close "h-5 w-5" ]
          ]
    )
  where
  said = case news of
    TheyChanged _ fresh -> "The vibe changed: " <> describe <> ". " <> brought fresh
    YouChanged _ _ fresh -> "You changed the vibe: " <> describe <> ". " <> brought fresh
    UndoRefused _ why -> why
  undo = case news of
    YouChanged _ _ _ -> [ HE.button [ HA.type' "button", HA.class' "min-h-[2.75rem] shrink-0 rounded-lg px-3 underline", HA.onClick (Session UndoVibeChange), HA.createAttribute "aria-label" "Undo the change to the vibe" ] [ HE.text "Undo" ] ]
    _ -> []
  -- How many places it brought this person, so a change that brought
  -- none doesn't promise cards
  brought fresh = case fresh.places of
    0 -> "You've seen every place that fits it."
    1 -> "1 new place fits it" <> afterThis fresh
    n -> show n <> " new places fit it" <> afterThis fresh
  afterThis fresh = if fresh.afterThis then ", after this card." else "."
  describe = case wantedParts wanted of
    [] -> "anything goes"
    parts -> joinWith " · " parts

-- | Shown while swipes are waiting to be sent
offlineNotice :: ∀ a. Html a
offlineNotice =
  HE.p [ HA.class' "mb-3 rounded-xl border-2 border-ink bg-star/30 px-3 py-2 text-sm font-bold", HA.createAttribute "role" "status" ]
    [ HE.text "Can't reach the server. Your swipes are saved and will be sent once it's back." ]
