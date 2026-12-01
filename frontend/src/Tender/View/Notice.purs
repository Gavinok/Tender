-- | The notices above the cards: unsent swipes, a missing location, and
-- | what screen readers hear when a swipe is taken back
module Tender.View.Notice
  ( notice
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
import Tender.Model (Swiper, Wanted)
import Tender.View.Icon (Icon(..), icon)

-- | Read out when a swipe is taken back, as the card's return is only seen
broughtBack :: ∀ a. Swiper -> Html a
broughtBack swiper =
  HE.p [ HA.class' "sr-only", HA.createAttribute "role" "status" ]
    [ HE.text (foldMap (\swipe -> "Brought back " <> swipe.restaurant.name) swiper.returned) ]

-- | The most important notice, if any: unsent swipes stay until they're
-- | sent, news that the vibe changed shows for a few seconds, and the
-- | location warning can be dismissed
notice :: Swiper -> Html Message
notice swiper
  | not (null swiper.outbox.unsent) = offlineNotice
  | swiper.vibeChanged = vibeNews swiper.wanted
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

-- | Someone in the group changed the vibe, so the cards after this one are new
vibeNews :: ∀ a. Wanted -> Html a
vibeNews wanted =
  HE.p [ HA.class' "mb-3 rounded-xl border-2 border-ink bg-star/30 px-3 py-2 text-sm font-bold", HA.createAttribute "role" "status" ]
    [ HE.text ("The vibe changed: " <> describe <> ". New cards from here on.") ]
  where
  describe = case wantedParts wanted of
    [] -> "anything goes"
    parts -> joinWith " · " parts

-- | The price ceiling, chips and craving, as shown to the group
wantedParts :: Wanted -> Array String
wantedParts { ceiling, vibe, craving } =
  foldMap (\d -> [ "Under $" <> show d ]) ceiling <> map _.label vibe <> foldMap (\c -> [ "“" <> c <> "”" ]) craving

-- | Shown while swipes are waiting to be sent
offlineNotice :: ∀ a. Html a
offlineNotice =
  HE.p [ HA.class' "mb-3 rounded-xl border-2 border-ink bg-star/30 px-3 py-2 text-sm font-bold", HA.createAttribute "role" "status" ]
    [ HE.text "Can't reach the server. Your swipes are saved and will be sent once it's back." ]
