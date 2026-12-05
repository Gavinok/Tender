-- | The session sheet: ways to invite more people, who's here, the vibe, how
-- | far the search goes, and a way to start over
module Tender.View.Session
  ( sessionSheet
  , wantedParts
  , searchFurther
  ) where

import Prelude

import Data.Foldable (foldMap)
import Data.Int (round)
import Data.Maybe (Maybe(..), isNothing)
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Message (InviteMessage(..), Message(..), SessionMessage(..))
import Tender.Model (Swiper, Wanted)
import Tender.View.Button (Variant(..), button)
import Tender.View.Icon (Icon(..))
import Tender.View.Presence (presenceStrip)
import Tender.View.Sheet (sheet)

-- | Metres as whole kilometres, e.g. "10 km"
km :: Number -> String
km m = show (round (m / 1000.0)) <> " km"

-- | The button that doubles how far the search reaches, e.g. "Search
-- | further (up to 10 km)"
searchFurther :: Swiper -> String
searchFurther swiper = "Search further (up to " <> km (min swiper.reach.maxRadius (swiper.reach.radius * 2.0)) <> ")"

-- | How far the search reached, with a way to widen it while there are still cards
reach :: Swiper -> Html Message
reach swiper =
  sheetSection "How far"
    ( [ HE.p_ [ HE.text ("Within " <> km swiper.reach.radius) ] ]
        <>
          if swiper.reach.radius < swiper.reach.maxRadius && isNothing swiper.searching then
            [ button Secondary Nothing (searchFurther swiper) (Session SearchFurther) ]
          else []
    )

-- | The price ceiling, chips and craving, as shown to the group
wantedParts :: Wanted -> Array String
wantedParts { ceiling, vibe, craving } =
  foldMap (\d -> [ "Under $" <> show d ]) ceiling <> map _.label vibe <> foldMap (\c -> [ "“" <> c <> "”" ]) craving

-- | The session's price ceiling, vibe and craving, and a way to change them
vibeLine :: Wanted -> Html Message
vibeLine wanted =
  sheetSection "Vibe"
    [ case wantedParts wanted of
        [] -> HE.p [ HA.class' "text-ink/70" ] [ HE.text "Anything goes" ]
        parts -> HE.ul [ HA.class' "flex flex-wrap gap-2" ] (map item parts)
    -- For the whole group, so everyone's search follows
    , button Secondary Nothing "Change the vibe" (Session EditVibe)
    ]
  where
  item text = HE.li [ HA.class' "rounded-lg border-2 border-ink bg-white px-3 py-1 text-sm font-bold" ] [ HE.text text ]

sheetSection :: ∀ a. String -> Array (Html a) -> Html a
sheetSection title body =
  HE.section [ HA.class' "flex flex-col gap-2 border-t-2 border-ink/10 pt-4" ]
    ([ HE.h3 [ HA.class' "font-display text-lg" ] [ HE.text title ] ] <> body)

-- | Who's here, the vibe, how far the search goes, and a way to invite more
-- | people or leave for a new session
sessionSheet :: Swiper -> Html Message
sessionSheet swiper =
  sheet { title: "Your session", close: Session ToggleSession }
    [ HE.div [ HA.class' "flex flex-col gap-4" ]
        -- Inviting first, as bringing in more people is what the sheet is
        -- mostly opened for, and so a big group's list can't push it off
        -- screen: the code for someone at the table, the link for anyone else
        [ HE.div [ HA.class' "flex flex-col gap-3" ]
            [ button Secondary (Just QrCode) "Show QR code" (Session ShowInviteCode)
            , if swiper.copied then button Secondary (Just Check) "Link copied!" (Invite ShareInvite)
              else button Secondary (Just Share) "Share invite" (Invite ShareInvite)
            ]
        , HE.div [ HA.class' "border-t-2 border-ink/10 pt-4" ] [ presenceStrip swiper.presence.people ]
        , vibeLine swiper.wanted
        , reach swiper
        , HE.div [ HA.class' "border-t-2 border-ink/10 pt-4" ]
            [ button Secondary (Just Plus) "Start a new session" NewSession ]
        ]
    ]
