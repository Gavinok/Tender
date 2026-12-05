-- | Screens for when there is no restaurant to show
module Tender.View.States (cardSkeleton, setting, outOfRestaurants, problem, needLocation, matchList) where

import Prelude

import Data.Foldable (foldMap)

import Data.Array (null)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Types (Restaurant)
import Tender.View.Button (Variant(..), button, sideButton)
import Tender.View.Icon (Icon(..), icon)
import Tender.View.Photo (restaurantPhoto)

shimmer :: String
shimmer = "animate-shimmer bg-gradient-to-r from-brand-100 via-brand-50 to-brand-100 bg-[length:200%_100%]"

-- | Placeholder the shape of a restaurant card and the buttons under it
cardSkeleton :: ∀ a. Html a
cardSkeleton =
  HE.div [ HA.class' "flex flex-1 flex-col gap-6", HA.createAttribute "aria-busy" "true" ]
    [ HE.div [ HA.class' ("relative min-h-[22rem] flex-1 rounded-[2rem] " <> shimmer) ]
        [ HE.div [ HA.class' "absolute bottom-5 left-5 flex w-2/3 flex-col gap-3" ]
            [ HE.div [ HA.class' "h-8 w-full rounded-full bg-white/70" ] []
            , HE.div [ HA.class' "h-5 w-1/2 rounded-full bg-white/70" ] []
            ]
        ]
    , HE.div [ HA.class' "flex items-center justify-center gap-8 py-2" ]
        [ HE.div [ HA.class' ("h-16 w-16 rounded-2xl " <> shimmer) ] []
        , HE.div [ HA.class' ("h-20 w-20 rounded-2xl " <> shimmer) ] []
        ]
    , HE.span [ HA.class' "sr-only" ] [ HE.text "Loading" ]
    ]

-- | Shown while the session is being set up
setting :: ∀ a. Html a
setting =
  HE.div [ HA.class' "flex flex-1 flex-col items-center justify-center gap-3 text-brand-500" ]
    [ icon Utensils "h-12 w-12 animate-bounce"
    , HE.p [ HA.class' "text-lg font-bold" ] [ HE.text "Setting the table…" ]
    ]

badge :: ∀ a. Icon -> String -> Html a
badge i classes = HE.div [ HA.class' ("grid h-20 w-20 place-items-center rounded-2xl border-[3px] border-ink " <> classes) ] [ icon i "h-10 w-10" ]

-- | Restaurants with a small photo and a link to Google Maps
matchList :: ∀ a. Array Restaurant -> Html a
matchList rs =
  HE.ul [ HA.class' "flex w-full flex-col gap-3" ] (map item rs)
  where
  -- Thumbnails can leave out the photo credit since Google Maps shows it
  item r =
    HE.li_
      [ HE.a
          [ HA.href (fromMaybe "#" r.url)
          , HA.target "_blank"
          , HA.rel "noopener"
          , HA.class' "flex items-center gap-3 rounded-xl border-2 border-ink bg-white p-2 pr-4 text-left shadow-pop transition active:translate-y-0.5 active:shadow-none"
          ]
          [ restaurantPhoto r 0 "h-14 w-14 rounded-lg"
          , HE.span [ HA.class' "flex flex-1 flex-col" ]
              [ HE.span [ HA.class' "font-bold" ] [ HE.text r.name ]
              , details r
              ]
          , icon ExternalLink "h-5 w-5 text-brand-500"
          ]
      ]

-- | The rating and price, so matches can be compared without leaving the app
details :: ∀ a. Restaurant -> Html a
details r = case r.rating, r.price of
  Nothing, Nothing -> HE.text ""
  _, _ ->
    HE.span [ HA.class' "flex items-center gap-2 text-sm text-ink/70" ]
      ( foldMap (\n -> [ HE.span [ HA.createAttribute "aria-label" ("Rated " <> show n <> " out of 5") ] [ HE.text ("★ " <> show n) ] ]) r.rating
          <> foldMap (\p -> [ HE.span_ [ HE.text p ] ]) r.price
      )

outOfRestaurants :: ∀ a. Array Restaurant -> { startOver :: a, waiting :: Maybe String, further :: Maybe { label :: String, search :: a }, fits :: Array String, undo :: Maybe { busy :: Boolean, run :: a }, changeVibe :: a } -> Html a
outOfRestaurants matches { startOver, waiting, further, fits, undo, changeVibe } =
  HE.div [ HA.class' "flex flex-1 flex-col items-center justify-center gap-5 text-center" ]
    [ badge Utensils "bg-brand-100 text-brand-500"
    -- With a vibe, what's run out is the places that fit it, not the places
    -- nearby: after a change, those this person has already seen are left out
    , if null fits then HE.h1 [ HA.class' "text-3xl font-display" ] [ HE.text "That's everything nearby" ]
      else
        HE.div [ HA.class' "flex flex-col gap-1" ]
          [ HE.h1 [ HA.class' "text-3xl font-display" ] [ HE.text "You've seen every place that fits" ]
          , HE.p [ HA.class' "font-bold" ] [ HE.text (joinWith " · " fits) ]
          ]
    , maybe (HE.text "") (\w -> HE.p [ HA.class' "font-bold", HA.createAttribute "role" "status" ] [ HE.text w ]) waiting
    , if null matches then
        HE.p [ HA.class' "text-lg text-ink/70" ] [ HE.text "No matches this time. Maybe someone's being picky?" ]
      else
        HE.div [ HA.class' "flex w-full flex-col items-center gap-3" ]
          [ HE.p [ HA.class' "text-lg text-ink/70" ] [ HE.text "Here's where you all agreed:" ]
          , matchList matches
          ]
    , HE.div [ HA.class' "flex flex-col items-center gap-3" ]
        ( foldMap (\f -> [ button Primary (Just MapPin) f.label f.search ]) further
            -- Nothing left often means nothing fits: a different vibe may
            -- help, and once the search can't go further it's the best bet
            <>
              [ HE.div [ HA.class' "flex items-stretch gap-3" ]
                  ( [ button (maybe Primary (const Secondary) further) (Just Refresh) "Change the vibe" changeVibe ]
                      -- Swiping the last card away by accident shouldn't end
                      -- the session. Beside the vibe, to keep the screen short.
                      <> foldMap (\u -> [ sideButton { icon: UndoArrow, label: if u.busy then "Bringing back" else "Undo last swipe", busy: u.busy } u.run ]) undo
                  )
              ]
            <> [ button Secondary (Just Plus) "Start a new session" startOver ]
        )
    ]

-- | No location to search from yet, with why and a way to ask again
needLocation :: ∀ a. String -> { retry :: a, choose :: a } -> Html a
needLocation message { retry, choose } =
  HE.div [ HA.class' "flex flex-1 flex-col items-center justify-center gap-5 text-center" ]
    [ badge MapPin "bg-star/30 text-ink"
    , HE.h1 [ HA.class' "text-3xl font-display" ] [ HE.text "We need your location" ]
    , HE.p [ HA.class' "max-w-xs text-lg text-ink/70" ] [ HE.text message ]
    , HE.div [ HA.class' "flex flex-col items-center gap-3" ]
        [ button Primary (Just Refresh) "Try again" retry
        , button Secondary (Just MapPin) "Tell us where you're eating" choose
        ]
    ]

-- | Something went wrong, with the message and a way to try again
problem :: ∀ a. String -> a -> Html a
problem message retry =
  HE.div [ HA.class' "flex flex-1 flex-col items-center justify-center gap-5 text-center" ]
    [ badge Close "bg-ink/5 text-ink/60"
    , HE.h1 [ HA.class' "text-3xl font-display" ] [ HE.text "Something went wrong" ]
    , HE.p [ HA.class' "max-w-xs text-lg text-ink/70" ] [ HE.text message ]
    , button Primary (Just Refresh) "Try again" retry
    ]
