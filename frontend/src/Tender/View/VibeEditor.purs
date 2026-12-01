-- | Changing the group's vibe while swiping. There's room in a sheet, so the
-- | chips, prices and craving are plain controls rather than the lobby's
-- | compact box, and the change is made for everyone in one go.
module Tender.View.VibeEditor (vibeEditor) where

import Prelude

import Data.Array (elem)
import Data.Maybe (Maybe(..))
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Tender.Message (Message(..), SessionMessage(..))
import Tender.Model (Draft, DraftStatus(..), changed, editable)
import Tender.View.Button (Variant(..), actionButton, button)
import Tender.View.Icon (Icon(..))
import Tender.View.Sheet (sheet)

vibeEditor :: Draft -> Html Message
vibeEditor draft =
  sheet { title: "Change the vibe", close: Session CancelEdit }
    [ HE.div [ HA.class' "flex flex-col gap-4" ]
        ( [ HE.p [ HA.class' "text-sm text-ink/70" ]
              [ HE.text "For everyone in the session. Each person's cards change after the one they're on." ]
          ]
            <> body
            <> [ bar ]
        )
    ]
  where
  body = case draft.status of
    Opening -> [ HE.p [ HA.class' "text-ink/70", HA.createAttribute "role" "status" ] [ HE.text "Getting the group's vibe…" ] ]
    CouldNotOpen why ->
      [ HE.p [ HA.class' "font-bold", HA.createAttribute "role" "alert" ] [ HE.text why ]
      , button Secondary (Just Refresh) "Try again" (Session EditVibe)
      ]
    _ -> controls
  controls =
    [ group "Price per person"
        ( [ toggle (draft.ceiling == Nothing) "Any price" (EditCeiling Nothing) ]
            <> map (\d -> toggle (draft.ceiling == Just d) ("Under $" <> show d) (EditCeiling (Just d))) draft.ceilings
        )
    , group "Vibe" (map (\c -> toggle (elem c.id draft.chips) c.label (EditChip c.id)) draft.choices)
    , HE.label [ HA.class' "flex flex-col gap-2" ]
        [ HE.span [ HA.class' "font-display text-lg" ] [ HE.text "Craving" ]
        , HE.input
            [ HA.type' "text"
            , HA.class' "h-11 rounded-lg border-2 border-ink bg-white px-3 placeholder:text-ink/50"
            , HA.placeholder "What are you in the mood for?"
            , HA.value draft.craving
            , HA.onInput (Session <<< EditCraving)
            , HA.maxlength 60
            , HA.autocomplete "off"
            ]
        ]
    , case draft.status of
        Refused why -> HE.p [ HA.class' "text-sm font-bold text-ink", HA.createAttribute "role" "alert" ] [ HE.text why ]
        _ -> HE.text ""
    ]
  -- Pinned to the bottom of the sheet, so the change is always in reach
  -- however many options there are. Off until something changed. The
  -- sheet's close button, a tap outside and Escape all cancel.
  bar =
    HE.div [ HA.class' "sticky -bottom-8 -mx-5 -mb-8 flex flex-col border-t-2 border-ink/10 bg-surface px-5 pb-8 pt-4" ]
      [ actionButton
          { variant: Primary
          , icon: Just Check
          , label: if draft.status == Saving then "Changing…" else "Change for everyone"
          , enabled: editable draft && changed draft
          , busy: draft.status == Saving
          }
          (Session ApplyVibe)
      ]
  group title options =
    HE.section [ HA.class' "flex flex-col gap-2", HA.createAttribute "aria-label" title ]
      [ HE.h3 [ HA.class' "font-display text-lg" ] [ HE.text title ]
      , HE.div [ HA.class' "flex flex-wrap gap-2" ] options
      ]
  -- A chip that's on or off, 44px tall to tap
  toggle on label message =
    HE.button
      [ HA.class' ("min-h-[2.75rem] rounded-lg border-2 border-ink px-3 text-sm font-bold transition " <> if on then "bg-brand-500 text-white" else "bg-white text-ink hover:bg-brand-50")
      , HA.onClick (Session message)
      , HA.createAttribute "aria-pressed" (if on then "true" else "false")
      ]
      [ HE.text label ]
