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
import Tender.Model (Draft, DraftStatus(..), changed, cravingField, editable)
import Tender.View.Button (Variant(..), actionButton, button)
import Tender.View.Icon (Icon(..), icon)
import Tender.View.Sheet (sheet)

vibeEditor :: Maybe Int -> Draft -> Html Message
vibeEditor changesLeft draft =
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
    [ prices
    , HE.section [ HA.class' "flex flex-col gap-2", HA.createAttribute "aria-labelledby" "vibe-edit-chips" ]
        [ heading "vibe-edit-chips" "Vibe"
        , HE.div [ HA.class' "flex flex-wrap gap-2" ] (map chip draft.choices)
        ]
    , craving
    ]
  -- One price at a time, so radio buttons: they're announced as one choice
  -- among several, and the arrow keys move between them
  prices =
    HE.fieldset [ HA.class' "flex flex-col gap-2" ]
      [ HE.legend [ HA.class' "mb-2 font-display text-lg" ] [ HE.text "Price per person" ]
      , HE.div [ HA.class' "flex flex-wrap gap-2" ]
          ( [ price Nothing "Any price" ]
              <> map (\d -> price (Just d) ("Under $" <> show d)) draft.ceilings
          )
      ]
  price most label =
    HE.label [ HA.class' "relative" ]
      [ HE.input
          [ HA.type' "radio"
          , HA.name "vibe-edit-price"
          , HA.class' "peer sr-only"
          , HA.checked (draft.ceiling == most)
          , HA.onClick (Session (EditCeiling most))
          ]
      , HE.span [ HA.class' (option (draft.ceiling == most) <> " cursor-pointer peer-focus-visible:ring-4 peer-focus-visible:ring-star peer-focus-visible:outline peer-focus-visible:outline-[3px] peer-focus-visible:outline-offset-4 peer-focus-visible:outline-ink") ]
          (marked (draft.ceiling == most) label)
      ]
  -- Any number of chips, so each is a toggle that says whether it's on
  chip c =
    HE.button
      [ HA.class' (option on)
      , HA.onClick (Session (EditChip c.id))
      , HA.createAttribute "aria-pressed" (if on then "true" else "false")
      ]
      (marked on c.label)
    where
    on = elem c.id draft.chips
  -- Enter closes the keyboard, as in the lobby; it doesn't send the change
  craving =
    HE.form [ HA.class' "flex flex-col gap-2", HA.onSubmit (Session CravingDone) ]
      [ HE.label [ HA.class' "font-display text-lg", HA.for cravingField ] [ HE.text "Craving" ]
      , HE.input
          [ HA.type' "text"
          , HA.id cravingField
          , HA.class' "h-11 rounded-lg border-2 border-ink bg-white px-3 placeholder:text-ink/60"
          , HA.placeholder "What are you in the mood for?"
          , HA.value draft.craving
          , HA.onInput (Session <<< EditCraving)
          , HA.maxlength 60
          , HA.autocomplete "off"
          , HA.createAttribute "enterkeyhint" "done"
          ]
      ]
  -- Pinned to the bottom of the sheet, clear of an iPhone's home indicator,
  -- so the change and anything said about it are always in view however
  -- many options there are. Off until
  -- something changed. The sheet's close button, a tap outside and Escape
  -- all cancel.
  bar =
    HE.div [ HA.class' "sticky -bottom-[max(2rem,env(safe-area-inset-bottom))] -mx-5 -mb-[max(2rem,env(safe-area-inset-bottom))] flex flex-col gap-2 border-t-2 border-ink/10 bg-surface px-5 pb-[max(2rem,env(safe-area-inset-bottom))] pt-4" ]
      [ case draft.status of
          Refused why -> HE.p [ HA.class' "text-sm font-bold text-ink", HA.createAttribute "role" "alert" ] [ HE.text why ]
          _ -> HE.text ""
      , actionButton
          { variant: Primary
          , icon: Just Check
          , label: if draft.status == Saving then "Changing…" else "Change for everyone"
          , enabled: editable draft && changed draft && changesLeft /= Just 0
          , busy: draft.status == Saving
          }
          (Session ApplyVibe)
      -- Each change sends everyone searching, so the group gets a few an
      -- hour; better to know before trying than to be refused
      , case changesLeft of
          Just 0 -> HE.p [ HA.class' "text-center text-sm font-bold" ] [ HE.text "The group has used this hour's changes. Try again later." ]
          Just 1 -> HE.p [ HA.class' "text-center text-sm text-ink/70" ] [ HE.text "1 change left this hour" ]
          Just n -> HE.p [ HA.class' "text-center text-sm text-ink/70" ] [ HE.text (show n <> " changes left this hour") ]
          Nothing -> HE.text ""
      ]
  heading id text = HE.h3 [ HA.id id, HA.class' "font-display text-lg" ] [ HE.text text ]
  -- 44px tall to tap; a chosen one is filled and ticked, not told apart by
  -- colour alone
  option on = "flex min-h-[2.75rem] items-center gap-1 rounded-lg border-2 border-ink px-3 text-sm font-bold transition " <> if on then "bg-brand-500 text-white" else "bg-white text-ink hover:bg-brand-50"
  marked on label = (if on then [ icon Check "h-4 w-4" ] else []) <> [ HE.text label ]
