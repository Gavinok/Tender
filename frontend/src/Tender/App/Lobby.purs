-- | The lobby: choosing the vibe and the place, inviting, and starting
module Tender.App.Lobby
  ( inLobby
  ) where

import Prelude

import Data.Array (elem, filter, null, snoc)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Monoid (guard)
import Data.Tuple.Nested ((/\))
import Tender.Effects (Effect(..), Updated, copiedFor, placeChangedFor, pollEvery)
import Tender.Message (Message(..))
import Tender.Model (Lobby, LobbySheet(..), Model(..), newPicker, tidy, toPlace, toggle, unsaved)

-- | Waiting in the lobby: the vibe, the place, the invite, then starting
inLobby :: Lobby -> Message -> Updated
inLobby lobby@{ session, vibe } = case _ of
  -- The lobby checks the vibe every few seconds so everyone sees the same
  -- chips, and stops once swiping starts. A place someone else changed is
  -- pointed out for a few seconds, except on the first check, which only
  -- brings what the lobby already had.
  VibePolled v ->
    let
      changed = not (null lobby.vibe.choices) && v.place /= lobby.vibe.place
    in
      InLobby lobby { vibe = v, placeChanged = changed || lobby.placeChanged }
        /\ ([ After pollEvery PollVibe ] <> guard changed [ After placeChangedFor PlaceSeen ])
  PlaceSeen -> InLobby lobby { placeChanged = false } /\ []
  PollVibe -> InLobby lobby /\ [ CheckVibe session ]
  VibeSaved v -> InLobby lobby { vibe = v } /\ []
  ToggleChip id | not lobby.vibe.locked ->
    let
      chosen = if elem id lobby.vibe.chips then filter (_ /= id) lobby.vibe.chips else snoc lobby.vibe.chips id
    in
      InLobby lobby { vibe = lobby.vibe { chips = chosen } }
        /\ [ StoreChips session chosen ]
  -- Shared like the chips: shown at once, then saved
  SetCeiling most | not lobby.vibe.locked ->
    InLobby lobby { vibe = lobby.vibe { ceiling = most } }
      /\ [ StoreCeiling session most ]
  -- The vibe box: tapping in shows the chips as suggestions. The craving is
  -- saved on Enter, Done or Start swiping, not on every keystroke, and the
  -- lobby's regular check leaves what's being typed alone.
  --
  -- Picking a suggestion stands in for typing it. The typed text was only
  -- filtering the suggestions, so it goes, and so does the keyboard: on
  -- iPhones tapping a button leaves the cursor in the box.
  PickChip id | not lobby.vibe.locked ->
    let
      picked /\ effects = inLobby lobby { vibeBox = "" <$ lobby.vibeBox } (ToggleChip id)
    in
      picked /\ (effects <> [ LeaveVibeBox ])
  OpenVibe | not lobby.vibe.locked && isNothing lobby.vibeBox ->
    InLobby lobby { vibeBox = Just (fromMaybe "" lobby.vibe.craving) } /\ []
  DraftCraving typed -> InLobby lobby { vibeBox = Just typed } /\ []
  SaveCraving | Just typed <- unsaved lobby ->
    InLobby lobby { vibe = lobby.vibe { craving = tidy typed } }
      /\ [ StoreCraving session typed ]
  CloseVibe ->
    let
      saved /\ effects = inLobby lobby SaveCraving
    in
      case saved of
        InLobby l -> InLobby l { vibeBox = Nothing } /\ (effects <> [ LeaveVibeBox ])
        other -> other /\ effects
  ShareInvite -> InLobby lobby /\ [ ShareLink session ]
  LinkCopied ->
    InLobby lobby { copied = true } /\ [ After copiedFor HideCopied ]
  HideCopied -> InLobby lobby { copied = false } /\ []
  ToggleQR -> InLobby lobby { sheet = toggle BigQR lobby.sheet } /\ []
  -- Join the session and find where to search from: the chosen place, or
  -- the user's location. Without either the user still joins and gets the
  -- session's location. A craving still being typed is saved first, so the
  -- search uses it.
  StartSwiping ->
    InLobby lobby /\ [ Join { session, craving: unsaved lobby, place: vibe.place } ]
  -- Choosing where the group is eating, from the lobby or when there's no location
  OpenPicker | not lobby.vibe.locked -> InLobby lobby { sheet = Just (PlacePicker newPicker) } /\ []
  ChoosePlace f | not lobby.vibe.locked ->
    let
      place = toPlace f
    in
      InLobby lobby { sheet = Nothing, vibe = lobby.vibe { place = Just place } }
        /\ [ StorePlace session (Just place) ]
  ClearPlace | not lobby.vibe.locked ->
    InLobby lobby { sheet = Nothing, vibe = lobby.vibe { place = Nothing } }
      /\ [ StorePlace session Nothing ]
  _ -> InLobby lobby /\ []
