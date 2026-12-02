-- | The lobby: choosing the vibe, and starting
module Tender.App.Lobby
  ( inLobby
  ) where

import Prelude

import Data.Array (elem, filter, null, snoc)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Monoid (guard)
import Data.Tuple.Nested ((/\))
import Tender.Effects (Effect(..), Updated, placeChangedFor, pollEvery)
import Tender.Message (LobbyMessage(..), Message(..))
import Tender.Model (Lobby, LobbySheet(..), Model(..), tidy, toggle, unsaved)

-- | Waiting in the lobby: the vibe, then starting. Once someone starts
-- | swiping the vibe is locked, and changing it does nothing.
inLobby :: Lobby -> LobbyMessage -> Updated
inLobby lobby@{ session, vibe } = case _ of
  -- The lobby checks the vibe every few seconds so everyone sees the same
  -- chips, and stops once swiping starts. A place someone else changed is
  -- pointed out for a few seconds, except on the first check, which only
  -- brings what the lobby already had.
  VibePolled v ->
    let
      changed = not (null vibe.choices) && v.place /= vibe.place
    in
      InLobby lobby { vibe = v, placeChanged = changed || lobby.placeChanged }
        /\ ([ After pollEvery (Lobby PollVibe) ] <> guard changed [ After placeChangedFor (Lobby PlaceSeen) ])
  PlaceSeen -> InLobby lobby { placeChanged = false } /\ []
  PollVibe -> unchanged [ CheckVibe session ]
  VibeSaved v -> InLobby lobby { vibe = v } /\ []
  ToggleChip id
    | vibe.locked -> unchanged []
    | otherwise ->
        let
          chosen = if elem id vibe.chips then filter (_ /= id) vibe.chips else snoc vibe.chips id
        in
          InLobby lobby { vibe = vibe { chips = chosen } } /\ [ StoreChips session chosen ]
  -- Shared like the chips: shown at once, then saved
  SetCeiling most
    | vibe.locked -> unchanged []
    | otherwise -> InLobby lobby { vibe = vibe { ceiling = most } } /\ [ StoreCeiling session most ]
  -- The vibe box: tapping in shows the chips as suggestions. The craving is
  -- saved on Enter, Done or Start swiping, not on every keystroke, and the
  -- lobby's regular check leaves what's being typed alone.
  --
  -- Picking a suggestion stands in for typing it. The typed text was only
  -- filtering the suggestions, so it goes, and so does the keyboard: on
  -- iPhones tapping a button leaves the cursor in the box.
  PickChip id
    | vibe.locked -> unchanged []
    | otherwise ->
        let
          picked /\ effects = inLobby lobby { vibeBox = "" <$ lobby.vibeBox } (ToggleChip id)
        in
          picked /\ (effects <> [ LeaveField "vibe-box" ])
  OpenVibe
    | vibe.locked || isJust lobby.vibeBox -> unchanged []
    | otherwise -> InLobby lobby { vibeBox = Just (fromMaybe "" vibe.craving) } /\ []
  DraftCraving typed -> InLobby lobby { vibeBox = Just typed } /\ []
  SaveCraving -> case unsaved lobby of
    Just typed -> InLobby lobby { vibe = vibe { craving = tidy typed } } /\ [ StoreCraving session typed ]
    Nothing -> unchanged []
  CloseVibe ->
    let
      saved /\ effects = inLobby lobby SaveCraving
    in
      case saved of
        InLobby l -> InLobby l { vibeBox = Nothing } /\ (effects <> [ LeaveField "vibe-box" ])
        other -> other /\ effects
  ToggleQR -> InLobby lobby { sheet = toggle BigQR lobby.sheet } /\ []
  -- Join the session and find where to search from: the chosen place, or
  -- the user's location. Without either the user still joins and gets the
  -- session's location. A craving still being typed is saved first, so the
  -- search uses it.
  StartSwiping -> unchanged [ Join { session, craving: unsaved lobby, place: vibe.place } ]
  where
  unchanged effects = InLobby lobby /\ effects
