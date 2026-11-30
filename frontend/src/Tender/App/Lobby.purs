-- | The lobby: choosing the vibe and the place, inviting, and starting
module Tender.App.Lobby
  ( inLobby
  ) where

import Prelude

import Data.Array (elem, filter, null, snoc)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple.Nested ((/\))
import Effect.Class (liftEffect)
import Tender.Api (joinSession, setCeiling, setCraving, setPlace, setVibe)
import Tender.Browser (geolocation, leaveField, rememberUser, rememberedUser)
import Tender.Effects (Updated, after, copiedFor, failed, perform, placeChangedFor, pollEvery, pollVibe, savedVibe, shareInvite)
import Tender.Message (Message(..))
import Tender.Model (Lobby, Model(..), locOf, newPicker, tidy, toPlace, unsaved)

-- | Waiting in the lobby: the vibe, the place, the invite, then starting
inLobby :: Lobby -> Message -> Updated
inLobby lobby@{ session, link, vibe } = case _ of
  -- The lobby checks the vibe every few seconds so everyone sees the same
  -- chips, and stops once swiping starts. A place someone else changed is
  -- pointed out for a few seconds, except on the first check, which only
  -- brings what the lobby already had.
  VibePolled v ->
    let
      changed = not (null lobby.vibe.choices) && v.place /= lobby.vibe.place
    in
      InLobby lobby { vibe = v, placeChanged = changed || lobby.placeChanged }
        /\ ([ after pollEvery PollVibe ] <> if changed then [ after placeChangedFor PlaceSeen ] else [])
  PlaceSeen -> InLobby lobby { placeChanged = false } /\ []
  PollVibe -> InLobby lobby /\ [ pollVibe session ]
  VibeSaved v -> InLobby lobby { vibe = v } /\ []
  ToggleChip id | not lobby.vibe.locked ->
    let
      chosen = if elem id lobby.vibe.chips then filter (_ /= id) lobby.vibe.chips else snoc lobby.vibe.chips id
    in
      InLobby lobby { vibe = lobby.vibe { chips = chosen } }
        /\ [ setVibe lobby.session chosen <#> savedVibe ]
  -- Shared like the chips: shown at once, then saved
  SetCeiling most | not lobby.vibe.locked ->
    InLobby lobby { vibe = lobby.vibe { ceiling = most } }
      /\ [ setCeiling lobby.session most <#> savedVibe ]
  -- The vibe box: tapping in shows the chips as suggestions. The craving is
  -- saved on Enter, Done or Start swiping, not on every keystroke, and the
  -- lobby's regular check leaves what's being typed alone.
  --
  -- Picking a suggestion stands in for typing it. The typed text was only
  -- filtering the suggestions, so it goes, and so does the keyboard: on
  -- iPhones tapping a button leaves the cursor in the box.
  PickChip id | not lobby.vibe.locked ->
    let
      picked /\ effects = inLobby lobby { draft = "" } (ToggleChip id)
    in
      picked /\ (effects <> [ perform (leaveField "vibe-box") ])
  OpenVibe | not lobby.vibe.locked && not lobby.vibeOpen ->
    InLobby lobby { vibeOpen = true, draft = fromMaybe "" lobby.vibe.craving } /\ []
  DraftCraving typed -> InLobby lobby { draft = typed } /\ []
  SaveCraving | unsaved lobby ->
    InLobby lobby { vibe = lobby.vibe { craving = tidy lobby.draft } }
      /\ [ setCraving lobby.session lobby.draft <#> savedVibe ]
  CloseVibe ->
    let
      saved /\ effects = inLobby lobby SaveCraving
    in
      case saved of
        InLobby l -> InLobby l { vibeOpen = false } /\ (effects <> [ perform (leaveField "vibe-box") ])
        other -> other /\ effects
  ShareInvite -> InLobby lobby /\ [ shareInvite (pure link) ]
  LinkCopied ->
    InLobby lobby { copied = true } /\ [ after copiedFor HideCopied ]
  HideCopied -> InLobby lobby { copied = false } /\ []
  ToggleQR -> InLobby lobby { bigQR = not lobby.bigQR } /\ []
  -- Join the session and find where to search from: the chosen place, or
  -- the user's location. Without either the user still joins and gets the
  -- session's location. A craving still being typed is saved first, so the
  -- search uses it.
  StartSwiping -> InLobby lobby /\
    [ do
        when (unsaved lobby) $ void $ setCraving session lobby.draft
        located <- maybe geolocation (pure <<< Right <<< locOf) vibe.place
        returning <- liftEffect $ rememberedUser session
        joined <- joinSession session returning
        case joined of
          Right u -> liftEffect (rememberUser session u) $> Just (Started session u located)
          Left e -> pure $ Just $ failed e
    ]
  -- Choosing where the group is eating, from the lobby or when there's no location
  OpenPicker | not lobby.vibe.locked -> InLobby lobby { picker = Just newPicker } /\ []
  ChoosePlace f | not lobby.vibe.locked ->
    let
      place = toPlace f
    in
      InLobby lobby { picker = Nothing, vibe = lobby.vibe { place = Just place } }
        /\ [ setPlace lobby.session (Just place) <#> savedVibe ]
  ClearPlace | not lobby.vibe.locked ->
    InLobby lobby { picker = Nothing, vibe = lobby.vibe { place = Nothing } }
      /\ [ setPlace lobby.session Nothing <#> savedVibe ]
  _ -> InLobby lobby /\ []
