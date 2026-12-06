-- | The app follows the Elm architecture (through Flame): `view` draws the
-- | model, the user and the server send messages, and `step` returns the
-- | next model and the effects to carry out, as data. `update` is `step`
-- | with its effects run. Where things live:
-- |
-- | - `Tender.Model`: the model, each screen's state, and pure functions on them
-- | - `Tender.Message`: every message, a type per area
-- | - `Tender.App` (here): `step` for messages that apply anywhere (errors,
-- |   keys, joining, the place lookup, inviting), handing the rest to
-- |   - `Tender.App.Lobby`: choosing the vibe, and starting
-- |   - `Tender.App.Session`: swiping, undo, matches, who's here, sheets
-- | - `Tender.Effects`: the effects `step` asks for, and how long they wait
-- | - `Tender.Run`: carries them out, the only part that talks to the server
-- |   and the browser (through `Tender.Api` and `Tender.Browser`)
-- | - `Tender.View` and `Tender.View.*`: what each model looks like
module Tender.App
  ( init
  , step
  , keyMessage
  , locationText
  , update
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Data.Tuple.Nested ((/\))
import Flame (Update)
import Tender.App.Lobby (inLobby)
import Tender.App.Session (inSession)
import Tender.Browser (LocationProblem(..))
import Tender.Effects (Effect(..), Updated, copiedFor, firstHeartbeat)
import Tender.Message (InviteMessage(..), LobbyMessage(..), Message(..), PickerMessage(..), SessionMessage(..))
import Tender.Model (LobbySheet(..), Lookup(..), Model(..), Screen(..), Sheet(..), looking, newLobby, newPicker, newSwiper, pickerOf, sheetOpen, screenName, shownResults, toPlace, withPicker)
import Tender.Run (run)
import Tender.Types (Failure)

-- | What went wrong finding the user's location, and what they can do
locationText :: LocationProblem -> String
locationText = case _ of
  Blocked -> "Location is blocked for this site. Allow it from the icon at the left of the address bar, then try again."
  DeviceOff -> "Your browser allows Tender to see your location, but your device isn't sharing it with the browser. Turn on location for your browser in your device's settings."
  NotAllowed -> "Tender didn't get permission to see your location. Try again and allow it when your browser asks."
  Unavailable -> "Your device couldn't work out where you are."
  TimedOut -> "Finding your location took too long."
  Unsupported -> "This browser can't share your location with Tender."

-- | What a key does, if anything. Escape closes whatever is on top: in the
-- | lobby the big QR code or the place lookup, then the vibe box; while
-- | swiping the match screen, then a sheet. Undo and the arrow keys don't
-- | reach past an open sheet.
keyMessage :: Model -> String -> Maybe Message
keyMessage model key = case model, key of
  InLobby lobby, "Escape" -> case lobby.sheet, lobby.vibeBox of
    Just BigQR, _ -> Just (Lobby ToggleQR)
    Just (PlacePicker _), _ -> Just (Picker ClosePicker)
    Nothing, Just _ -> Just (Lobby CloseVibe)
    Nothing, Nothing -> Nothing
  Active _ (Matched _), "Escape" -> Just (Session Continue)
  Active swiper _, "Escape" -> Session <<< closing <$> swiper.sheet
  Active swiper _, _ | sheetOpen swiper -> Nothing
  Active _ _, "Backspace" -> Just (Session Undo)
  Active _ _, "z" -> Just (Session Undo)
  Active _ (Swiping _), "ArrowRight" -> Just (Session Like)
  Active _ (Swiping _), "ArrowLeft" -> Just (Session Dislike)
  _, _ -> Nothing

-- | The message that closes the sheet
closing :: Sheet -> SessionMessage
closing = case _ of
  MatchesSheet -> ToggleMatches
  SessionSheet -> ToggleSession
  DetailsSheet -> ToggleDetails
  VibeEditor _ -> CancelEdit
  InviteCode _ -> HideInviteCode

-- | Initial state of the app
init :: Model
init = Loading

-- | `step`, as Flame runs it: with its effects carried out
update :: Update Model Message
update model message = map (map run) (step model message)

-- | The next model, and the effects to carry out. Pure, so the tests can
-- | check exactly what each message does.
step :: Model -> Message -> Updated
step model = case model, _ of
  _, FailedToLoad f ->
    ServerError f.message
      /\ [ ReportError { message: f.message, screen: screenName model, request: Just f.request, status: f.status } ]
  _, KeyPressed key -> maybe (model /\ []) (step model) $ keyMessage model key
  _, Retry -> model /\ [ Reload ]
  _, NewSession -> model /\ [ ConfirmNewSession ]
  _, DetermineSession -> model /\ [ OpenSession ]
  _, JoinSession session link ->
    InLobby (newLobby session link) /\ [ CheckVibe session ]
  _, Started session user located ->
    Active (newSwiper session user (either (const Nothing) Just located)) Fetching
      /\ [ FirstSearch session user located, After firstHeartbeat (Session Heartbeat) ]
  _, LocationFailed session user problem serverSaid ->
    NeedLocation { session, user, message: locationText problem <> " " <> serverSaid, picker: Nothing } /\ []
  NeedLocation { session, user }, RetryLocation -> Loading /\ [ Locate session user ]
  _, Picker message -> picking model message
  _, Invite message -> inviting model message
  InLobby lobby, Lobby message -> inLobby lobby message
  Active swiper screen, Session message -> inSession swiper screen message
  -- A message for somewhere the user has left, e.g. a late reply
  _, _ -> model /\ []

-- | The place lookup, open in the lobby or when there's no location
picking :: Model -> PickerMessage -> Updated
picking model = case _ of
  OpenPicker -> case model of
    InLobby lobby | not lobby.vibe.locked -> InLobby lobby { sheet = Just (PlacePicker newPicker) } /\ []
    NeedLocation n -> NeedLocation n { picker = Just newPicker } /\ []
    _ -> model /\ []
  ClosePicker -> withPicker model (const Nothing) /\ []
  PlaceQuery q -> withPicker model (map _ { query = q }) /\ []
  FindPlaces -> case pickerOf model of
    -- The backend says if it's too short or long, as it checks anyway
    Just p | not (looking p.lookup) ->
      withPicker model (map _ { lookup = Looking (shownResults p.lookup) })
        /\ [ LookUpPlaces (trim p.query) ]
    _ -> model /\ []
  PlacesFound found ->
    withPicker model (map _ { lookup = either (LookupFailed <<< _.message) Results found })
      /\ either (reportLookup model) (const []) found
  ChoosePlace f -> case model of
    InLobby lobby | not lobby.vibe.locked ->
      InLobby lobby { sheet = Nothing, vibe = lobby.vibe { place = Just (toPlace f) } }
        /\ [ StorePlace lobby.session (Just (toPlace f)) ]
    -- Nobody has a location yet, so the session isn't locked and this sticks
    NeedLocation { session, user } -> Loading /\ [ StartAt session user (toPlace f) ]
    _ -> model /\ []
  ClearPlace -> case model of
    InLobby lobby | not lobby.vibe.locked ->
      InLobby lobby { sheet = Nothing, vibe = lobby.vibe { place = Nothing } }
        /\ [ StorePlace lobby.session Nothing ]
    _ -> model /\ []

-- | A failed place lookup, unless it was refused over what the person
-- | typed (a 4xx, such as a query too short): only a network failure or a
-- | server error is worth hearing about
reportLookup :: Model -> Failure -> Array Effect
reportLookup model f = case f.status of
  Just code | code < 500 -> []
  _ -> [ ReportError { message: f.message, screen: screenName model, request: Just f.request, status: f.status } ]

-- | Inviting more people, from the lobby or the session sheet
inviting :: Model -> InviteMessage -> Updated
inviting model = case _, model of
  ShareInvite, InLobby { session } -> model /\ [ ShareLink session ]
  ShareInvite, Active { session } _ -> model /\ [ ShareLink session ]
  LinkCopied, InLobby lobby -> InLobby lobby { copied = true } /\ [ After copiedFor (Invite HideCopied) ]
  LinkCopied, Active swiper screen -> Active swiper { copied = true } screen /\ [ After copiedFor (Invite HideCopied) ]
  HideCopied, InLobby lobby -> InLobby lobby { copied = false } /\ []
  HideCopied, Active swiper screen -> Active swiper { copied = false } screen /\ []
  _, _ -> model /\ []
