-- | The app follows the Elm architecture (through Flame): `view` draws the
-- | model, the user and the server send messages, and `update` returns the
-- | next model and effects that send more messages. Where things live:
-- |
-- | - `Tender.Model`: the model, each screen's state, and pure functions on them
-- | - `Tender.Message`: every message, grouped by where it happens
-- | - `Tender.App` (here): `update` for messages that apply anywhere (errors,
-- |   keys, joining, the place lookup), handing the rest to
-- |   - `Tender.App.Lobby`: choosing the vibe and the place, inviting, starting
-- |   - `Tender.App.Session`: swiping, undo, matches, who's here, sheets
-- | - `Tender.Effects`: the effects `update` returns, and how long they wait
-- | - `Tender.View` and `Tender.View.*`: what each model looks like
-- | - `Tender.Api`, `Tender.Browser`: the server and the browser
module Tender.App
  ( init
  , step
  , keyMessage
  , locationText
  , update
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (trim)
import Data.Tuple.Nested ((/\))
import Flame (Update)
import Tender.App.Lobby (inLobby)
import Tender.App.Session (inSession)
import Tender.Browser (LocationProblem(..))
import Tender.Effects (Effect(..), Updated, firstHeartbeat)
import Tender.Message (Message(..))
import Tender.Model (LobbySheet(..), Lookup(..), Model(..), NoLocation, Screen(..), Sheet(..), newLobby, newPicker, newSwiper, pickerOf, sheetOpen, toPlace, withPicker, looking, shownResults)
import Tender.Run (run)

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
-- | lobby the big QR code, then the place lookup, then the vibe box; while
-- | swiping the match screen, then a sheet. Undo and the arrow keys don't
-- | reach past an open sheet.
keyMessage :: Model -> String -> Maybe Message
keyMessage model key = case model, key of
  InLobby lobby, "Escape" -> case lobby.sheet, lobby.vibeBox of
    Just BigQR, _ -> Just ToggleQR
    Just (PlacePicker _), _ -> Just ClosePicker
    Nothing, Just _ -> Just CloseVibe
    Nothing, Nothing -> Nothing
  Active _ (Matched _), "Escape" -> Just Continue
  Active swiper _, "Escape" -> closing <$> swiper.sheet
  Active swiper _, _ | sheetOpen swiper -> Nothing
  Active _ _, "Backspace" -> Just Undo
  Active _ _, "z" -> Just Undo
  Active _ (Swiping _), "ArrowRight" -> Just Like
  Active _ (Swiping _), "ArrowLeft" -> Just Dislike
  _, _ -> Nothing

-- | The message that closes the sheet
closing :: Sheet -> Message
closing = case _ of
  MatchesSheet -> ToggleMatches
  SessionSheet -> ToggleSession
  DetailsSheet -> ToggleDetails

-- | Initial state of the app
init :: Model
init = Loading

-- | `update` is called to handle events
-- | `step`, as Flame runs it: with its effects carried out
update :: Update Model Message
update model message = map (map run) (step model message)

-- | The next model, and the effects to carry out. Pure, so the tests can
-- | check exactly what each message does.
step :: Model -> Message -> Updated
step model = case model, _ of
  _, FailedToLoad e -> ServerError e /\ []
  _, KeyPressed key -> maybe (model /\ []) (step model) (keyMessage model key)
  _, Retry -> model /\ [ Reload ]
  _, NewSession -> model /\ [ ConfirmNewSession ]
  _, DetermineSession -> model /\ [ OpenSession ]
  _, JoinSession session link ->
    InLobby (newLobby session link) /\ [ CheckVibe session ]
  _, Started session user located ->
    Active (newSwiper session user (either (const Nothing) Just located)) Fetching
      /\ [ FirstSearch session user located, After firstHeartbeat Heartbeat ]
  _, LocationFailed session user problem serverSaid ->
    NeedLocation { session, user, message: locationText problem <> " " <> serverSaid, picker: Nothing } /\ []
  _, ClosePicker -> withPicker model (const Nothing) /\ []
  _, PlaceQuery q -> withPicker model (map _ { query = q }) /\ []
  _, FindPlaces -> case pickerOf model of
    -- The backend says if it's too short or long, as it checks anyway
    Just p | not (looking p.lookup) ->
      withPicker model (map _ { lookup = Looking (shownResults p.lookup) })
        /\ [ LookUpPlaces (trim p.query) ]
    _ -> model /\ []
  _, PlacesFound found ->
    withPicker model (map _ { lookup = either LookupFailed Results found }) /\ []
  InLobby lobby, message -> inLobby lobby message
  NeedLocation n, message -> needingLocation n message
  Active swiper screen, message -> inSession swiper screen message
  -- Anything else is a stale message, e.g. from a double click
  _, _ -> model /\ []

-- | Joined, but with nowhere to search from yet
needingLocation :: NoLocation -> Message -> Updated
needingLocation n@{ session, user } = case _ of
  RetryLocation ->
    Loading /\ [ Locate session user ]
  OpenPicker -> NeedLocation n { picker = Just newPicker } /\ []
  -- Nobody has a location yet, so the session isn't locked and this sticks
  ChoosePlace f -> Loading /\ [ StartAt session user (toPlace f) ]
  _ -> NeedLocation n /\ []
