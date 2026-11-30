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
  , keyMessage
  , locationText
  , update
  ) where

import Prelude

import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (trim)
import Data.Tuple.Nested ((/\))
import Effect.Class (liftEffect)
import Flame (Update)
import Tender.Api (createSession, findPlaces, getRestaurants, setPlace)
import Tender.App.Lobby (inLobby)
import Tender.App.Session (inSession)
import Tender.Browser (LocationProblem(..), confirmLeave, existingSession, geolocation, reload, rememberSession, shareLink, startNewSession)
import Tender.Effects (Updated, after, errorText, failed, firstHeartbeat, perform, pollVibe)
import Tender.Message (Message(..))
import Tender.Model (Model(..), NoLocation, Screen(..), Sheet(..), locOf, newLobby, newPicker, newSwiper, pickerOf, sheetOpen, toPlace, withPicker)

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
  InLobby lobby, "Escape"
    | lobby.bigQR -> Just ToggleQR
    | isJust lobby.picker -> Just ClosePicker
    | lobby.vibeOpen -> Just CloseVibe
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
update :: Update Model Message
update model = case model, _ of
  _, FailedToLoad e -> ServerError e /\ []
  _, KeyPressed key -> maybe (model /\ []) (update model) (keyMessage model key)
  _, Retry -> model /\ [ perform reload ]
  _, NewSession -> model /\
    [ liftEffect do
        leave <- confirmLeave
        when leave startNewSession
        pure Nothing
    ]
  _, DetermineSession -> model /\
    [ Just <$> do
        found <- liftEffect existingSession
        session <- maybe createSession (pure <<< Right) found
        case session of
          Left e -> pure $ failed e
          Right s -> liftEffect do
            rememberSession s
            JoinSession s <$> shareLink s
    ]
  _, JoinSession session link ->
    InLobby (newLobby session link) /\ [ pollVibe session ]
  _, Started session user located ->
    let
      loc = either (const Nothing) Just located
      -- Only reached when nobody else in the session has a location either
      noLocation problem e = LocationFailed session user problem (errorText e)
    in
      Active (newSwiper session user loc) Fetching
        /\
          [ Just <<< either (either noLocation (const failed) located) Loaded <$> getRestaurants user loc Nothing
          , after firstHeartbeat Heartbeat
          ]
  _, LocationFailed session user problem serverSaid ->
    NeedLocation { session, user, message: locationText problem <> " " <> serverSaid, picker: Nothing } /\ []
  _, ClosePicker -> withPicker model (const Nothing) /\ []
  _, PlaceQuery q -> withPicker model (map _ { query = q }) /\ []
  _, FindPlaces -> case pickerOf model of
    -- The backend says if it's too short or long, as it checks anyway
    Just p | not p.searching ->
      withPicker model (map _ { searching = true, problem = Nothing })
        /\ [ Just <<< PlacesFound <<< lmap errorText <$> findPlaces (trim p.query) ]
    _ -> model /\ []
  _, PlacesFound found ->
    withPicker model (map \p -> either (\e -> p { searching = false, problem = Just e }) (\fs -> p { searching = false, results = Just fs }) found) /\ []
  InLobby lobby, message -> inLobby lobby message
  NeedLocation n, message -> needingLocation n message
  Active swiper screen, message -> inSession swiper screen message
  -- Anything else is a stale message, e.g. from a double click
  _, _ -> model /\ []

-- | Joined, but with nowhere to search from yet
needingLocation :: NoLocation -> Message -> Updated
needingLocation n@{ session, user } = case _ of
  RetryLocation ->
    Loading /\ [ Just <<< Started session user <$> geolocation ]
  OpenPicker -> NeedLocation n { picker = Just newPicker } /\ []
  -- Nobody has a location yet, so the session isn't locked and this sticks
  ChoosePlace f ->
    let
      place = toPlace f
    in
      Loading /\ [ setPlace session (Just place) $> Just (Started session user (Right (locOf place))) ]
  _ -> NeedLocation n /\ []
