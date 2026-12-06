-- | The one impure part of the app: carrying out the effects `update` asks
-- | for, and answering with the message each one names
module Tender.Run
  ( run
  , resendFailed
  ) where

import Prelude

import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Effect.Aff (Aff, attempt, delay)
import Effect.Class (liftEffect)
import Tender.Api (ApiError(..), createSession, decide, findPlaces, getRestaurants, getVibe, heartbeat, joinSession, moreRestaurants, reportError, setCeiling, setCraving, setPlace, setVibe, setWanted, undo)
import Tender.Browser (Shared(..), confirmLeave, existingSession, geolocation, leaveField, reload, rememberSession, rememberUser, rememberedUser, shareLink, shareOrCopy, startNewSession, tabHidden, vibrate)
import Tender.Effects (Effect(..), pollEvery, retryEvery, seconds)
import Tender.Message (InviteMessage(..), LobbyMessage(..), Message(..), PickerMessage(..), SessionMessage(..))
import Tender.Model (Decision, locOf)
import Tender.Swipe (flyOut)
import Tender.Swipe as Swipe
import Tender.Types (ErrorMessage, Failure)
import Tender.Vibe (Vibe)

run :: Effect -> Aff (Maybe Message)
run = case _ of
  After wait message -> delay wait $> Just message
  Reload -> liftEffect reload $> Nothing
  ConfirmNewSession -> liftEffect do
    leave <- confirmLeave
    when leave startNewSession
    pure Nothing
  OpenSession -> Just <$> do
    found <- liftEffect existingSession
    session <- maybe createSession (pure <<< Right) found
    case session of
      Left e -> pure $ failed e
      Right s -> liftEffect do
        rememberSession s
        JoinSession s <$> shareLink s
  CheckVibe session -> getVibe session >>= case _ of
    Right v -> pure $ Just (Lobby (VibePolled v))
    Left _ -> run (After pollEvery (Lobby PollVibe))
  StoreChips session chips -> setVibe session chips <#> savedVibe
  StoreCeiling session most -> setCeiling session most <#> savedVibe
  StoreCraving session typed -> setCraving session typed <#> savedVibe
  StorePlace session place -> setPlace session place <#> savedVibe
  LeaveField id -> liftEffect (leaveField id) $> Nothing
  ShareLink session ->
    attempt (liftEffect (shareLink session) >>= shareOrCopy) <#> case _ of
      Right Copied -> Just (Invite LinkCopied)
      _ -> Nothing
  ReadInviteLink session -> liftEffect (shareLink session) <#> Just <<< Session <<< InviteCodeShown
  Join { session, craving, place } -> do
    for_ craving (void <<< setCraving session)
    located <- maybe geolocation (pure <<< Right <<< locOf) place
    returning <- liftEffect $ rememberedUser session
    joined <- joinSession session returning
    case joined of
      Right u -> liftEffect (rememberUser session u) $> Just (Started session u located)
      Left e -> pure $ Just $ failed e
  FirstSearch session user located ->
    let
      loc = either (const Nothing) Just located
      -- Only reached when nobody else in the session has a location either
      noLocation problem e = LocationFailed session user problem (errorText e)
    in
      Just <<< either (either noLocation (const failed) located) (Session <<< Loaded) <$> getRestaurants user loc Nothing
  Widen user loc from -> Just <<< either failed (Session <<< Widened) <$> getRestaurants user loc (Just from)
  LoadVibe session -> getVibe session <#> Just <<< Session <<< either (VibeLoadFailed <<< errorText) VibeLoaded
  StoreWanted session wanted -> setWanted session wanted <#> Just <<< Session <<< either (VibeRefused <<< errorText) VibeApplied
  -- Only a vanished session is worth stopping for; otherwise the cards stay
  SearchAgain user loc -> getRestaurants user loc Nothing <#> Just <<< case _ of
    Right found -> Session (Reloaded found)
    Left (Failed _) -> Session ReloadFailed
    Left gone -> failed gone
  GetMore user loc -> moreRestaurants user loc <#> Just <<< case _ of
    Right found -> Session (GotMore found)
    Left (Failed _) -> Session MoreFailed
    Left gone -> failed gone
  SearchPast user loc from -> Just <<< either failed (Session <<< Loaded) <$> getRestaurants user loc (Just from)
  LookUpPlaces query -> Just <<< Picker <<< PlacesFound <<< lmap errorText <$> findPlaces query
  Locate session user -> Just <<< Started session user <$> geolocation
  StartAt session user place -> setPlace session (Just place) $> Just (Started session user (Right (locOf place)))
  SendSwipe user decision -> do
    liftEffect $ flyOut (if decision.liked then Swipe.Right else Swipe.Left)
    decide user decision.id decision.liked <#> Just <<< either (swipeFailed decision) (Session <<< Decided decision)
  Resend user d -> decide user d.id d.liked >>= either resendFailed (const (pure (Just (Session Resent))))
  TakeBack user swipe -> undo user swipe.restaurant.id <#> Just <<< Session <<< Undid swipe <<< either (const Nothing) Just
  SendHeartbeat user wait -> do
    hidden <- liftEffect tabHidden
    if hidden then run (After (seconds wait) (Session Heartbeat))
    else Just <<< Session <<< HeardBack <<< either (const Nothing) Just <$> heartbeat user
  Vibrate -> liftEffect vibrate $> Nothing
  ReportError report -> reportError report $> Nothing

-- | A resent swipe that fails again waits for another go, unless the
-- | session is gone
resendFailed :: ApiError -> Aff (Maybe Message)
resendFailed = case _ of
  Failed _ -> run (After retryEvery (Session RetryUnsent))
  other -> pure (Just (failed other))

-- | A swipe that didn't get through is kept, unless the session is gone
swipeFailed :: Decision -> ApiError -> Message
swipeFailed d = case _ of
  Failed _ -> Session (NotSent d)
  other -> failed other

-- | The vibe as saved by the backend
savedVibe :: ∀ e. Either e Vibe -> Maybe Message
savedVibe = either (const Nothing) (Just <<< Lobby <<< VibeSaved)

-- | Show a failed request to the user
failed :: ApiError -> Message
failed = FailedToLoad <<< failure

failure :: ApiError -> Failure
failure = case _ of
  NotFound f -> f
  Failed f -> f

errorText :: ApiError -> ErrorMessage
errorText = _.message <<< failure
