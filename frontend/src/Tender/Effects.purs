-- | Effects `update` returns, each answering with the message, if any,
-- | that tells `update` how it went
module Tender.Effects
  ( Updated
  , after
  , perform
  , savedVibe
  , shareInvite
  , pollVibe
  , retryLater
  , swipeFailed
  , failed
  , errorText
  , orFail
  , seconds
  , pollEvery
  , placeChangedFor
  , copiedFor
  , toastFor
  , toastSlide
  , firstHeartbeat
  ) where

import Prelude

import Data.Either (Either(..), either)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay)
import Effect.Class (liftEffect)
import Tender.Api (ApiError(..), getVibe)
import Tender.Browser (Shared(..), shareOrCopy)
import Tender.Message (Message(..))
import Tender.Model (Decision, Model)
import Tender.Types (ErrorMessage, SessionId, Url)
import Tender.Vibe (Vibe)

-- | A swipe that didn't get through is kept, unless the session is gone
swipeFailed :: Decision -> ApiError -> Message
swipeFailed d = case _ of
  Failed _ -> NotSent d
  other -> failed other

-- | Run an effect that has nothing to report back
perform :: Effect Unit -> Aff (Maybe Message)
perform effect = liftEffect effect $> Nothing

-- | The vibe as saved by the backend. A failed save keeps what is shown,
-- | and the lobby's next check brings the session's vibe back.
savedVibe :: ∀ e. Either e Vibe -> Maybe Message
savedVibe = either (const Nothing) (Just <<< VibeSaved)

-- | The next model, and the effects that send `update` more messages
type Updated = Tuple Model (Array (Aff (Maybe Message)))

-- | Send the message after a while
after :: Milliseconds -> Message -> Aff (Maybe Message)
after wait message = delay wait $> Just message

-- | How long things wait before the next step
pollEvery :: Milliseconds
pollEvery = Milliseconds 3000.0

retryEvery :: Milliseconds
retryEvery = Milliseconds 5000.0

placeChangedFor :: Milliseconds
placeChangedFor = Milliseconds 3000.0

copiedFor :: Milliseconds
copiedFor = Milliseconds 2000.0

toastFor :: Milliseconds
toastFor = Milliseconds 5000.0

-- | As long as the toast's slide-out animation
toastSlide :: Milliseconds
toastSlide = Milliseconds 250.0

-- | Soon after the first search, so the server knows what the user was shown
firstHeartbeat :: Milliseconds
firstHeartbeat = Milliseconds 2000.0

-- | Wait a few seconds, then send the unsent swipes again
retryLater :: Aff (Maybe Message)
retryLater = after retryEvery RetryUnsent

-- | Show a failed request to the user
failed :: ApiError -> Message
failed = FailedToLoad <<< errorText

errorText :: ApiError -> ErrorMessage
errorText = case _ of
  NotFound e -> e
  Failed e -> e

orFail :: ∀ a. (a -> Message) -> Either ApiError a -> Message
orFail = either failed

-- | Share the invite link, or copy it where the browser can't share, and
-- | say so when it was copied
shareInvite :: Aff Url -> Aff (Maybe Message)
shareInvite link =
  attempt (link >>= shareOrCopy) <#> case _ of
    Right Copied -> Just LinkCopied
    _ -> Nothing

-- | Whole seconds, as the backend gives the heartbeat interval
seconds :: Int -> Milliseconds
seconds n = Milliseconds (1000.0 * toNumber n)

-- | Fetch the session's vibe. A failed check keeps what is shown and tries again later.
pollVibe :: SessionId -> Aff (Maybe Message)
pollVibe session = getVibe session >>= case _ of
  Right v -> pure $ Just (VibePolled v)
  Left _ -> after pollEvery PollVibe
