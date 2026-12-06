-- | What `update` asks the outside world to do, as plain data. `update`
-- | stays pure and its tests can say exactly which effects a message
-- | starts; `Tender.Run` carries them out.
module Tender.Effects
  ( Effect(..)
  , Updated
  , seconds
  , pollEvery
  , retryEvery
  , placeChangedFor
  , copiedFor
  , toastFor
  , toastSlide
  , firstHeartbeat
  , vibeNewsFor
  , undoFor
  , reportShown
  ) where

import Prelude

import Data.Either (Either)
import Data.Generic.Rep (class Generic)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Data.Tuple (Tuple)
import Effect.Aff (Milliseconds(..))
import Tender.Api (WantedRequest)
import Tender.Browser (LocationProblem)
import Tender.Message (Message)
import Tender.Model (Decision, Model, Swipe, screenName)
import Tender.Types (Loc, Place, Report, SessionId, UserId)

-- | The next model, and what to do next
type Updated = Tuple Model (Array Effect)

-- | Each effect says which message `Tender.Run` answers with, if any
data Effect
  -- | Answers with the message after the wait
  = After Milliseconds Message
  -- | Start again from the session in the url
  | Reload
  -- | Ask before leaving this session for a new one
  | ConfirmNewSession
  -- | The session in the url, or a new one: answers JoinSession, or
  -- | FailedToLoad
  | OpenSession
  -- | Fetch the session's vibe: answers VibePolled, or PollVibe after a
  -- | while if the check failed
  | CheckVibe SessionId
  -- | Save part of the lobby's vibe. Each answers VibeSaved; a failed save
  -- | answers nothing, and the lobby's next check brings the vibe back.
  | StoreChips SessionId (Array String)
  | StoreCeiling SessionId (Maybe Int)
  | StoreCraving SessionId String
  | StorePlace SessionId (Maybe Place)
  -- | Take the cursor out of the field with this id, which closes the keyboard
  | LeaveField String
  -- | Share the invite link, or copy it: answers LinkCopied when copied
  | ShareLink SessionId
  -- | The invite link, to show as a QR code: answers InviteCodeShown
  | ReadInviteLink SessionId
  -- | Save a craving still being typed, find where to search from (the
  -- | chosen place, or the user's location) and join: answers Started, or
  -- | FailedToLoad
  | Join { session :: SessionId, craving :: Maybe String, place :: Maybe Place }
  -- | The first search: answers Loaded, LocationFailed when there was
  -- | nowhere to search from, or FailedToLoad
  | FirstSearch SessionId UserId (Either LocationProblem Loc)
  -- | Search the ring past this many metres while swiping: answers Widened
  | Widen UserId (Maybe Loc) Number
  -- | Fetch the vibe to change it: answers VibeLoaded, or VibeLoadFailed with why
  | LoadVibe SessionId
  -- | Change the vibe for everyone: answers VibeApplied, or VibeRefused with why
  | StoreWanted SessionId WantedRequest
  -- | Search again, as the vibe changed: answers Reloaded, ReloadFailed, or
  -- | FailedToLoad if the session is gone
  | SearchAgain UserId (Maybe Loc)
  -- | More at the same radius as the cards run low: answers GotMore,
  -- | MoreFailed, or FailedToLoad if the session is gone
  | GetMore UserId (Maybe Loc)
  -- | Search past this many metres once none are left: answers Loaded
  | SearchPast UserId (Maybe Loc) Number
  -- | Look up places by name: answers PlacesFound
  | LookUpPlaces String
  -- | Find the user's location again: answers Started
  | Locate SessionId UserId
  -- | Make the place the session's and start from it: answers Started
  | StartAt SessionId UserId Place
  -- | Fly the card off and send the decision: answers Decided, NotSent if
  -- | it didn't get through, or FailedToLoad if the session is gone
  | SendSwipe UserId Decision
  -- | Send an unsent swipe again: answers Resent, or RetryUnsent after a while
  | Resend UserId Decision
  -- | Take back a swipe: answers Undid
  | TakeBack UserId Swipe
  -- | Tell the server the user is still here: answers HeardBack, or
  -- | Heartbeat after this many seconds while the page is hidden
  | SendHeartbeat UserId Int
  | Vibrate
  -- | Tell the server about an error the app showed. Answers nothing, and
  -- | a failure to tell it is ignored.
  | ReportError Report

derive instance Eq Effect
derive instance Generic Effect _
instance Show Effect where
  show = genericShow

-- | Whole seconds, as the backend gives the heartbeat interval
seconds :: Int -> Milliseconds
seconds n = Milliseconds (1000.0 * toNumber n)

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

-- | How long the news that the vibe changed stays up
vibeNewsFor :: Milliseconds
vibeNewsFor = Milliseconds 5000.0

-- | How long the news of this person's own change stays up, with its Undo
undoFor :: Milliseconds
undoFor = Milliseconds 8000.0

-- | Soon after the first search, so the server knows what the user was shown
firstHeartbeat :: Milliseconds
firstHeartbeat = Milliseconds 2000.0

-- | Report an error shown on the model's screen, for a request known by its
-- | route (like "/api/decision") that gave no status
reportShown :: Model -> String -> String -> Effect
reportShown model request message = ReportError { message, screen: screenName model, request: Just request, status: Nothing }
