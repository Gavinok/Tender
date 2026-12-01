-- | Everything that can happen to the app: what the user does, and what
-- | comes back from the server and the browser
module Tender.Message
  ( Message(..)
  ) where

import Prelude

import Data.Either (Either)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe)
import Data.Show.Generic (genericShow)
import Tender.Api (DecisionResponse, PresenceResponse, RestaurantsResponse, UndoResponse)
import Tender.Browser (LocationProblem)
import Tender.Model (Decision, Swipe)
import Tender.Types (ErrorMessage, Found, Loc, RestaurantId, SessionId, Url, UserId)
import Tender.Vibe (Vibe)

-- | Everything `update` reacts to, grouped by where it happens. Messages
-- | that arrive in the wrong state, e.g. a late reply, are ignored.
data Message
  -- Starting, joining and leaving
  = DetermineSession
  | JoinSession SessionId Url
  | StartSwiping
  -- | Joined, with the user's location or why it couldn't be found
  | Started SessionId UserId (Either LocationProblem Loc)
  -- | The search had no location to use, with why the user's couldn't be
  -- | found and what the server said
  | LocationFailed SessionId UserId LocationProblem ErrorMessage
  -- | Ask for the user's location again, staying in the session
  | RetryLocation
  | FailedToLoad ErrorMessage
  -- | Start again from the session in the url
  | Retry
  -- | Leave this session for a new one
  | NewSession
  -- | A key pressed anywhere on the page
  | KeyPressed String

  -- The lobby's vibe
  | ToggleChip String
  -- | A chip picked from the suggestions, which stands in for typing
  | PickChip String
  -- | The most a meal can cost a person, or Nothing for any price
  | SetCeiling (Maybe Int)
  -- | The vibe box was tapped into
  | OpenVibe
  -- | Done with the vibe box
  | CloseVibe
  | DraftCraving String
  | SaveCraving
  -- | The vibe as saved after this person changed it
  | VibeSaved Vibe
  -- | The vibe as fetched by the lobby's regular check, which then schedules the next one
  | VibePolled Vibe
  | PollVibe
  -- | Stop pointing out that the place changed
  | PlaceSeen
  | ToggleQR

  -- Choosing where the group is eating, instead of using locations
  | OpenPicker
  | ClosePicker
  | PlaceQuery String
  | FindPlaces
  | PlacesFound (Either ErrorMessage (Array Found))
  | ChoosePlace Found
  -- | Back to everyone's own locations
  | ClearPlace

  -- Inviting, from the lobby or the session sheet
  | ShareInvite
  | LinkCopied
  | HideCopied

  -- The restaurants to swipe on
  -- | The restaurants from the first search, or from searching again once none were left
  | Loaded RestaurantsResponse
  -- | The restaurants in the new ring after searching further while swiping
  | Widened RestaurantsResponse
  | SearchFurther
  | NextPhoto
  | PreviousPhoto

  -- Swiping, and taking a swipe back
  | Like
  | Dislike
  -- | The decision on this restaurant is saved. Brings the session's matches
  -- | this person is part of, including ones others completed since.
  | Decided Decision DecisionResponse
  -- | A swipe couldn't be sent, so it's kept to try again
  | NotSent Decision
  | RetryUnsent
  -- | The oldest unsent swipe got through
  | Resent
  -- | Take back the last swipe
  | Undo
  -- | The server's answer to taking back this swipe, or Nothing if it
  -- | couldn't be reached
  | Undid Swipe (Maybe UndoResponse)

  -- Matches and who's here
  -- | Skip past the current match and keep swiping
  | Continue
  -- | Stop mentioning this match over the cards, if it's still the one shown
  | HideToast RestaurantId
  -- | The toast has slid away
  | ToastGone RestaurantId
  -- | Time to tell the server the user is still here
  | Heartbeat
  -- | Who is in the session and the user's matches, or Nothing if the
  -- | heartbeat failed
  | HeardBack (Maybe PresenceResponse)

  -- Sheets and notices over the cards
  | ToggleMatches
  | ToggleSession
  | ToggleDetails
  | DismissWarning

derive instance Eq Message
derive instance Generic Message _
instance Show Message where
  show = genericShow
