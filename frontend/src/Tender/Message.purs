-- | Everything that can happen to the app: what the user does, and what
-- | comes back from the server and the browser
module Tender.Message
  ( Message(..)
  , LobbyMessage(..)
  , PickerMessage(..)
  , InviteMessage(..)
  , SessionMessage(..)
  ) where

import Prelude

import Data.Either (Either)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe)
import Data.Show.Generic (genericShow)
import Tender.Api (DecisionResponse, PresenceResponse, RestaurantsResponse, UndoResponse, WantedResponse)
import Tender.Browser (LocationProblem)
import Tender.Model (Decision, Swipe)
import Tender.Types (ErrorMessage, Failure, Found, Loc, RestaurantId, Revision, SessionId, Url, UserId)
import Tender.Vibe (Vibe)

-- | Everything `update` reacts to. The messages for one area are their own
-- | type, so the function that handles that area has to handle all of
-- | them. A message for an area the user has left, e.g. a late reply, is
-- | ignored.
data Message
  -- Starting, joining and leaving
  = DetermineSession
  | JoinSession SessionId Url
  -- | Joined, with the user's location or why it couldn't be found
  | Started SessionId UserId (Either LocationProblem Loc)
  -- | The search had no location to use, with why the user's couldn't be
  -- | found and what the server said
  | LocationFailed SessionId UserId LocationProblem ErrorMessage
  -- | Ask for the user's location again, staying in the session
  | RetryLocation
  | FailedToLoad Failure
  -- | Start again from the session in the url
  | Retry
  -- | Leave this session for a new one
  | NewSession
  -- | A key pressed anywhere on the page
  | KeyPressed String
  | Lobby LobbyMessage
  | Picker PickerMessage
  | Invite InviteMessage
  | Session SessionMessage

-- | Waiting in the lobby
data LobbyMessage
  = ToggleChip String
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
  | StartSwiping

-- | Choosing where the group is eating, instead of using locations, from
-- | the lobby or when there's no location
data PickerMessage
  = OpenPicker
  | ClosePicker
  | PlaceQuery String
  | FindPlaces
  | PlacesFound (Either ErrorMessage (Array Found))
  | ChoosePlace Found
  -- | Back to everyone's own locations
  | ClearPlace

-- | Inviting, from the lobby or the session sheet
data InviteMessage
  = ShareInvite
  | LinkCopied
  | HideCopied

-- | Swiping, between cards, and what's over them
data SessionMessage
  -- | The restaurants from the first search, or from searching again once none were left
  = Loaded RestaurantsResponse
  -- | The restaurants in the new ring after searching further while swiping
  | Widened RestaurantsResponse
  -- | The restaurants after someone changed the vibe while swiping
  | Reloaded RestaurantsResponse
  -- | Searching with the changed vibe failed. The cards stay, and the next
  -- | heartbeat tries again.
  | ReloadFailed
  -- | More at the same radius, as the cards ran low
  | GotMore RestaurantsResponse
  -- | Getting more failed, so the next step is searching further
  | MoreFailed
  -- | Stop pointing out the change to the vibe with this revision
  | VibeNewsSeen Revision
  | SearchFurther
  | NextPhoto
  | PreviousPhoto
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
  | ToggleMatches
  | ToggleSession
  | ToggleDetails
  -- | Start changing the vibe, from the session sheet
  | EditVibe
  -- | The vibe as it is now, to change
  | VibeLoaded Vibe
  | VibeLoadFailed ErrorMessage
  | EditChip String
  | EditCraving String
  -- | Done typing the craving: Enter closes the keyboard, as in the lobby
  | CravingDone
  | EditCeiling (Maybe Int)
  -- | Change it for everyone
  | ApplyVibe
  | VibeApplied WantedResponse
  | VibeRefused ErrorMessage
  -- | Back to the session sheet without changing it
  | CancelEdit
  -- | Put the vibe back to what this person changed it from
  | UndoVibeChange
  -- | Show the invite link's QR code over the session sheet
  | ShowInviteCode
  -- | The invite link, to show as a QR code
  | InviteCodeShown Url
  -- | Close the QR code, back to the session sheet
  | HideInviteCode
  | DismissWarning

derive instance Eq Message
derive instance Generic Message _
instance Show Message where
  show = genericShow

derive instance Eq LobbyMessage
derive instance Generic LobbyMessage _
instance Show LobbyMessage where
  show = genericShow

derive instance Eq PickerMessage
derive instance Generic PickerMessage _
instance Show PickerMessage where
  show = genericShow

derive instance Eq InviteMessage
derive instance Generic InviteMessage _
instance Show InviteMessage where
  show = genericShow

derive instance Eq SessionMessage
derive instance Generic SessionMessage _
instance Show SessionMessage where
  show = genericShow
