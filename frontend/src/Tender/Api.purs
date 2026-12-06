module Tender.Api
  ( ApiError(..)
  , createSession
  , decide
  , undo
  , getRestaurants
  , moreRestaurants
  , heartbeat
  , getVibe
  , setVibe
  , setPlace
  , setCraving
  , setCeiling
  , setWanted
  , findPlaces
  , joinSession
  , reportError
  , routeOf
  -- * The JSON sent and received, shared with the contract tests
  , RestaurantsRequest
  , DecisionRequest
  , UndoRequest
  , PresenceRequest
  , VibeRequest
  , PlaceRequest
  , CeilingRequest
  , WantedRequest
  , ClientErrorRequest
  , RestaurantsResponse
  , DecisionResponse
  , UndoResponse
  , PresenceResponse
  , WantedResponse
  , ErrorResponse
  ) where

import Prelude

import Data.Foldable (foldMap)

import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Array (drop, head, null)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Monoid (guard)
import Data.String (Pattern(..), split, take)
import Effect.Aff (Aff, Error, attempt, message)
import Effect.Class (liftEffect)
import Fetch (Method(..), Response, fetch)
import Tender.Browser (backendUrl, encodeQuery)
import Tender.Report (commit, sendReport)
import Tender.Types (Failure, Report, Found, Loc, Person, Place, Restaurant, RestaurantId, Revision, SessionId(..), UserId(..))
import Tender.Vibe (Chip, Vibe)
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.JSON as JSON

data ApiError
  = NotFound Failure
  | Failed Failure

-- | Bodies the frontend sends. The backend's tests read these, as the
-- | contract tests pin them, with its own decoders.
-- | `more`: carry on from this person's last search at the same radius
type RestaurantsRequest = { user :: UserId, loc :: Maybe Loc, widenFrom :: Maybe Number, more :: Boolean }

type DecisionRequest = { user :: UserId, restaurant :: RestaurantId, liked :: Boolean }

type UndoRequest = { user :: UserId, restaurant :: RestaurantId }

type PresenceRequest = { user :: UserId }

type VibeRequest = { chips :: Array String }

type PlaceRequest = { place :: Maybe Place }

type CravingRequest = { craving :: String }

type CeilingRequest = { ceiling :: Maybe Int }
-- | The whole vibe at once, while swiping. An empty craving means none.
type WantedRequest = { chips :: Array String, craving :: String, ceiling :: Maybe Int }

-- | Bodies the backend sends, beyond the shared types (Vibe, Found, ids).
-- | The contract tests decode the backend's pinned examples as these.
type RestaurantsResponse =
  { restaurants :: Array Restaurant
  , othersLiked :: Array RestaurantId
  , vibe :: Array Chip
  , craving :: Maybe String
  , ceiling :: Maybe Int
  , radius :: Number
  , maxRadius :: Number
  -- | How many times the vibe has changed while swiping, as of this search
  , rev :: Revision
  -- | Whether asking for more would find more at this radius
  , more :: Boolean
  }

-- | `people`: everyone in the session, so progress shows on each swipe
type DecisionResponse = { matches :: Array RestaurantId, othersLiked :: Array RestaurantId, people :: Array Person }

-- | `undone` is false when the like made a match, which stays
type UndoResponse = { undone :: Boolean, matches :: Array RestaurantId, othersLiked :: Array RestaurantId, people :: Array Person }

-- | `next`: seconds until the next heartbeat. `vibeRev`: how many times the
-- | vibe has changed while swiping; newer than the search's means search again.
-- | `vibeChangesLeft`: how many more times it can change this hour.
type PresenceResponse = { people :: Array Person, matches :: Array RestaurantId, next :: Int, vibeRev :: Revision, vibeChangesLeft :: Int }

-- | The vibe as changed while swiping, and its new revision
type WantedResponse = { vibe :: Array Chip, craving :: Maybe String, ceiling :: Maybe Int, rev :: Revision }

type ErrorResponse = { error :: String }

-- | The report of an error the app showed, as sent to /api/client-error.
-- | The backend cuts each field to a length it allows.
type ClientErrorRequest =
  { kind :: String
  , message :: String
  , screen :: String
  , request :: Maybe String
  , status :: Maybe Int
  , commit :: String
  }

-- | The route a path is for, without the ids in it, e.g. "vibe/abc?x=1"
-- | is "/api/vibe/:session". Only the session is ever in a path.
routeOf :: String -> String
routeOf path = "/api/" <> fromMaybe "" (head segments) <> guard (not (null (drop 1 segments))) "/:session"
  where
  segments = split (Pattern "/") (fromMaybe path (head (split (Pattern "?") path)))

-- | Decode a 200 response, or use the message from an error response
decode
  :: ∀ a
   . ReadForeign a
  => String
  -> Either Error Response
  -> Aff (Either ApiError a)
decode path (Left e) = pure $ Left $ Failed { message: "Could not reach the server: " <> message e, request: routeOf path, status: Nothing }
decode path (Right { status, text }) = text <#> \body -> case status of
  200 -> lmap (failure Nothing <<< ("Unexpected response: " <> _) <<< show) (JSON.readJSON body)
  404 -> Left $ NotFound $ { message: errorMessage body, request: routeOf path, status: Just status }
  _ -> Left $ failure (Just status) (errorMessage body)
  where
  failure code message = Failed { message, request: routeOf path, status: code }
  errorMessage body = case JSON.readJSON body of
    Right ({ error } :: ErrorResponse) -> error
    Left _ -> "The server responded with " <> show status

get :: ∀ a. ReadForeign a => String -> Aff (Either ApiError a)
get path = do
  url <- liftEffect $ backendUrl path
  decode path =<< attempt (fetch url { method: GET })

post :: ∀ body a. WriteForeign body => ReadForeign a => String -> body -> Aff (Either ApiError a)
post path body = do
  url <- liftEffect $ backendUrl path
  decode path =<< attempt
    ( fetch url
        { method: POST
        , headers: { "Content-Type": "application/json" }
        , body: JSON.writeJSON body
        }
    )

createSession :: Aff (Either ApiError SessionId)
createSession = get "newsession"

-- | Say the user is still here. Answers with everyone in the session and
-- | the restaurants the user and someone else both liked.
heartbeat :: UserId -> Aff (Either ApiError PresenceResponse)
heartbeat user = post "presence" ({ user } :: PresenceRequest)

getVibe :: SessionId -> Aff (Either ApiError Vibe)
getVibe (SessionId s) = get ("vibe/" <> s)

-- | Set the session's chips. Ignored once someone has started swiping.
setVibe :: SessionId -> Array String -> Aff (Either ApiError Vibe)
setVibe (SessionId s) chosen = post ("vibe/" <> s) ({ chips: chosen } :: VibeRequest)

-- | Set where the session is eating, or with Nothing go back to everyone's
-- | own locations. Ignored once someone has started swiping.
setPlace :: SessionId -> Maybe Place -> Aff (Either ApiError Vibe)
setPlace (SessionId s) place = post ("place/" <> s) ({ place } :: PlaceRequest)

-- | Set what the session is craving, "" to clear it. Ignored once someone
-- | has started swiping.
setCraving :: SessionId -> String -> Aff (Either ApiError Vibe)
setCraving (SessionId s) craving = post ("craving/" <> s) ({ craving } :: CravingRequest)

-- | Set the most a meal can cost a person, or Nothing for any price.
-- | Ignored once someone has started swiping.
setCeiling :: SessionId -> Maybe Int -> Aff (Either ApiError Vibe)
setCeiling (SessionId s) ceiling = post ("ceiling/" <> s) ({ ceiling } :: CeilingRequest)

-- | Places matching what the user typed, e.g. a neighbourhood or address
-- | Change the whole vibe while swiping. Everyone's next search uses it.
setWanted :: SessionId -> WantedRequest -> Aff (Either ApiError WantedResponse)
setWanted (SessionId s) = post ("wanted/" <> s)

findPlaces :: String -> Aff (Either ApiError (Array Found))
findPlaces q = get ("places?q=" <> encodeQuery q)

-- | Join the session, keeping the given id if this browser was in it before
joinSession :: SessionId -> Maybe UserId -> Aff (Either ApiError UserId)
joinSession (SessionId s) returning =
  get ("addtosession/" <> s <> foldMap (\(UserId u) -> "?user=" <> u) returning)

-- | Record whether the user liked the restaurant. Says which restaurants the
-- | user has matched on so far, and what others in the session have liked
-- | that this user hasn't decided on yet.
decide :: UserId -> RestaurantId -> Boolean -> Aff (Either ApiError DecisionResponse)
decide user restaurant liked = post "decision" ({ user, restaurant, liked } :: DecisionRequest)

-- | Take back this user's decision on a restaurant
undo :: UserId -> RestaurantId -> Aff (Either ApiError UndoResponse)
undo user restaurant = post "undo" ({ user, restaurant } :: UndoRequest)

-- | Restaurants for the user's session. The session searches from the first
-- | location anyone in it sent, so everyone gets the same restaurants. A user
-- | without a location sends none and gets the session's.
-- | With `widenFrom`, the session searches further first, doubling the radius
-- | in metres the person was shown.
getRestaurants
  :: UserId
  -> Maybe Loc
  -> Maybe Number
  -> Aff (Either ApiError RestaurantsResponse)
getRestaurants user loc widenFrom = post "restaurants" ({ user, loc, widenFrom, more: false } :: RestaurantsRequest)

-- | More restaurants at the same radius, carrying on from the user's last
-- | search and leaving out what they were shown. None once the vibe or the
-- | radius has changed since.
moreRestaurants :: UserId -> Maybe Loc -> Aff (Either ApiError RestaurantsResponse)
moreRestaurants user loc = post "restaurants" ({ user, loc, widenFrom: Nothing, more: true } :: RestaurantsRequest)

-- | Tell the server about an error the app showed. Whatever happens to the
-- | report is ignored: failing to report must never show or cause an error.
-- | The same report twice in a row is only sent once.
reportError :: Report -> Aff Unit
reportError r = liftEffect $ sendReport $ JSON.writeJSON
  ( { kind: "shown", message: take 500 r.message, screen: r.screen, request: r.request, status: r.status, commit } :: ClientErrorRequest
  )
