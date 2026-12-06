-- | The JSON the API reads and writes. Handlers use these types, and the
-- | contract tests encode and decode the same ones, so no shape is written
-- | out twice.
module Wire (
    -- * Requests
    RestaurantsRequest (..),
    VibeRequest (..),
    CravingRequest (..),
    CeilingRequest (..),
    WantedRequest (..),
    PlaceRequest (..),
    PresenceRequest (..),
    DecisionRequest (..),
    UndoRequest (..),
    ClientError (..),
    ReportKind (..),

    -- * Responses
    RestaurantsResponse (..),
    DecisionResponse (..),
    UndoResponse (..),
    PresenceResponse (..),
    Lobby (..),
    WantedResponse (..),
    ErrorResponse (..),
) where

import Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), object, withObject, withText, (.!=), (.:), (.:?), (.=))
import Data.Text (Text)
import GHC.Generics (Generic)
import Presence (Person)
import Restaurant (Loc, Restaurant, RestaurantId)
import User qualified as U
import Vibe (Ceiling, Chip, Place, Revision, allChips, ceilings, chipId)

-- | POST /api/restaurants
data RestaurantsRequest = RestaurantsRequest
    { searcher :: !U.UserId
    , loc :: !(Maybe Loc)
    -- ^ Nothing when the browser couldn't find the person; the session's is used
    , widenFrom :: !(Maybe Double)
    -- ^ Set by "search further": the radius the person was shown, to double
    , more :: !Bool
    -- ^ More at the same radius, carrying on from this person's last search
    }
    deriving stock (Eq, Generic, Show)

instance FromJSON RestaurantsRequest where
    parseJSON = withObject "RestaurantsRequest" $ \o ->
        RestaurantsRequest <$> o .: "user" <*> o .:? "loc" <*> o .:? "widenFrom" <*> o .:? "more" .!= False

-- | POST /api/vibe/:session, chip ids
newtype VibeRequest = VibeRequest [Text]
    deriving stock (Eq, Show)

instance FromJSON VibeRequest where
    parseJSON = withObject "VibeRequest" $ \o -> VibeRequest <$> o .: "chips"

-- | POST /api/craving/:session: what the group is in the mood for, "" to clear it
newtype CravingRequest = CravingRequest Text
    deriving stock (Eq, Show)

instance FromJSON CravingRequest where
    parseJSON = withObject "CravingRequest" $ \o -> CravingRequest <$> o .: "craving"

-- | POST /api/ceiling/:session: dollars a person, or null for any price
newtype CeilingRequest = CeilingRequest (Maybe Int)
    deriving stock (Eq, Show)

instance FromJSON CeilingRequest where
    parseJSON = withObject "CeilingRequest" $ \o -> CeilingRequest <$> o .:? "ceiling"

{- | POST /api/wanted/:session: the whole vibe at once, while swiping.
The craving is as typed; empty means none.
-}
data WantedRequest = WantedRequest [Text] Text (Maybe Int)
    deriving stock (Eq, Show)

instance FromJSON WantedRequest where
    parseJSON = withObject "WantedRequest" $ \o ->
        WantedRequest <$> o .: "chips" <*> o .: "craving" <*> o .:? "ceiling"

-- | POST /api/place/:session: where they're eating, or null for their own locations
newtype PlaceRequest = PlaceRequest (Maybe Place)
    deriving stock (Eq, Show)

instance FromJSON PlaceRequest where
    parseJSON = withObject "PlaceRequest" $ \o -> PlaceRequest <$> o .:? "place"

-- | POST /api/presence
newtype PresenceRequest = PresenceRequest U.UserId
    deriving stock (Eq, Show)

instance FromJSON PresenceRequest where
    parseJSON = withObject "PresenceRequest" $ \o -> PresenceRequest <$> o .: "user"

-- | POST /api/decision
data DecisionRequest = DecisionRequest
    { user :: !U.UserId
    , restaurant :: !RestaurantId
    , liked :: !Bool
    }
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionRequest

-- | POST /api/undo: take back this user's decision on a restaurant
data UndoRequest = UndoRequest U.UserId RestaurantId
    deriving stock (Eq, Show)

instance FromJSON UndoRequest where
    parseJSON = withObject "UndoRequest" $ \o -> UndoRequest <$> o .: "user" <*> o .: "restaurant"

-- | What kind of error a report is about
data ReportKind
    = -- | One the app displayed
      Shown
    | -- | A JavaScript error or unhandled rejection
      Uncaught
    deriving stock (Eq, Show)

instance FromJSON ReportKind where
    parseJSON = withText "ReportKind" $ \case
        "shown" -> pure Shown
        "uncaught" -> pure Uncaught
        _ -> fail "kind should be shown or uncaught"

{- | POST /api/client-error: what the app showed or caught. Only the message
is required. Fields are as sent; the handler limits their length. There's
no user: ids are credentials and don't belong in a log.
-}
data ClientError = ClientError
    { ceKind :: ReportKind
    -- ^ Shown when not given
    , ceMessage :: Text
    , ceScreen :: Maybe Text
    , ceRequest :: Maybe Text
    -- ^ The route that failed, with ids left out
    , ceStatus :: Maybe Int
    , ceCommit :: Maybe Text
    -- ^ The frontend's build
    }
    deriving stock (Eq, Show)

instance FromJSON ClientError where
    parseJSON = withObject "ClientError" $ \o ->
        ClientError
            <$> o .:? "kind" .!= Shown
            <*> o .: "message"
            <*> o .:? "screen"
            <*> o .:? "request"
            <*> o .:? "status"
            <*> o .:? "commit"

-- | POST /api/restaurants
data RestaurantsResponse = RestaurantsResponse
    { rrRestaurants :: [Restaurant]
    , rrOthersLiked :: [RestaurantId]
    , rrVibe :: [Chip]
    , rrCraving :: Maybe Text
    , rrCeiling :: Maybe Ceiling
    , rrRadius :: Double
    , rrMaxRadius :: Double
    , rrRev :: Revision
    -- ^ How many times the vibe has changed while swiping, as of this search
    , rrMore :: Bool
    -- ^ Whether asking for more would find more at this radius
    }

instance ToJSON RestaurantsResponse where
    toJSON r =
        object
            [ "restaurants" .= rrRestaurants r
            , "othersLiked" .= rrOthersLiked r
            , "vibe" .= rrVibe r
            , "craving" .= rrCraving r
            , "ceiling" .= rrCeiling r
            , "radius" .= rrRadius r
            , "maxRadius" .= rrMaxRadius r
            , "rev" .= rrRev r
            , "more" .= rrMore r
            ]

{- | POST /api/decision: the user's matches, what others liked that they
haven't decided on, and everyone in the session, so progress shows on each
swipe rather than at the next heartbeat
-}
data DecisionResponse = DecisionResponse
    { drMatches :: [RestaurantId]
    , drOthersLiked :: [RestaurantId]
    , drPeople :: [Person]
    }

instance ToJSON DecisionResponse where
    toJSON r = object ["matches" .= drMatches r, "othersLiked" .= drOthersLiked r, "people" .= drPeople r]

{- | POST /api/undo: whether the decision was taken back (not when it's part
of a match), and the session as a decision leaves it
-}
data UndoResponse = UndoResponse Bool DecisionResponse

instance ToJSON UndoResponse where
    toJSON (UndoResponse undone r) =
        object ["undone" .= undone, "matches" .= drMatches r, "othersLiked" .= drOthersLiked r, "people" .= drPeople r]

-- | POST /api/presence: everyone in the session, and the user's matches
data PresenceResponse = PresenceResponse
    { prPeople :: [Person]
    , prMatches :: [RestaurantId]
    , prNext :: Int
    -- ^ Seconds until the next heartbeat
    , prVibeRev :: Revision
    -- ^ How many times the vibe has changed while swiping; a newer one means search again
    , prVibeChangesLeft :: Int
    -- ^ How many more times the session can change the vibe this hour
    }

instance ToJSON PresenceResponse where
    toJSON r = object ["people" .= prPeople r, "matches" .= prMatches r, "next" .= prNext r, "vibeRev" .= prVibeRev r, "vibeChangesLeft" .= prVibeChangesLeft r]

{- | GET and POST /api/vibe/:session and POST /api/place/:session: the
lobby's shared choices, and whether someone has started swiping and
locked them
-}
data Lobby = Lobby
    { lobbyChips :: [Chip]
    , lobbyLocked :: Bool
    , lobbyPlace :: Maybe Place
    , lobbyCraving :: Maybe Text
    , lobbyCeiling :: Maybe Ceiling
    }

instance ToJSON Lobby where
    toJSON l =
        object
            [ "chips" .= map chipId (lobbyChips l)
            , -- Every chip, so the frontend shows what the backend knows
              "choices" .= allChips
            , "locked" .= lobbyLocked l
            , "place" .= lobbyPlace l
            , "craving" .= lobbyCraving l
            , "ceiling" .= lobbyCeiling l
            , -- What the lobby offers, so the frontend shows what the backend allows
              "ceilings" .= ceilings
            ]

-- | Any error, with a message the frontend can show
newtype ErrorResponse = ErrorResponse Text

instance ToJSON ErrorResponse where
    toJSON (ErrorResponse msg) = object ["error" .= msg]

-- | POST /api/wanted/:session: the vibe as changed, and its new revision
data WantedResponse = WantedResponse
    { wrVibe :: [Chip]
    , wrCraving :: Maybe Text
    , wrCeiling :: Maybe Ceiling
    , wrRev :: Revision
    }

instance ToJSON WantedResponse where
    toJSON w = object ["vibe" .= wrVibe w, "craving" .= wrCraving w, "ceiling" .= wrCeiling w, "rev" .= wrRev w]
