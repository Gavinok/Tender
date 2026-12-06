-- | The JSON contract with the backend, both ways. Mirrors
-- | backend/test/Contract.hs.
-- |
-- | Responses: the backend's tests pin each endpoint's JSON in
-- | backend/.golden/<name>/golden, encoded from the types its handlers send;
-- | here they're decoded as the types the API calls read.
-- |
-- | Requests: each body is pinned in frontend/.golden/<name>/golden, encoded
-- | as the types the API calls send, and the backend's tests decode them with
-- | its own decoders. A missing golden is written; a changed one fails and
-- | leaves `actual` beside it. If a change is meant, delete the golden and
-- | run the tests again.
module Test.Contract (spec) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array (take)
import Data.Either (Either, either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (Foreign)
import Tender.Api (ClientErrorRequest, CeilingRequest, DecisionRequest, DecisionResponse, ErrorResponse, PlaceRequest, PresenceRequest, PresenceResponse, RestaurantsRequest, RestaurantsResponse, UndoRequest, UndoResponse, VibeRequest, WantedRequest, WantedResponse)
import Tender.Types (Found, RestaurantId(..), Revision(..), SessionId, UserId(..))
import Tender.Types (Status(..)) as Status
import Tender.Vibe (Vibe)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.JSON as JSON

spec :: Spec Unit
spec = describe "contract with the backend" do
  describe "responses the backend sends" do
    decodes "ids-response" \(ids :: Array Foreign) -> case ids of
      [ s, u ] -> do
        _ :: SessionId <- orThrow (JSON.read s)
        _ :: UserId <- orThrow (JSON.read u)
        pure unit
      _ -> fail "expected a session id and a user id"
    decodes "restaurants-response" \(r :: RestaurantsResponse) -> do
      map _.id r.restaurants `shouldEqual` [ RestaurantId "ChIJ1", RestaurantId "osm:node/1" ]
      map _.price r.restaurants `shouldEqual` [ Just "$20–30", Nothing ]
      r.rev `shouldEqual` Revision 2
      r.more `shouldEqual` true
    decodes "decision-response" \(r :: DecisionResponse) -> do
      r.matches `shouldEqual` [ RestaurantId "ChIJ1" ]
      map _.status r.people `shouldEqual` [ Status.Swiping, Status.Done, Status.Away ]
    decodes "undo-response" \(rs :: Array UndoResponse) -> do
      map _.undone rs `shouldEqual` [ true, false ]
      map _.matches rs `shouldEqual` [ [], [ RestaurantId "ChIJ1" ] ]
    -- The backend samples every status, so a new one fails to decode here
    decodes "presence-response" \(r :: PresenceResponse) -> do
      map _.status r.people `shouldEqual` [ Status.Swiping, Status.Done, Status.Away ]
      r.next `shouldEqual` 10
      r.vibeRev `shouldEqual` Revision 2
      r.vibeChangesLeft `shouldEqual` 1
    decodes "lobby-response" \(lobbies :: Array Vibe) -> do
      map (map _.name <<< _.place) lobbies `shouldEqual` [ Nothing, Just "Fernwood" ]
      -- The chips come from the backend, labels and all
      map (map _.id <<< take 2 <<< _.choices) lobbies `shouldEqual` [ [ "patio", "date-night" ], [ "patio", "date-night" ] ]
      map (map _.label <<< take 1 <<< _.choices) lobbies `shouldEqual` [ [ "☀️ Patio" ], [ "☀️ Patio" ] ]
      -- The price ceiling, and the amounts on offer
      map _.ceiling lobbies `shouldEqual` [ Nothing, Just 30 ]
      map _.ceilings lobbies `shouldEqual` [ [ 10, 20, 30, 40, 60 ], [ 10, 20, 30, 40, 60 ] ]
    decodes "places-response" \(found :: Array Found) ->
      map _.address found `shouldEqual` [ "Fernwood, Victoria, BC, Canada" ]
    decodes "wanted-response" \(w :: WantedResponse) -> do
      map _.id w.vibe `shouldEqual` [ "patio" ]
      [ w.craving, show <$> w.ceiling ] `shouldEqual` [ Just "ramen", Just "30" ]
      w.rev `shouldEqual` Revision 2
    decodes "error-response" \(e :: ErrorResponse) ->
      e.error `shouldEqual` "Unknown user"

  describe "requests the frontend sends" do
    pins "restaurants-request" ({ user: someone, loc: Just { latitude: 48.43, longitude: -123.35 }, widenFrom: Just 5000.0, more: false } :: RestaurantsRequest)
    pins "restaurants-request-without-location" ({ user: someone, loc: Nothing, widenFrom: Nothing, more: false } :: RestaurantsRequest)
    pins "restaurants-request-for-more" ({ user: someone, loc: Just { latitude: 48.43, longitude: -123.35 }, widenFrom: Nothing, more: true } :: RestaurantsRequest)
    pins "decision-request" ({ user: someone, restaurant: RestaurantId "ChIJ1", liked: true } :: DecisionRequest)
    pins "undo-request" ({ user: someone, restaurant: RestaurantId "ChIJ1" } :: UndoRequest)
    pins "presence-request" ({ user: someone } :: PresenceRequest)
    pins "vibe-request" ({ chips: [ "patio", "veggie" ] } :: VibeRequest)
    pins "place-request" ({ place: Just { name: "Fernwood", latitude: 48.43, longitude: -123.34 } } :: PlaceRequest)
    pins "ceiling-request" ({ ceiling: Just 30 } :: CeilingRequest)
    pins "ceiling-request-any" ({ ceiling: Nothing } :: CeilingRequest)
    pins "place-request-clear" ({ place: Nothing } :: PlaceRequest)
    pins "wanted-request" ({ chips: [ "patio" ], craving: "ramen", ceiling: Just 30 } :: WantedRequest)
    pins "client-error-request" ({ kind: "shown", message: "Unknown user", screen: "swiping", request: Just "/api/decision", status: Just 404, commit: "abc1234" } :: ClientErrorRequest)
    pins "client-error-request-without-request" ({ kind: "shown", message: "Couldn't search again", screen: "lobby", request: Nothing, status: Nothing, commit: "dev" } :: ClientErrorRequest)
    pins "wanted-request-any" ({ chips: [], craving: "", ceiling: Nothing } :: WantedRequest)
  where
  someone = UserId "00000000-0000-0000-0000-000000000000"

-- | A response the backend pinned, read as the API calls read it
decodes :: ∀ a. ReadForeign a => String -> (a -> Aff Unit) -> Spec Unit
decodes name check = it name do
  text <- liftEffect (readBackendGolden name)
  orThrow (JSON.readJSON text) >>= check

-- | A request body, encoded as the API calls encode it, pinned for the backend
pins :: ∀ a. WriteForeign a => String -> a -> Spec Unit
pins name body = it name do
  let actual = JSON.writePrettyJSON 4 body
  expected <- liftEffect (pinGolden Nothing Just name actual)
  for_ expected (actual `shouldEqual` _)

orThrow :: ∀ e a. Show e => Either e a -> Aff a
orThrow = either (throwError <<< error <<< show) pure

foreign import readBackendGolden :: String -> Effect String

-- | Nothing when the golden matches or was just written; the golden when it differs
foreign import pinGolden :: ∀ r. r -> (String -> r) -> String -> String -> Effect r
