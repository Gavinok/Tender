-- | Restaurants, models and messages the tests build on, and `step`
module Test.Fixtures
  ( restaurant
  , bare
  , swiper
  , here
  , lobbyAt
  , patio
  , veggie
  , blankPicker
  , kelowna
  , kelownaPlace
  , me
  , friend
  , decided
  , likedWithMatches
  , withPeople
  , withMatches
  , nope
  , yes
  , matchedOn
  , step
  ) where

import Prelude

import Data.Array (length)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Tender.App (update)
import Tender.Message (Message(..))
import Tender.Model (Lobby, Model, Picker, Swipe, Swiper, newSwiper)
import Tender.Types (Found, Person, Place, Restaurant, RestaurantId(..), SessionId(..), UserId(..))
import Tender.Types (Status(..)) as Status
import Tender.Vibe (Chip)

restaurant :: String -> Restaurant
restaurant id =
  { source: "google"
  , id: RestaurantId id
  , name: id
  , url: Just "https://maps.google.com/?cid=1"
  , price: Nothing
  , rating: Just 4.0
  , category: Nothing
  , moreCategories: []
  , address: Nothing
  , openNow: Nothing
  , opening: Nothing
  , hours: []
  , distance: Nothing
  , photos:
      [ { name: Just ("places/" <> id <> "/photos/p1"), url: Nothing, author: Just { name: "Sam", uri: Just "https://maps.google.com/contrib/1" } }
      , { name: Just ("places/" <> id <> "/photos/p2"), url: Nothing, author: Just { name: "Kai", uri: Nothing } }
      ]
  , summary: Just { text: "Bright noodle spot known for its broth.", disclosure: Just "Summarized with Gemini" }
  , reviews:
      [ { author: { name: "Kai", uri: Just "https://maps.google.com/contrib/2" }, rating: Just 5.0, text: "Rich broth, fast service.", when: Just "a month ago" }
      , { author: { name: "Rae", uri: Nothing }, rating: Nothing, text: "Cash only.", when: Nothing }
      ]
  , confirmed: [ "patio" ]
  }

-- | A place with nothing but a name, as Google sometimes returns
bare :: String -> Restaurant
bare id = (restaurant id) { url = Nothing, rating = Nothing, photos = [], summary = Nothing, reviews = [], confirmed = [] }

swiper :: Swiper
swiper = (newSwiper (SessionId "s") (UserId "u") (Just here)) { radius = 5000.0, maxRadius = 50000.0 }

here :: { latitude :: Number, longitude :: Number }
here = { latitude: 1.0, longitude: 2.0 }

lobbyAt :: Lobby
lobbyAt = { session: SessionId "s", link: "http://example.com/s", copied: false, vibe: { chips: [], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] }, picker: Nothing, bigQR: false, placeChanged: false, vibeOpen: false, draft: "" }

patio :: Chip
patio = { id: "patio", label: "☀️ Patio" }

veggie :: Chip
veggie = { id: "veggie", label: "🥦 Veggie" }

blankPicker :: Picker
blankPicker = { query: "", results: Nothing, searching: false, problem: Nothing }

kelowna :: Found
kelowna = { name: "Kelowna", address: "Kelowna, BC, Canada", latitude: 49.88, longitude: -119.49 }

kelownaPlace :: Place
kelownaPlace = { name: "Kelowna", latitude: 49.88, longitude: -119.49 }

-- | The user and a friend who has finished
me :: Person
me = { you: true, status: Status.Swiping, swiped: 3, left: Just 12 }

friend :: Person
friend = { you: false, status: Status.Done, swiped: 20, left: Just 0 }

-- | A decision saved, with what others liked and no matches
decided :: String -> Boolean -> Array String -> Message
decided id liked others = Decided { id: RestaurantId id, liked } { matches: [], othersLiked: map RestaurantId others, people: [] }

-- | A like saved, with the session's matches this person is part of
likedWithMatches :: String -> Array String -> Message
likedWithMatches id matches = Decided { id: RestaurantId id, liked: true } { matches: map RestaurantId matches, othersLiked: [], people: [] }

withPeople :: Array Person -> Message -> Message
withPeople people = case _ of
  Decided d answer -> Decided d answer { people = people }
  other -> other

withMatches :: Array String -> Message -> Message
withMatches ids = case _ of
  Decided d answer -> Decided d answer { matches = map RestaurantId ids }
  m -> m

-- | Swipes as the history keeps them
nope :: String -> Swipe
nope id = { restaurant: restaurant id, liked: false, matched: false }

yes :: String -> Swipe
yes id = { restaurant: restaurant id, liked: true, matched: false }

matchedOn :: String -> Swipe
matchedOn id = { restaurant: restaurant id, liked: true, matched: true }

-- | The model after a message, and how many requests it started
step :: Model -> Message -> Tuple Model Int
step model msg = case update model msg of
  Tuple m effects -> Tuple m (length effects)
