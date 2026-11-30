module Test.Main (main) where

import Prelude

import Data.Array (length)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..), fst, snd)
import Effect.Class (liftEffect)
import Flame.Renderer.String (render)
import Effect (Effect)
import Tender.App (locationText, update)
import Tender.Message (Message(..))
import Tender.Model (Lobby, Model(..), Picker, Screen(..), Sheet(..), Swipe, Swiper, newSwiper)
import Tender.Browser (LocationProblem(..), sessionFromPath)
import Tender.Types (Found, Person, Place, Restaurant, RestaurantId(..), SessionId(..), UserId(..))
import Tender.Types (Status(..)) as Status
import Tender.View (view)
import Tender.Vibe (Chip)
import Test.Contract as Contract
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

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

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  Contract.spec

  describe "update" do
    it "fetches the restaurants once started" do
      step (InLobby lobbyAt) (Started (SessionId "s") (UserId "u") (Right here))
        `shouldEqual` Tuple (Active swiper { radius = 0.0, maxRadius = 0.0 } Fetching) 2

    it "shows the first restaurant and keeps the rest" do
      step (Active swiper Fetching) (Loaded { restaurants: [ restaurant "a", restaurant "b" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0 })
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) 0

    it "starts with what others already liked" do
      step (Active swiper Fetching) (Loaded { restaurants: [ restaurant "a", restaurant "b", restaurant "c" ], othersLiked: [ RestaurantId "c" ], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0 })
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "a", restaurant "b" ], othersLiked = [ RestaurantId "c" ] } (Swiping (restaurant "c"))) 0

    it "says there are none when the search finds nothing" do
      step (Active swiper Fetching) (Loaded { restaurants: [], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0 }) `shouldEqual` Tuple (Active swiper NoneLeft) 0

    it "moves to the next restaurant without asking the server" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) 0

    it "moves restaurants others just liked to the front" do
      step (Active swiper { upcoming = [ restaurant "b", restaurant "c", restaurant "d" ] } (Swiping (restaurant "a"))) (decided "a" false [ "d" ])
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "b", restaurant "c" ], othersLiked = [ RestaurantId "d" ], history = [ nope "a" ] } (Swiping (restaurant "d"))) 0

    it "ignores a late decision for a restaurant already passed" do
      step (Active swiper { upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) 0

    it "records a match" do
      step (Active swiper (Swiping (restaurant "a"))) (likedWithMatches "a" [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ matchedOn "a" ] } (Matched (restaurant "a"))) 1

    it "only toasts a match after the first, so swiping isn't interrupted" do
      step (Active swiper { upcoming = [ restaurant "b" ], matches = [ restaurant "z" ], liked = [ restaurant "z" ] } (Swiping (restaurant "a"))) (likedWithMatches "a" [ "a", "z" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a", restaurant "z" ], matches = [ restaurant "a", restaurant "z" ], toast = Just { match: restaurant "a", leaving: false }, history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) 2

    it "keeps swiping when a swipe can't be sent, and sends it again later" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (NotSent { id: RestaurantId "a", liked: true })
        `shouldEqual` Tuple (Active swiper { upcoming = [], liked = [ restaurant "a" ], unsent = [ { id: RestaurantId "a", liked: true } ], history = [ yes "a" ] } (Swiping (restaurant "b"))) 1

    it "remembers a like that isn't a match yet" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (likedWithMatches "a" [])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], history = [ yes "a" ] } (Swiping (restaurant "b"))) 0

    it "celebrates a match someone else completed after this person liked it" do
      step (Active swiper { liked = [ restaurant "a" ] } (Swiping (restaurant "b"))) (decided "b" false [] # withMatches [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ nope "b" ] } (Matched (restaurant "a"))) 1

    it "doesn't celebrate a match twice" do
      step (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "b" false [] # withMatches [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ nope "b" ] } (Swiping (restaurant "c"))) 0

    it "sends a like while swiping" do
      step (Active swiper (Swiping (restaurant "a"))) Like
        `shouldEqual` Tuple (Active swiper { waiting = true } (Swiping (restaurant "a"))) 1

    it "sends a dislike while swiping" do
      step (Active swiper (Swiping (restaurant "a"))) Dislike
        `shouldEqual` Tuple (Active swiper { waiting = true } (Swiping (restaurant "a"))) 1

    it "likes with the right arrow key" do
      step (Active swiper (Swiping (restaurant "a"))) (KeyPressed "ArrowRight")
        `shouldEqual` Tuple (Active swiper { waiting = true } (Swiping (restaurant "a"))) 1

    it "closes the open dialog with Escape, the celebration before the matches" do
      fst (step (Active swiper { upcoming = [ restaurant "b" ] } (Matched (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper { upcoming = [] } (Swiping (restaurant "b"))
      fst (step (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))
      fst (step (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))
      fst (step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))

    it "opens the lobby's big QR code, and closes it, then the place lookup, with Escape" do
      step (InLobby lobbyAt) ToggleQR `shouldEqual` Tuple (InLobby lobbyAt { bigQR = true }) 0
      fst (step (InLobby lobbyAt { picker = Just blankPicker, bigQR = true }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt { picker = Just blankPicker }
      fst (step (InLobby lobbyAt { picker = Just blankPicker }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt

    it "opens and closes the session sheet" do
      step (Active swiper (Swiping (restaurant "a"))) ToggleSession
        `shouldEqual` Tuple (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) 0
      step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) ToggleSession
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) 0

    it "doesn't swipe with the arrow keys from behind a sheet" do
      step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) (KeyPressed "ArrowRight")
        `shouldEqual` Tuple (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) 0
      step (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) (KeyPressed "ArrowLeft")
        `shouldEqual` Tuple (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) 0

    it "shows the invite link was copied from the session sheet" do
      step (Active swiper (Swiping (restaurant "a"))) LinkCopied
        `shouldEqual` Tuple (Active swiper { copied = true } (Swiping (restaurant "a"))) 1

    it "stops showing the location warning once dismissed" do
      step (Active swiper { loc = Nothing } (Swiping (restaurant "a"))) DismissWarning
        `shouldEqual` Tuple (Active swiper { loc = Nothing, warningDismissed = true } (Swiping (restaurant "a"))) 0

    it "ignores other keys" do
      step (Active swiper (Swiping (restaurant "a"))) (KeyPressed "x")
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) 0

    it "ignores a like when not looking at a restaurant" do
      step (Active swiper Fetching) Like `shouldEqual` Tuple (Active swiper Fetching) 0

    it "moves on from a match" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Matched (restaurant "a"))) Continue
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) 0

    it "searches from the session's location when the user's couldn't be found" do
      step Loading (Started (SessionId "s") (UserId "u") (Left NotAllowed))
        `shouldEqual` Tuple (Active swiper { loc = Nothing, radius = 0.0, maxRadius = 0.0 } Fetching) 2

    it "asks for the location again, as the same user, when there's none to search from" do
      step (Active swiper Fetching) (LocationFailed (SessionId "s") (UserId "u") Blocked "Nobody else has one.")
        `shouldEqual` Tuple (NeedLocation { session: SessionId "s", user: UserId "u", message: locationText Blocked <> " Nobody else has one.", picker: Nothing }) 0
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) RetryLocation `shouldEqual` Tuple Loading 1
      step (InLobby lobbyAt) RetryLocation `shouldEqual` Tuple (InLobby lobbyAt) 0

    it "says what to do for each way finding the location can fail" do
      locationText Blocked `shouldSatisfy` contains (Pattern "address bar")
      locationText DeviceOff `shouldSatisfy` contains (Pattern "device's settings")
      locationText NotAllowed `shouldSatisfy` contains (Pattern "allow it when your browser asks")
      locationText TimedOut `shouldSatisfy` contains (Pattern "too long")

    it "opens the picker in the lobby until it's locked" do
      step (InLobby lobbyAt) OpenPicker `shouldEqual` Tuple (InLobby lobbyAt { picker = Just blankPicker }) 0
      step (InLobby lobbyAt { vibe { locked = true } }) OpenPicker `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) 0
      step (InLobby lobbyAt { picker = Just blankPicker }) ClosePicker `shouldEqual` Tuple (InLobby lobbyAt) 0

    it "looks up what was typed once it's long enough" do
      step (InLobby lobbyAt { picker = Just blankPicker }) (PlaceQuery "K")
        `shouldEqual` Tuple (InLobby lobbyAt { picker = Just blankPicker { query = "K" } }) 0
      -- The backend says if it's too short, so even one letter is sent
      step (InLobby lobbyAt { picker = Just blankPicker { query = "K" } }) FindPlaces
        `shouldEqual` Tuple (InLobby lobbyAt { picker = Just blankPicker { query = "K", searching = true } }) 1
      step (InLobby lobbyAt { picker = Just blankPicker { query = "Kelowna" } }) FindPlaces
        `shouldEqual` Tuple (InLobby lobbyAt { picker = Just blankPicker { query = "Kelowna", searching = true } }) 1
      step (InLobby lobbyAt { picker = Just blankPicker { searching = true } }) (PlacesFound (Right [ kelowna ]))
        `shouldEqual` Tuple (InLobby lobbyAt { picker = Just blankPicker { results = Just [ kelowna ] } }) 0

    it "shares the chosen place with the session, and can go back to locations" do
      step (InLobby lobbyAt { picker = Just blankPicker }) (ChoosePlace kelowna)
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) 1
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) ClearPlace `shouldEqual` Tuple (InLobby lobbyAt) 1
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace }, picker = Just blankPicker }) ClearPlace `shouldEqual` Tuple (InLobby lobbyAt) 1

    it "points out a place someone else changed, then stops" do
      step (InLobby lobbyAt) (VibePolled lobbyAt.vibe { place = Just kelownaPlace })
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace }, placeChanged = true }) 2
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) (VibePolled lobbyAt.vibe { place = Just kelownaPlace })
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) 1
      step (InLobby lobbyAt { placeChanged = true }) PlaceSeen `shouldEqual` Tuple (InLobby lobbyAt) 0

    it "doesn't point out the place the lobby's first check brings" do
      let joining = lobbyAt { vibe { choices = [] } }
      step (InLobby joining) (VibePolled lobbyAt.vibe { place = Just kelownaPlace })
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) 1

    it "starts from a chosen place when there's no location" do
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) OpenPicker
        `shouldEqual` Tuple (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Just blankPicker }) 0
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Just blankPicker }) (ChoosePlace kelowna)
        `shouldEqual` Tuple Loading 1

    it "leaves for a new session from any screen" do
      step (Active swiper (Swiping (restaurant "a"))) NewSession `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) 1
      step (InLobby lobbyAt) NewSession `shouldEqual` Tuple (InLobby lobbyAt) 1
      step (ServerError "x") NewSession `shouldEqual` Tuple (ServerError "x") 1

    it "shows the link was copied, then hides it again" do
      step (InLobby lobbyAt) LinkCopied `shouldEqual` Tuple (InLobby lobbyAt { copied = true }) 1
      step (InLobby lobbyAt { copied = true }) HideCopied `shouldEqual` Tuple (InLobby lobbyAt) 0

    it "flips through a card's photos without going past either end" do
      step (Active swiper (Swiping (restaurant "a"))) NextPhoto `shouldEqual` Tuple (Active swiper { photo = 1 } (Swiping (restaurant "a"))) 0
      step (Active swiper { photo = 1 } (Swiping (restaurant "a"))) NextPhoto `shouldEqual` Tuple (Active swiper { photo = 1 } (Swiping (restaurant "a"))) 0
      step (Active swiper (Swiping (restaurant "a"))) PreviousPhoto `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) 0

    it "opens and closes the details, closed again on the next card" do
      step (Active swiper (Swiping (restaurant "a"))) ToggleDetails `shouldEqual` Tuple (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) 0
      step (Active swiper { sheet = Just DetailsSheet, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) 0

    it "shows everyone's progress as each swipe is saved, not at the next heartbeat" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (withPeople [ me, friend ] (decided "a" false []))
        `shouldEqual` Tuple (Active swiper { people = [ me, friend ], history = [ nope "a" ] } (Swiping (restaurant "b"))) 0
      step (Active swiper (Swiping (restaurant "b"))) (withPeople [ me, friend ] (decided "a" false []))
        `shouldEqual` Tuple (Active swiper { people = [ me, friend ] } (Swiping (restaurant "b"))) 0

    it "keeps the last five swipes to take back" do
      let
        swiped = Active swiper { history = map nope [ "e", "d", "c", "b", "a" ], upcoming = [ restaurant "g" ] } (Swiping (restaurant "f"))
      step swiped (decided "f" false [])
        `shouldEqual` Tuple (Active swiper { history = map nope [ "f", "e", "d", "c", "b" ] } (Swiping (restaurant "g"))) 0

    it "takes back the last swipe once nothing else is on its way" do
      step (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) Undo
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], waiting = true } (Swiping (restaurant "b"))) 1
      step (Active swiper { history = [ nope "a" ], waiting = true } (Swiping (restaurant "b"))) Undo
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], waiting = true } (Swiping (restaurant "b"))) 0
      step (Active swiper { history = [ nope "a" ], unsent = [ { id: RestaurantId "a", liked: false } ] } (Swiping (restaurant "b"))) Undo
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], unsent = [ { id: RestaurantId "a", liked: false } ] } (Swiping (restaurant "b"))) 0
      step (Active swiper (Swiping (restaurant "b"))) Undo `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) 0

    it "doesn't take back a like that made a match" do
      step (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) Undo
        `shouldEqual` Tuple (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) 0

    it "brings the card back, putting the one in front back on the pile" do
      step (Active swiper { history = [ yes "a", nope "z" ], liked = [ restaurant "a" ], upcoming = [ restaurant "c" ], waiting = true } (Swiping (restaurant "b"))) (Undid (yes "a") (Just { undone: true, matches: [], othersLiked: [], people: [ me ] }))
        `shouldEqual` Tuple (Active swiper { history = [ nope "z" ], upcoming = [ restaurant "b", restaurant "c" ], people = [ me ], returned = Just (yes "a") } (Swiping (restaurant "a"))) 0

    it "brings the last card back from the out-of-restaurants screen" do
      step (Active swiper { history = [ nope "a" ], waiting = true } NoneLeft) (Undid (nope "a") (Just { undone: true, matches: [], othersLiked: [], people: [] }))
        `shouldEqual` Tuple (Active swiper { returned = Just (nope "a") } (Swiping (restaurant "a"))) 0

    it "keeps a like that turned into a match meanwhile, and says so" do
      step (Active swiper { history = [ yes "a" ], liked = [ restaurant "a" ], matches = [ restaurant "z" ], waiting = true } (Swiping (restaurant "b"))) (Undid (yes "a") (Just { undone: false, matches: [ RestaurantId "a", RestaurantId "z" ], othersLiked: [], people: [] }))
        `shouldEqual` Tuple (Active swiper { history = [ matchedOn "a" ], liked = [ restaurant "a" ], matches = [ restaurant "a", restaurant "z" ], toast = Just { match: restaurant "a", leaving: false } } (Swiping (restaurant "b"))) 2

    it "gives up quietly when the server can't be reached" do
      step (Active swiper { history = [ nope "a" ], waiting = true } (Swiping (restaurant "b"))) (Undid (nope "a") Nothing)
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) 0

    it "takes back a swipe with Backspace or Z, but not from behind a sheet" do
      snd (step (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) (KeyPressed "Backspace")) `shouldEqual` 1
      snd (step (Active swiper { history = [ nope "a" ] } NoneLeft) (KeyPressed "z")) `shouldEqual` 1
      snd (step (Active swiper { history = [ nope "a" ], sheet = Just SessionSheet } (Swiping (restaurant "b"))) (KeyPressed "z")) `shouldEqual` 0

    it "starts each new card on its first photo" do
      step (Active swiper { photo = 1, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) 0

    it "opens the vibe box with the saved craving to edit, and saves what's typed" do
      step (InLobby lobbyAt { vibe { craving = Just "ramen" } }) OpenVibe
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "ramen" }, vibeOpen = true, draft = "ramen" }) 0
      step (InLobby lobbyAt { vibeOpen = true }) (DraftCraving "tacos")
        `shouldEqual` Tuple (InLobby lobbyAt { vibeOpen = true, draft = "tacos" }) 0
      step (InLobby lobbyAt { vibeOpen = true, draft = " tacos " }) SaveCraving
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeOpen = true, draft = " tacos " }) 1
      step (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeOpen = true, draft = "tacos" }) SaveCraving
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeOpen = true, draft = "tacos" }) 0
      step (InLobby lobbyAt { vibe { locked = true } }) OpenVibe `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) 0

    it "closes the vibe box with Done or Escape, saving what's typed" do
      step (InLobby lobbyAt { vibeOpen = true, draft = "tacos" }) CloseVibe
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" }, draft = "tacos" }) 2
      fst (step (InLobby lobbyAt { vibeOpen = true }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt

    it "takes a picked suggestion in place of what was typed" do
      step (InLobby lobbyAt { vibeOpen = true, draft = "pat" }) (PickChip "patio")
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { chips = [ "patio" ] }, vibeOpen = true }) 2

    it "keeps what's being typed when the lobby checks the vibe again" do
      step (InLobby lobbyAt { vibeOpen = true, draft = "tac" }) (VibePolled lobbyAt.vibe { craving = Just "sushi" })
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "sushi" }, vibeOpen = true, draft = "tac" }) 1

    it "sets the price ceiling at once and saves it, until swiping starts" do
      step (InLobby lobbyAt) (SetCeiling (Just 30)) `shouldEqual` Tuple (InLobby lobbyAt { vibe { ceiling = Just 30 } }) 1
      step (InLobby lobbyAt { vibe { ceiling = Just 30 } }) (SetCeiling Nothing) `shouldEqual` Tuple (InLobby lobbyAt) 1
      step (InLobby lobbyAt { vibe { locked = true } }) (SetCeiling (Just 30)) `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) 0

    it "toggles a vibe chip and saves it" do
      step (InLobby lobbyAt) (ToggleChip "patio") `shouldEqual` Tuple (InLobby lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) 1
      step (InLobby lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) (ToggleChip "patio") `shouldEqual` Tuple (InLobby lobbyAt) 1

    it "doesn't change chips once swiping has started" do
      let locked = lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: true, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }
      step (InLobby locked) (ToggleChip "drinks") `shouldEqual` Tuple (InLobby locked) 0

    it "shows the vibe others picked and checks again later" do
      step (InLobby lobbyAt) (VibePolled { chips: [ "drinks" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] })
        `shouldEqual` Tuple (InLobby lobbyAt { vibe = { chips: [ "drinks" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) 1

    it "stops checking the vibe once swiping" do
      step (Active swiper Fetching) PollVibe `shouldEqual` Tuple (Active swiper Fetching) 0

    it "keeps the session's vibe for the swiping screen" do
      step (Active swiper Fetching) (Loaded { restaurants: [ restaurant "a" ], othersLiked: [], vibe: [ patio ], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0 })
        `shouldEqual` Tuple (Active swiper { vibe = [ patio ] } (Swiping (restaurant "a"))) 0

    it "searches further from the out of restaurants screen" do
      step (Active swiper NoneLeft) SearchFurther `shouldEqual` Tuple (Active swiper Fetching) 1

    it "searches further without leaving the card being swiped" do
      step (Active swiper (Swiping (restaurant "a"))) SearchFurther
        `shouldEqual` Tuple (Active swiper { widening = true } (Swiping (restaurant "a"))) 1

    it "adds the new ring after the cards still to come" do
      step (Active swiper { widening = true, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (Widened { restaurants: [ restaurant "z" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 10000.0, maxRadius: 50000.0 })
        `shouldEqual` Tuple (Active swiper { radius = 10000.0, upcoming = [ restaurant "b", restaurant "z" ] } (Swiping (restaurant "a"))) 0

    it "doesn't search further than the furthest Google goes" do
      step (Active swiper { radius = 50000.0 } NoneLeft) SearchFurther `shouldEqual` Tuple (Active swiper { radius = 50000.0 } NoneLeft) 0

    it "keeps the wider radius it was given" do
      step (Active swiper Fetching) (Loaded { restaurants: [ restaurant "z" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 10000.0, maxRadius: 50000.0 })
        `shouldEqual` Tuple (Active swiper { radius = 10000.0 } (Swiping (restaurant "z"))) 0

    it "opens and closes the list of matches" do
      step (Active swiper (Swiping (restaurant "a"))) ToggleMatches
        `shouldEqual` Tuple (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) 0

    it "sends a heartbeat from any screen, and keeps the people it hears back" do
      step (Active swiper (Swiping (restaurant "a"))) Heartbeat `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) 1
      step (Active swiper NoneLeft) Heartbeat `shouldEqual` Tuple (Active swiper NoneLeft) 1
      step (Active swiper (Swiping (restaurant "a"))) (HeardBack (Just { people: [ friend ], matches: [], next: 10 }))
        `shouldEqual` Tuple (Active swiper { people = [ friend ] } (Swiping (restaurant "a"))) 1

    it "waits as long as the backend says before the next heartbeat" do
      step (Active swiper NoneLeft) (HeardBack (Just { people: [], matches: [], next: 5 }))
        `shouldEqual` Tuple (Active swiper { heartbeatIn = 5 } NoneLeft) 1

    it "keeps the last interval when a heartbeat fails" do
      step (Active swiper { heartbeatIn = 5 } NoneLeft) (HeardBack Nothing)
        `shouldEqual` Tuple (Active swiper { heartbeatIn = 5 } NoneLeft) 1

    it "keeps going when a heartbeat fails" do
      step (Active swiper { people = [ friend ] } NoneLeft) (HeardBack Nothing)
        `shouldEqual` Tuple (Active swiper { people = [ friend ] } NoneLeft) 1

    it "celebrates a match heard about while out of cards" do
      step (Active swiper { liked = [ restaurant "a" ] } NoneLeft) (HeardBack (Just { people: [], matches: [ RestaurantId "a" ], next: 10 }))
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ] } (Matched (restaurant "a"))) 2

    it "leaves matches heard about while swiping to the next decision" do
      step (Active swiper { liked = [ restaurant "a" ] } (Swiping (restaurant "b"))) (HeardBack (Just { people: [], matches: [ RestaurantId "a" ], next: 10 }))
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ] } (Swiping (restaurant "b"))) 1

    it "shows when there are no restaurants left" do
      step (Active swiper (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } NoneLeft) 0

    it "shows errors" do
      step Loading (FailedToLoad "nope") `shouldEqual` Tuple (ServerError "nope") 0

  describe "sessionFromPath" do
    it "is empty at the root" do
      sessionFromPath "/" `shouldEqual` Nothing
    it "reads the session" do
      sessionFromPath "/abc" `shouldEqual` Just (SessionId "abc")
    it "ignores a trailing slash" do
      sessionFromPath "/abc/" `shouldEqual` Just (SessionId "abc")

  describe "view" do
    let
      renders model text = do
        html <- liftEffect $ render (view model)
        html `shouldSatisfy` contains (Pattern text)
      rendersNot model text = do
        html <- liftEffect $ render (view model)
        html `shouldSatisfy` (not <<< contains (Pattern text))
    it "shows the category and the other kinds of place on a card" do
      renders (Active swiper (Swiping (restaurant "a") { category = Just "Pub", moreCategories = [ "Bar", "Cafe" ] })) "Pub</span><span class=\"rounded-lg bg-white/20 px-3 py-1 text-sm font-bold text-white backdrop-blur\">Bar"
    it "shows the rating, distance and whether it's open on the card, and where in its details" do
      renders (Active swiper (Swiping (restaurant "a") { distance = Just 850.0, openNow = Just false })) "<span class=\"whitespace-nowrap\">850 m</span> · <span class=\"whitespace-nowrap\">Closed now</span>"
      renders (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a") { distance = Just 1440.0, openNow = Just true, address = Just "1 Main St" })) "1.4 km away · Open now · 1 Main St"

    it "says when a place closes or opens, and its week's hours in the details" do
      let withHours = (restaurant "a") { distance = Just 850.0, openNow = Just false, opening = Just "Opens 5 PM", hours = [ "Wednesday: 5 – 10 PM", "Thursday: Closed" ] }
      renders (Active swiper (Swiping withHours)) "<span class=\"whitespace-nowrap\">Opens 5 PM</span>"
      renders (Active swiper { sheet = Just DetailsSheet } (Swiping withHours)) "Wednesday: 5 – 10 PM"
      rendersNot (Active swiper (Swiping (restaurant "a") { address = Just "1 Main St" })) "1 Main St"
    it "shows two chips on the card, confirmed vibes first, and all of them in its details" do
      let card = (restaurant "a") { category = Just "Pub", moreCategories = [ "Bar", "Cafe" ], confirmed = [ "patio" ] }
      renders (Active swiper { vibe = [ patio ] } (Swiping card)) "☀️ Patio</span><span class=\"rounded-lg bg-white/20 px-3 py-1 text-sm font-bold text-white backdrop-blur\">Pub</span></div>"
      renders (Active swiper { vibe = [ patio ], sheet = Just DetailsSheet } (Swiping card)) ">Cafe<"
    it "shows the location warning with a way to dismiss it, until it's dismissed" do
      renders (Active swiper { loc = Nothing } (Swiping (restaurant "a"))) "aria-label=\"Dismiss\""
      html <- liftEffect $ render (view (Active swiper { loc = Nothing, warningDismissed = true } (Swiping (restaurant "a"))))
      html `shouldSatisfy` (not <<< contains (Pattern "get your location"))
    it "shows the rating and price of each match in the list" do
      renders (Active swiper { sheet = Just MatchesSheet, matches = [ (restaurant "a") { price = Just "$$" } ] } (Swiping (restaurant "b"))) "Rated 4.0 out of 5\">★ 4.0</span><span>$$"
    it "opens matches in a modal sheet with a close button" do
      renders (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) "role=\"dialog\" aria-modal=\"true\" aria-label=\"0 matches\""
      renders (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) "h-11 w-11 place-items-center rounded-lg text-ink/60 hover:bg-ink/5\" aria-label=\"Close\""
    it "says how far the search reached and offers to widen it in the session sheet" do
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) "Within 5 km"
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) "Search further (up to 10 km)"
      rendersNot (Active swiper (Swiping (restaurant "a"))) "Within 5 km"
    it "shows who's here in the header, even before anyone else joins" do
      renders (Active swiper (Swiping (restaurant "a"))) "aria-label=\"Session: 1 here\""
      renders (Active swiper { people = [ me, { you: false, status: Status.Swiping, swiped: 3, left: Just 12 } ] } (Swiping (restaurant "a"))) ">F1<"
    it "shows one notice at a time, unsent swipes before the location warning" do
      renders (Active swiper { loc = Nothing, unsent = [ { id: RestaurantId "a", liked: true } ] } (Swiping (restaurant "b"))) "Your swipes are saved"
      rendersNot (Active swiper { loc = Nothing, unsent = [ { id: RestaurantId "a", liked: true } ] } (Swiping (restaurant "b"))) "get your location"
    it "shows the craving with the vibe in the session sheet" do
      renders (Active swiper { sheet = Just SessionSheet, vibe = [ patio ], craving = Just "ramen" } (Swiping (restaurant "a"))) ">“ramen”<"
    it "offers the invite and a new session in the session sheet" do
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) ">Share invite<"
      renders (Active swiper { sheet = Just SessionSheet, copied = true } (Swiping (restaurant "a"))) ">Link copied!<"
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) ">Start a new session<"
    it "slides the toast away after a while or when dismissed, unless a newer one replaced it" do
      let shown id = Just { match: restaurant id, leaving: false }
      step (Active swiper { toast = shown "a" } (Swiping (restaurant "b"))) (HideToast (RestaurantId "a"))
        `shouldEqual` Tuple (Active swiper { toast = Just { match: restaurant "a", leaving: true } } (Swiping (restaurant "b"))) 1
      step (Active swiper { toast = Just { match: restaurant "a", leaving: true } } (Swiping (restaurant "b"))) (ToastGone (RestaurantId "a"))
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) 0
      step (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) (HideToast (RestaurantId "a"))
        `shouldEqual` Tuple (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) 0
      step (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) (ToastGone (RestaurantId "a"))
        `shouldEqual` Tuple (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) 0
    it "keeps the toast up through the next swipe" do
      let shown id = Just { match: restaurant id, leaving: false }
      step (Active swiper { toast = shown "z", upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "b" false [])
        `shouldEqual` Tuple (Active swiper { toast = shown "z", history = [ nope "b" ] } (Swiping (restaurant "c"))) 0
    it "offers undo beside Nope and Like, saying what it takes back" do
      renders (Active swiper (Swiping (restaurant "b"))) "disabled=\"disabled\" aria-label=\"Nothing to undo\""
      renders (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) "aria-label=\"Undo nope on a\""
      renders (Active swiper { history = [ yes "a" ] } (Swiping (restaurant "b"))) "aria-label=\"Undo like on a\""
      renders (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) "disabled=\"disabled\" aria-label=\"Can&#39;t undo a match on a\""
    it "offers undo when out of restaurants" do
      renders (Active swiper { history = [ nope "a" ] } NoneLeft) "Undo last swipe"
      rendersNot (Active swiper NoneLeft) "Undo last swipe"
    it "brings a card back from the side it left, and says so" do
      renders (Active swiper { returned = Just (nope "a") } (Swiping (restaurant "a"))) "animate-back-left"
      renders (Active swiper { returned = Just (yes "a") } (Swiping (restaurant "a"))) "animate-back-right"
      renders (Active swiper { returned = Just (nope "a") } (Swiping (restaurant "a"))) "Brought back a"
    it "shows a toast for a later match over the cards" do
      renders (Active swiper { toast = Just { match: restaurant "a", leaving: false } } (Swiping (restaurant "b"))) "It&#39;s a match: "
      renders (Active swiper { toast = Just { match: restaurant "a", leaving: false } } (Swiping (restaurant "b"))) "aria-label=\"Dismiss\""
      renders (Active swiper { toast = Just { match: restaurant "a", leaving: true } } (Swiping (restaurant "b"))) "animate-toast-out"

    it "points at the photo tap areas only when a card has more than one photo" do
      renders (Active swiper (Swiping (restaurant "a"))) "m9 18 6-6-6-6"
      html <- liftEffect $ render (view (Active swiper (Swiping (bare "a"))))
      html `shouldSatisfy` (not <<< contains (Pattern "m9 18 6-6-6-6"))
    it "says who the group is waiting on when out of cards" do
      renders (Active swiper { people = [ { you: true, status: Status.Swiping, swiped: 5, left: Just 0 }, { you: false, status: Status.Swiping, swiped: 3, left: Just 12 }, { you: false, status: Status.Done, swiped: 9, left: Just 0 } ] } NoneLeft) "Waiting on Friend 1 (12 left)"
    it "tells people their swipes are waiting while some are unsent" do
      renders (Active swiper { unsent = [ { id: RestaurantId "a", liked: true } ] } (Swiping (restaurant "b"))) "Your swipes are saved"
    it "shows a local QR code in the lobby, without the unreadable link under it" do
      renders (InLobby lobbyAt) "src=\"data:image/svg+xml"
      renders (InLobby lobbyAt) "Share invite"
    it "puts the chosen chips in the vibe box as tokens, and the rest as suggestions" do
      let picked = lobbyAt { vibe { chips = [ "patio" ] } }
      renders (InLobby picked) "aria-label=\"Remove ☀️ Patio\""
      rendersNot (InLobby picked) ">☀️ Patio</button>"
      renders (InLobby picked) ">🥦 Veggie</button>"
      renders (InLobby lobbyAt) "placeholder=\"What are you in the mood for?\""
      renders (InLobby picked) "placeholder=\"Anything else?\""
    it "shows the saved craving in the box first, or what's being typed while it's open" do
      renders (InLobby lobbyAt { vibe { craving = Just "ramen" } }) ">“ramen”<"
      renders (InLobby lobbyAt { vibe { craving = Just "ramen" }, vibeOpen = true, draft = "tac" }) "value=\"tac\""
    it "filters the suggestions by what's typed while the box is open" do
      renders (InLobby lobbyAt { vibeOpen = true, draft = "veg" }) ">🥦 Veggie</button>"
      rendersNot (InLobby lobbyAt { vibeOpen = true, draft = "veg" }) ">☀️ Patio</button>"
      renders (InLobby lobbyAt { vibeOpen = true, draft = "veg" }) ">Done<"
    it "locks the vibe box once someone starts swiping" do
      renders (InLobby lobbyAt { vibe { chips = [ "patio" ], locked = true } }) "Locked in"
      rendersNot (InLobby lobbyAt { vibe { chips = [ "patio" ], locked = true } }) "aria-label=\"Suggestions\""
    it "puts the price first in the vibe box, with the phone's own picker" do
      renders (InLobby lobbyAt) ">Any price<"
      renders (InLobby lobbyAt { vibe { ceiling = Just 30 } }) ">Under $30<"
      renders (InLobby lobbyAt) "aria-label=\"Price per person\""
      renders (InLobby lobbyAt) ">Under $60 a person<"
      renders (InLobby lobbyAt { vibe { ceiling = Just 30 } }) "bg-brand-500 text-white\">Under $30"
    it "shows the price ceiling with the vibe while swiping, and why nothing's left" do
      renders (Active swiper { sheet = Just SessionSheet, ceiling = Just 30 } (Swiping (restaurant "a"))) ">Under $30<"
      renders (Active swiper { ceiling = Just 30 } NoneLeft) "Only places under $30 a person"
      rendersNot (Active swiper NoneLeft) "Only places under"
    it "shows the QR code full screen when tapped" do
      renders (InLobby lobbyAt { bigQR = true }) "Tap to close"
    it "shows the restaurant while swiping" do
      renders (Active swiper (Swiping (restaurant "Pho Real"))) "Pho Real"
      renders (Active swiper (Swiping (restaurant "Pho Real"))) "aria-label=\"0 matches\""
      renders (InLobby lobbyAt) "aria-label=\"Start a new session\""
    it "marks restaurants someone else liked" do
      renders (Active swiper { othersLiked = [ RestaurantId "a" ] } (Swiping (restaurant "a"))) "Someone&#39;s keen"
    it "shows the photo through the backend with its credit and a Google Maps link" do
      renders (Active swiper (Swiping (restaurant "a"))) "src=\"/api/photo?name=places/a/photos/p1\""
      renders (Active swiper (Swiping (restaurant "a"))) "Photo: "
      renders (Active swiper (Swiping (restaurant "a"))) ">Google Maps<"
    it "credits OpenStreetMap for its places" do
      renders (Active swiper (Swiping ((bare "Pho Real") { source = "openstreetmap", url = Just "https://www.openstreetmap.org/node/1" }))) "© OpenStreetMap contributors"
      renders (Active swiper (Swiping ((bare "Pho Real") { source = "openstreetmap", url = Just "https://www.openstreetmap.org/node/1" }))) ">OpenStreetMap<"
    it "shows the photo picked, its own credit, and a bar per photo" do
      renders (Active swiper { photo = 1 } (Swiping (restaurant "a"))) "src=\"/api/photo?name=places/a/photos/p2\""
      renders (Active swiper { photo = 1 } (Swiping (restaurant "a"))) "Photo: Kai"
      renders (Active swiper { photo = 1 } (Swiping (restaurant "a"))) "aria-label=\"Photo 2 of 2\""
    it "badges the chosen chips Google confirms, and only those" do
      let
        chips = [ { id: "patio", label: "Patio" }, { id: "veggie", label: "Veggie" } ]
        shown = Active swiper { vibe = chips } (Swiping (restaurant "a"))
      renders shown "backdrop-blur\">Patio"
      rendersNot shown "backdrop-blur\">Veggie"
      rendersNot (Active swiper (Swiping (restaurant "a"))) "backdrop-blur\">Patio"
    it "links to a search for the menu from a card's details" do
      renders (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) "search?q=a%20menu"
    it "shows the reviews under the summary when it's opened, crediting their authors" do
      let open = Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))
      renders open "Rich broth, fast service."
      renders open "a month ago"
      renders open "https://maps.google.com/contrib/2"
      renders open "Cash only."
      rendersNot (Active swiper (Swiping (restaurant "a"))) "Rich broth, fast service."
      rendersNot (Active swiper { sheet = Just DetailsSheet } (Swiping (bare "a") { summary = Just { text: "x", disclosure: Nothing } })) "What people said"

    it "previews the summary on tall screens, and shows it with Google's disclosure in a card's details" do
      renders (Active swiper (Swiping (restaurant "a"))) "tall:block\" tabIndex=\"-1\"><span class=\"line-clamp-2\">Bright noodle spot"
      renders (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) "Bright noodle spot"
      renders (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) "Summarized with Gemini"
    it "loads Yelp photos straight from their url" do
      renders (Active swiper (Swiping ((restaurant "a") { source = "yelp", photos = [ { name: Nothing, url: Just "https://s3-media1.fl.yelpcdn.com/a.jpg", author: Nothing } ] }))) "src=\"https://s3-media1.fl.yelpcdn.com/a.jpg\""
    it "copes with a place that has no photo, rating or link" do
      renders (Active swiper (Swiping (bare "Mystery Diner"))) "Mystery Diner"
    it "celebrates a match" do
      renders (Active swiper (Matched (restaurant "a"))) "a match!"
      renders (Active swiper (Matched (restaurant "a"))) "motion-reduce:hidden"
    it "announces a match to screen readers, with an empty region until then" do
      renders (Active swiper (Matched (restaurant "a"))) "aria-live=\"polite\">It&#39;s a match! Everyone&#39;s hungry for a"
      renders (Active swiper (Swiping (restaurant "a"))) "aria-live=\"polite\"></p>"
    it "offers to try again after an error" do
      renders (ServerError "Could not reach the server") "Try again"
    it "offers to search further, saying how far" do
      renders (Active swiper NoneLeft) "Search further (up to 10 km)"
      renders (Active swiper { radius = 40000.0 } NoneLeft) "Search further (up to 50 km)"
    it "says when there is nothing left" do
      renders (Active swiper NoneLeft) "everything nearby"
      renders (NeedLocation { session: SessionId "s", user: UserId "u", message: "Location is blocked for this site.", picker: Nothing }) "We need your location"
      renders (NeedLocation { session: SessionId "s", user: UserId "u", message: "Location is blocked for this site.", picker: Nothing }) "Location is blocked for this site."
      renders (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) ">Try again<"
      renders (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) "Tell us where you&#39;re eating"
      renders (InLobby lobbyAt) ">you all<"
      renders (InLobby lobbyAt) ">Somewhere else?<"
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) ">Kelowna<"
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) ">Change<"
      rendersNot (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) "Use our locations"
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace }, picker = Just blankPicker }) ">Use our locations<"
      rendersNot (InLobby lobbyAt { picker = Just blankPicker }) "Use our locations"
      rendersNot (InLobby lobbyAt { picker = Just blankPicker }) ">Cancel<"
      renders (InLobby lobbyAt { vibe { locked = true } }) "· Locked in"
      rendersNot (InLobby lobbyAt { vibe { locked = true } }) "Somewhere else?"
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace }, placeChanged = true }) "Someone set the place to Kelowna"
      renders (InLobby lobbyAt { placeChanged = true }) "Someone switched back to your own locations"
      renders (InLobby lobbyAt { picker = Just blankPicker { results = Just [ kelowna ] } }) "Where are you eating?"
      renders (InLobby lobbyAt { picker = Just blankPicker { results = Just [ kelowna ] } }) "Kelowna, BC, Canada"
      renders (InLobby lobbyAt { picker = Just blankPicker { results = Just [] } }) "Nothing matched"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, friend, { you: false, status: Status.Away, swiped: 0, left: Nothing } ] } NoneLeft) "2 here · 1 done"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, { you: false, status: Status.Away, swiped: 0, left: Nothing } ] } NoneLeft) "border-dashed"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, friend ] } NoneLeft) ">You<"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, friend ] } NoneLeft) ">Friend 1<"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, friend ] } NoneLeft) ">12 left<"
      renders (Active swiper { sheet = Just SessionSheet, people = [ me, friend ] } NoneLeft) "width: 20%"
      renders (Active swiper { loc = Nothing } (Swiping (restaurant "a"))) "Showing places near where your group started"
      renders (Active swiper NoneLeft) "Start a new session<"
