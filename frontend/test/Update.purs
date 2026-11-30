-- | `update`: each message in each state, and the effects it starts
module Test.Update (spec) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..), fst, snd)
import Tender.App (locationText)
import Tender.Browser (LocationProblem(..))
import Tender.Message (Message(..))
import Tender.Model (Model(..), Screen(..), Sheet(..))
import Tender.Types (RestaurantId(..), SessionId(..), UserId(..))
import Test.Fixtures (blankPicker, decided, friend, here, kelowna, kelownaPlace, likedWithMatches, lobbyAt, matchedOn, me, nope, patio, restaurant, step, swiper, veggie, withMatches, withPeople, yes)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = do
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
