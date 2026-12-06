-- | `update`: each message in each state, and the effects it starts
module Test.Update (spec) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..), fst, snd)
import Tender.Api (ApiError(..), routeOf)
import Tender.App (locationText)
import Tender.Browser (LocationProblem(..))
import Tender.Effects (Effect(..), copiedFor, reportShown, firstHeartbeat, placeChangedFor, pollEvery, retryEvery, seconds, toastFor, undoFor, vibeNewsFor)
import Tender.Message (InviteMessage(..), LobbyMessage(..), Message(..), PickerMessage(..), SessionMessage(..))
import Tender.Model (DraftStatus(..), LobbySheet(..), Lookup(..), Model(..), Screen(..), Searching(..), Sheet(..), VibeNews(..), draftOf, loadingDraft)
import Tender.Run (resendFailed)
import Tender.Types (Failure, RestaurantId(..), Revision(..), SessionId(..), UserId(..))
import Test.Fixtures (blankPicker, decided, friend, here, kelowna, kelownaPlace, likedWithMatches, lobbyAt, matchedOn, me, nope, patio, restaurant, step, swiper, veggie, withMatches, withPeople, yes)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = do
  describe "update" do
    it "fetches the restaurants once started" do
      step (InLobby lobbyAt) (Started (SessionId "s") (UserId "u") (Right here))
        `shouldEqual` Tuple (Active swiper { reach { radius = 0.0, maxRadius = 0.0 } } Fetching) [ FirstSearch (SessionId "s") (UserId "u") (Right here), After firstHeartbeat (Session Heartbeat) ]

    it "shows the first restaurant and keeps the rest" do
      step (Active swiper Fetching) (Session (Loaded { restaurants: [ restaurant "a", restaurant "b" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: false }))
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) []

    it "starts with what others already liked" do
      step (Active swiper Fetching) (Session (Loaded { restaurants: [ restaurant "a", restaurant "b", restaurant "c" ], othersLiked: [ RestaurantId "c" ], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: false }))
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "a", restaurant "b" ], othersLiked = [ RestaurantId "c" ] } (Swiping (restaurant "c"))) []

    it "says there are none when the search finds nothing" do
      step (Active swiper Fetching) (Session (Loaded { restaurants: [], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: false })) `shouldEqual` Tuple (Active swiper NoneLeft) []

    it "moves to the next restaurant without asking the server" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) []

    it "moves restaurants others just liked to the front" do
      step (Active swiper { upcoming = [ restaurant "b", restaurant "c", restaurant "d" ] } (Swiping (restaurant "a"))) (decided "a" false [ "d" ])
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "b", restaurant "c" ], othersLiked = [ RestaurantId "d" ], history = [ nope "a" ] } (Swiping (restaurant "d"))) []

    it "ignores a late decision for a restaurant already passed" do
      step (Active swiper { upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) []

    it "records a match" do
      step (Active swiper (Swiping (restaurant "a"))) (likedWithMatches "a" [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ matchedOn "a" ] } (Matched (restaurant "a"))) [ Vibrate ]

    it "only toasts a match after the first, so swiping isn't interrupted" do
      step (Active swiper { upcoming = [ restaurant "b" ], matches = [ restaurant "z" ], liked = [ restaurant "z" ] } (Swiping (restaurant "a"))) (likedWithMatches "a" [ "a", "z" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a", restaurant "z" ], matches = [ restaurant "a", restaurant "z" ], toast = Just { match: restaurant "a", leaving: false }, history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) [ Vibrate, After toastFor (Session (HideToast (RestaurantId "a"))) ]

    it "keeps swiping when a swipe can't be sent, and sends it again later" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (Session (NotSent { id: RestaurantId "a", liked: true }))
        `shouldEqual` Tuple (Active swiper { upcoming = [], liked = [ restaurant "a" ], outbox { unsent = [ { id: RestaurantId "a", liked: true } ] }, history = [ yes "a" ] } (Swiping (restaurant "b"))) [ After retryEvery (Session RetryUnsent), reportShown (Active swiper (Swiping (restaurant "a"))) "/api/decision" "A swipe couldn't be sent" ]

    it "stops resending swipes once the session is gone" do
      next <- resendFailed (NotFound gone)
      map (fst <<< step (Active swiper { outbox { unsent = [ { id: RestaurantId "a", liked: true } ] } } (Swiping (restaurant "b")))) next
        `shouldEqual` Just (ServerError "Session not found")

    it "reports a resent swipe that finds the session gone, but not one that is only waiting" do
      let
        waiting = Active swiper { outbox { unsent = [ { id: RestaurantId "a", liked: true } ] } } (Swiping (restaurant "b"))
      next <- resendFailed (NotFound gone)
      map (snd <<< step waiting) next
        `shouldEqual` Just [ ReportError { message: "Session not found", screen: "swiping", request: Just "/api/undo", status: Just 404 } ]
      step waiting (Session RetryUnsent) `shouldEqual` Tuple waiting [ Resend (UserId "u") { id: RestaurantId "a", liked: true } ]

    it "opens the vibe editor at once, then fills it in with the group's vibe" do
      let
        withSheet = Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))
        opening = loadingDraft (Just SessionSheet) swiper.wanted
        editing d = Active swiper { sheet = Just (VibeEditor d) } (Swiping (restaurant "a"))
        vibe = lobbyAt.vibe { chips = [ "patio" ], ceilings = [ 20, 30 ] }
      step withSheet (Session EditVibe) `shouldEqual` Tuple (editing opening) [ LoadVibe (SessionId "s") ]
      step (editing opening) (Session (VibeLoaded vibe)) `shouldEqual` Tuple (editing (draftOf vibe) { returnTo = Just SessionSheet }) []
      -- A failure says so, with a way to try again
      fst (step (editing opening) (Session (VibeLoadFailed "Couldn't reach the server")))
        `shouldEqual` editing opening { status = CouldNotOpen "Couldn't reach the server" }
      snd (step (editing opening) (Session (VibeLoadFailed "Couldn't reach the server")))
        `shouldEqual` [ reportShown (editing opening) "/api/vibe/:session" "Couldn't reach the server" ]
      -- Arriving after the editor was closed, it opens nothing
      fst (step withSheet (Session (VibeLoaded vibe))) `shouldEqual` withSheet
      -- Nothing can be changed until it's there
      fst (step (editing opening) (Session (EditChip "veggie"))) `shouldEqual` editing opening

    it "opens the vibe editor from the out-of-restaurants screen too, and cancels back to it" do
      let opening = loadingDraft Nothing swiper.wanted
      step (Active swiper NoneLeft) (Session EditVibe)
        `shouldEqual` Tuple (Active swiper { sheet = Just (VibeEditor opening) } NoneLeft) [ LoadVibe (SessionId "s") ]
      fst (step (Active swiper { sheet = Just (VibeEditor opening) } NoneLeft) (Session CancelEdit))
        `shouldEqual` Active swiper NoneLeft
      -- Trying again after a failure keeps where it came from
      fst (step (Active swiper { sheet = Just (VibeEditor opening { status = CouldNotOpen "x" }) } NoneLeft) (Session EditVibe))
        `shouldEqual` Active swiper { sheet = Just (VibeEditor opening) } NoneLeft

    it "sends only a change, once" do
      let
        draft = draftOf lobbyAt.vibe { chips = [ "patio" ], ceilings = [ 20, 30 ] }
        editing d = Active swiper { sheet = Just (VibeEditor d) } (Swiping (restaurant "a"))
      fst (step (editing draft) (Session (EditChip "veggie"))) `shouldEqual` editing draft { chips = [ "patio", "veggie" ] }
      fst (step (editing draft) (Session (EditCeiling (Just 20)))) `shouldEqual` editing draft { ceiling = Just 20 }
      -- Nothing changed yet, so there's nothing to send
      step (editing draft) (Session ApplyVibe) `shouldEqual` Tuple (editing draft) []
      -- Toggling a chip off and on again, or spaces around the craving, is no change either
      step (editing draft { craving = "  " }) (Session ApplyVibe) `shouldEqual` Tuple (editing draft { craving = "  " }) []
      step (editing draft { craving = "tacos" }) (Session ApplyVibe)
        `shouldEqual` Tuple (editing draft { craving = "tacos", status = Saving }) [ StoreWanted (SessionId "s") { chips: [ "patio" ], craving: "tacos", ceiling: Nothing } ]
      -- While it's on its way, edits wait and a second tap sends nothing
      fst (step (editing draft { craving = "tacos", status = Saving }) (Session (EditChip "veggie")))
        `shouldEqual` editing draft { craving = "tacos", status = Saving }
      step (editing draft { craving = "tacos", status = Saving }) (Session ApplyVibe)
        `shouldEqual` Tuple (editing draft { craving = "tacos", status = Saving }) []

    it "closes the keyboard when Enter is pressed in the craving" do
      let editing = Active swiper { sheet = Just (VibeEditor (draftOf lobbyAt.vibe)) } (Swiping (restaurant "a"))
      step editing (Session CravingDone) `shouldEqual` Tuple editing [ LeaveField "vibe-edit-craving" ]

    it "goes back to the cards once changed, and searches with it" do
      let saving = (draftOf lobbyAt.vibe) { craving = "tacos", status = Saving }
      step (Active swiper { sheet = Just (VibeEditor saving) } (Swiping (restaurant "a")))
        (Session (VibeApplied { vibe: [ patio ], craving: Just "tacos", ceiling: Just 20, rev: Revision 1 }))
        `shouldEqual` Tuple (Active swiper { searching = Just (Reloading (Just { rev: Revision 1, before: swiper.wanted })) } (Swiping (restaurant "a"))) [ SearchAgain (UserId "u") (Just here) ]
      -- The same vibe again: nothing to search for
      step (Active swiper { sheet = Just (VibeEditor saving) } (Swiping (restaurant "a")))
        (Session (VibeApplied { vibe: [], craving: Nothing, ceiling: Nothing, rev: Revision 0 }))
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []

    it "keeps the draft and says why when the change is refused, and cancels back to the sheet" do
      let draft = (draftOf lobbyAt.vibe) { craving = "tacos", status = Saving, returnTo = Just SessionSheet }
      fst (step (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) (Session (VibeRefused "Too many changes")))
        `shouldEqual` Active swiper { sheet = Just (VibeEditor draft { status = Refused "Too many changes" }) } (Swiping (restaurant "a"))
      fst (step (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))

    it "searches again once, when a heartbeat says the vibe changed" do
      let heard rev = Session (HeardBack (Just { people: [], matches: [], next: 10, vibeRev: Revision rev, vibeChangesLeft: 3 }))
      step (Active swiper (Swiping (restaurant "a"))) (heard 1)
        `shouldEqual` Tuple (Active swiper { searching = Just (Reloading Nothing), changesLeft = Just 3 } (Swiping (restaurant "a"))) [ After (seconds 10) (Session Heartbeat), SearchAgain (UserId "u") (Just here) ]
      -- Not again while that search is on its way
      step (Active swiper { searching = Just (Reloading Nothing) } (Swiping (restaurant "a"))) (heard 1)
        `shouldEqual` Tuple (Active swiper { searching = Just (Reloading Nothing), changesLeft = Just 3 } (Swiping (restaurant "a"))) [ After (seconds 10) (Session Heartbeat) ]
      -- Nor once the cards are from that change
      step (Active swiper { wanted { rev = Revision 1 } } (Swiping (restaurant "a"))) (heard 1)
        `shouldEqual` Tuple (Active swiper { wanted { rev = Revision 1 }, changesLeft = Just 3 } (Swiping (restaurant "a"))) [ After (seconds 10) (Session Heartbeat) ]

    it "keeps the cards and tries again at the next heartbeat when the search fails" do
      step (Active swiper { searching = Just (Reloading Nothing) } (Swiping (restaurant "a"))) (Session ReloadFailed)
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) [ reportShown (Active swiper (Swiping (restaurant "a"))) "/api/restaurants" "Couldn't search again with the new vibe" ]
      snd (step (Active swiper (Swiping (restaurant "a"))) (Session (HeardBack (Just { people: [], matches: [], next: 10, vibeRev: Revision 1, vibeChangesLeft: 3 }))))
        `shouldEqual` [ After (seconds 10) (Session Heartbeat), SearchAgain (UserId "u") (Just here) ]

    it "drops search replies from before the vibe last changed" do
      let
        old = { restaurants: [ restaurant "z" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 10000.0, maxRadius: 50000.0, rev: Revision 0, more: false }
        newer = swiper { wanted { rev = Revision 1 }, upcoming = [ restaurant "b" ] }
      step (Active newer { searching = Just (Reloading Nothing) } (Swiping (restaurant "a"))) (Session (Reloaded old))
        `shouldEqual` Tuple (Active newer (Swiping (restaurant "a"))) []
      -- Searching further just before the change: those places don't fit now
      step (Active newer { searching = Just Widening } (Swiping (restaurant "a"))) (Session (Widened old))
        `shouldEqual` Tuple (Active newer (Swiping (restaurant "a"))) []

    it "keeps the card in front and replaces the rest when the vibe changed" do
      let
        found = { restaurants: [ restaurant "a", restaurant "x", restaurant "y" ], othersLiked: [], vibe: [ patio ], craving: Just "tacos", ceiling: Just 20, radius: 5000.0, maxRadius: 50000.0, rev: Revision 1, more: false }
        news = TheyChanged (Revision 1) { places: 2, afterThis: true }
        changed = swiper { upcoming = [ restaurant "x", restaurant "y" ], wanted = { vibe: [ patio ], craving: Just "tacos", ceiling: Just 20, rev: Revision 1 }, vibeNews = Just news }
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (Session (Reloaded found))
        `shouldEqual` Tuple (Active changed (Swiping (restaurant "a"))) [ After vibeNewsFor (Session (VibeNewsSeen (Revision 1))) ]
      -- Out of cards, the new ones start at once
      fst (step (Active swiper NoneLeft) (Session (Reloaded found { restaurants = [ restaurant "x" ] })))
        `shouldEqual` Active changed { upcoming = [], vibeNews = Just (TheyChanged (Revision 1) { places: 1, afterThis: false }) } (Swiping (restaurant "x"))
      -- Nothing this person hasn't seen: the news says so rather than promise cards
      fst (step (Active swiper NoneLeft) (Session (Reloaded found { restaurants = [] })))
        `shouldEqual` Active changed { upcoming = [], vibeNews = Just (TheyChanged (Revision 1) { places: 0, afterThis: false }) } NoneLeft
      step (Active changed (Swiping (restaurant "a"))) (Session (VibeNewsSeen (Revision 1)))
        `shouldEqual` Tuple (Active changed { vibeNews = Nothing } (Swiping (restaurant "a"))) []
      -- The first change's timer leaves the second change's news up
      step (Active changed { vibeNews = Just (TheyChanged (Revision 2) { places: 2, afterThis: true }) } (Swiping (restaurant "a"))) (Session (VibeNewsSeen (Revision 1)))
        `shouldEqual` Tuple (Active changed { vibeNews = Just (TheyChanged (Revision 2) { places: 2, afterThis: true }) } (Swiping (restaurant "a"))) []

    it "tells the person who changed the vibe, and lets them undo it" do
      let
        before = swiper.wanted
        found = { restaurants: [ restaurant "x" ], othersLiked: [], vibe: [ patio ], craving: Nothing, ceiling: Just 20, radius: 5000.0, maxRadius: 50000.0, rev: Revision 1, more: false }
        mine = Active swiper { searching = Just (Reloading (Just { rev: Revision 1, before })) } (Swiping (restaurant "a"))
        changed = swiper { upcoming = [ restaurant "x" ], wanted = { vibe: [ patio ], craving: Nothing, ceiling: Just 20, rev: Revision 1 }, vibeNews = Just (YouChanged (Revision 1) before { places: 1, afterThis: true }) }
      -- Their own change stays up longer, as it can be undone
      step mine (Session (Reloaded found)) `shouldEqual` Tuple (Active changed (Swiping (restaurant "a"))) [ After undoFor (Session (VibeNewsSeen (Revision 1))) ]
      -- Undoing puts back the vibe from before, as a change like any other
      step (Active changed (Swiping (restaurant "a"))) (Session UndoVibeChange)
        `shouldEqual` Tuple (Active changed { vibeNews = Nothing } (Swiping (restaurant "a"))) [ StoreWanted (SessionId "s") { chips: [], craving: "", ceiling: Nothing } ]
      -- Someone else's change can't be undone from here
      step (Active changed { vibeNews = Just (TheyChanged (Revision 1) { places: 1, afterThis: true }) } (Swiping (restaurant "a"))) (Session UndoVibeChange)
        `shouldEqual` Tuple (Active changed { vibeNews = Just (TheyChanged (Revision 1) { places: 1, afterThis: true }) } (Swiping (restaurant "a"))) []
      -- A refused undo says why over the cards
      step (Active changed { vibeNews = Nothing } (Swiping (restaurant "a"))) (Session (VibeRefused "Too many changes"))
        `shouldEqual` Tuple (Active changed { vibeNews = Just (UndoRefused (Revision 1) "Too many changes") } (Swiping (restaurant "a"))) [ After vibeNewsFor (Session (VibeNewsSeen (Revision 1))), reportShown (Active changed { vibeNews = Nothing } (Swiping (restaurant "a"))) "/api/wanted/:session" "Too many changes" ]

    it "remembers a like that isn't a match yet" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (likedWithMatches "a" [])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], history = [ yes "a" ] } (Swiping (restaurant "b"))) []

    it "celebrates a match someone else completed after this person liked it" do
      step (Active swiper { liked = [ restaurant "a" ] } (Swiping (restaurant "b"))) (decided "b" false [] # withMatches [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ nope "b" ] } (Matched (restaurant "a"))) [ Vibrate ]

    it "doesn't celebrate a match twice" do
      step (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "b" false [] # withMatches [ "a" ])
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], history = [ nope "b" ] } (Swiping (restaurant "c"))) []

    it "sends a like while swiping" do
      step (Active swiper (Swiping (restaurant "a"))) (Session Like)
        `shouldEqual` Tuple (Active swiper { outbox { waiting = true } } (Swiping (restaurant "a"))) [ SendSwipe (UserId "u") { id: RestaurantId "a", liked: true } ]

    it "sends a dislike while swiping" do
      step (Active swiper (Swiping (restaurant "a"))) (Session Dislike)
        `shouldEqual` Tuple (Active swiper { outbox { waiting = true } } (Swiping (restaurant "a"))) [ SendSwipe (UserId "u") { id: RestaurantId "a", liked: false } ]

    it "likes with the right arrow key" do
      step (Active swiper (Swiping (restaurant "a"))) (KeyPressed "ArrowRight")
        `shouldEqual` Tuple (Active swiper { outbox { waiting = true } } (Swiping (restaurant "a"))) [ SendSwipe (UserId "u") { id: RestaurantId "a", liked: true } ]

    it "closes the open dialog with Escape, the celebration before the matches" do
      fst (step (Active swiper { upcoming = [ restaurant "b" ] } (Matched (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper { upcoming = [] } (Swiping (restaurant "b"))
      fst (step (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))
      fst (step (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))
      fst (step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) (KeyPressed "Escape"))
        `shouldEqual` Active swiper (Swiping (restaurant "a"))

    it "opens the lobby's big QR code, and closes it or the place lookup with Escape" do
      step (InLobby lobbyAt) (Lobby ToggleQR) `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just BigQR }) []
      fst (step (InLobby lobbyAt { sheet = Just BigQR }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt
      fst (step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt

    it "opens and closes the session sheet" do
      step (Active swiper (Swiping (restaurant "a"))) (Session ToggleSession)
        `shouldEqual` Tuple (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) []
      step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) (Session ToggleSession)
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []

    it "shows the QR code over the session sheet, and Escape goes back to the sheet" do
      let
        withSheet = Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))
        withCode = Active swiper { sheet = Just (InviteCode "https://example.com/s") } (Swiping (restaurant "a"))
      step withSheet (Session ShowInviteCode) `shouldEqual` Tuple withSheet [ ReadInviteLink (SessionId "s") ]
      step withSheet (Session (InviteCodeShown "https://example.com/s")) `shouldEqual` Tuple withCode []
      fst (step withCode (KeyPressed "Escape")) `shouldEqual` withSheet

    it "doesn't open the session sheet when the QR code is closed late" do
      step (Active swiper (Swiping (restaurant "a"))) (Session HideInviteCode)
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []
      step (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) (Session HideInviteCode)
        `shouldEqual` Tuple (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) []

    it "ignores the invite link arriving once the session sheet has gone" do
      step (Active swiper (Swiping (restaurant "a"))) (Session (InviteCodeShown "https://example.com/s"))
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []

    it "doesn't swipe with the arrow keys from behind a sheet" do
      step (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) (KeyPressed "ArrowRight")
        `shouldEqual` Tuple (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) []
      step (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) (KeyPressed "ArrowLeft")
        `shouldEqual` Tuple (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) []

    it "shows the invite link was copied from the session sheet" do
      step (Active swiper (Swiping (restaurant "a"))) (Invite LinkCopied)
        `shouldEqual` Tuple (Active swiper { copied = true } (Swiping (restaurant "a"))) [ After copiedFor (Invite HideCopied) ]

    it "stops showing the location warning once dismissed" do
      step (Active swiper { loc = Nothing } (Swiping (restaurant "a"))) (Session DismissWarning)
        `shouldEqual` Tuple (Active swiper { loc = Nothing, warningDismissed = true } (Swiping (restaurant "a"))) []

    it "ignores other keys" do
      step (Active swiper (Swiping (restaurant "a"))) (KeyPressed "x")
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []

    it "ignores a like when not looking at a restaurant" do
      step (Active swiper Fetching) (Session Like) `shouldEqual` Tuple (Active swiper Fetching) []

    it "moves on from a match" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Matched (restaurant "a"))) (Session Continue)
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) []

    it "searches from the session's location when the user's couldn't be found" do
      step Loading (Started (SessionId "s") (UserId "u") (Left NotAllowed))
        `shouldEqual` Tuple (Active swiper { loc = Nothing, reach { radius = 0.0, maxRadius = 0.0 } } Fetching) [ FirstSearch (SessionId "s") (UserId "u") (Left NotAllowed), After firstHeartbeat (Session Heartbeat) ]

    it "asks for the location again, as the same user, when there's none to search from" do
      step (Active swiper Fetching) (LocationFailed (SessionId "s") (UserId "u") Blocked "Nobody else has one.")
        `shouldEqual` Tuple (NeedLocation { session: SessionId "s", user: UserId "u", message: locationText Blocked <> " Nobody else has one.", picker: Nothing }) []
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) RetryLocation `shouldEqual` Tuple Loading [ Locate (SessionId "s") (UserId "u") ]
      step (InLobby lobbyAt) RetryLocation `shouldEqual` Tuple (InLobby lobbyAt) []

    it "says what to do for each way finding the location can fail" do
      locationText Blocked `shouldSatisfy` contains (Pattern "address bar")
      locationText DeviceOff `shouldSatisfy` contains (Pattern "device's settings")
      locationText NotAllowed `shouldSatisfy` contains (Pattern "allow it when your browser asks")
      locationText TimedOut `shouldSatisfy` contains (Pattern "too long")

    it "opens the picker in the lobby until it's locked" do
      step (InLobby lobbyAt) (Picker OpenPicker) `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) []
      step (InLobby lobbyAt { vibe { locked = true } }) (Picker OpenPicker) `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) []
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) (Picker ClosePicker) `shouldEqual` Tuple (InLobby lobbyAt) []

    it "looks up what was typed once it's long enough" do
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) (Picker (PlaceQuery "K"))
        `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { query = "K" }) }) []
      -- The backend says if it's too short, so even one letter is sent
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { query = "K" }) }) (Picker FindPlaces)
        `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { query = "K", lookup = Looking Nothing }) }) [ LookUpPlaces "K" ]
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { query = "Kelowna" }) }) (Picker FindPlaces)
        `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { query = "Kelowna", lookup = Looking Nothing }) }) [ LookUpPlaces "Kelowna" ]
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Looking Nothing }) }) (Picker (PlacesFound (Right [ kelowna ])))
        `shouldEqual` Tuple (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Results [ kelowna ] }) }) []

    it "reports a place lookup that failed on the network or the server, but not one refused over what was typed" do
      let
        picking = InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Looking Nothing }) }
        failedWith status = snd (step picking (Picker (PlacesFound (Left { message: "Nope", request: "/api/places", status }))))
        reported status = [ ReportError { message: "Nope", screen: "lobby", request: Just "/api/places", status } ]
      failedWith Nothing `shouldEqual` reported Nothing
      failedWith (Just 502) `shouldEqual` reported (Just 502)
      failedWith (Just 400) `shouldEqual` []
      failedWith (Just 429) `shouldEqual` []
      -- It still says so on screen
      fst (step picking (Picker (PlacesFound (Left { message: "Nope", request: "/api/places", status: Just 400 }))))
        `shouldEqual` InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = LookupFailed "Nope" }) }

    it "shares the chosen place with the session, and can go back to locations" do
      step (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) (Picker (ChoosePlace kelowna))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) [ StorePlace (SessionId "s") (Just kelownaPlace) ]
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) (Picker ClearPlace) `shouldEqual` Tuple (InLobby lobbyAt) [ StorePlace (SessionId "s") Nothing ]
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace }, sheet = Just (PlacePicker blankPicker) }) (Picker ClearPlace) `shouldEqual` Tuple (InLobby lobbyAt) [ StorePlace (SessionId "s") Nothing ]

    it "points out a place someone else changed, then stops" do
      step (InLobby lobbyAt) (Lobby (VibePolled lobbyAt.vibe { place = Just kelownaPlace }))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace }, placeChanged = true }) [ After pollEvery (Lobby PollVibe), After placeChangedFor (Lobby PlaceSeen) ]
      step (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) (Lobby (VibePolled lobbyAt.vibe { place = Just kelownaPlace }))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) [ After pollEvery (Lobby PollVibe) ]
      step (InLobby lobbyAt { placeChanged = true }) (Lobby PlaceSeen) `shouldEqual` Tuple (InLobby lobbyAt) []

    it "doesn't point out the place the lobby's first check brings" do
      let joining = lobbyAt { vibe { choices = [] } }
      step (InLobby joining) (Lobby (VibePolled lobbyAt.vibe { place = Just kelownaPlace }))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { place = Just kelownaPlace } }) [ After pollEvery (Lobby PollVibe) ]

    it "starts from a chosen place when there's no location" do
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Nothing }) (Picker OpenPicker)
        `shouldEqual` Tuple (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Just blankPicker }) []
      step (NeedLocation { session: SessionId "s", user: UserId "u", message: "x", picker: Just blankPicker }) (Picker (ChoosePlace kelowna))
        `shouldEqual` Tuple Loading [ StartAt (SessionId "s") (UserId "u") kelownaPlace ]

    it "leaves for a new session from any screen" do
      step (Active swiper (Swiping (restaurant "a"))) NewSession `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) [ ConfirmNewSession ]
      step (InLobby lobbyAt) NewSession `shouldEqual` Tuple (InLobby lobbyAt) [ ConfirmNewSession ]
      step (ServerError "x") NewSession `shouldEqual` Tuple (ServerError "x") [ ConfirmNewSession ]

    it "shows the link was copied, then hides it again" do
      step (InLobby lobbyAt) (Invite LinkCopied) `shouldEqual` Tuple (InLobby lobbyAt { copied = true }) [ After copiedFor (Invite HideCopied) ]
      step (InLobby lobbyAt { copied = true }) (Invite HideCopied) `shouldEqual` Tuple (InLobby lobbyAt) []

    it "flips through a card's photos without going past either end" do
      step (Active swiper (Swiping (restaurant "a"))) (Session NextPhoto) `shouldEqual` Tuple (Active swiper { photo = 1 } (Swiping (restaurant "a"))) []
      step (Active swiper { photo = 1 } (Swiping (restaurant "a"))) (Session NextPhoto) `shouldEqual` Tuple (Active swiper { photo = 1 } (Swiping (restaurant "a"))) []
      step (Active swiper (Swiping (restaurant "a"))) (Session PreviousPhoto) `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) []

    it "opens and closes the details, closed again on the next card" do
      step (Active swiper (Swiping (restaurant "a"))) (Session ToggleDetails) `shouldEqual` Tuple (Active swiper { sheet = Just DetailsSheet } (Swiping (restaurant "a"))) []
      step (Active swiper { sheet = Just DetailsSheet, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) []

    it "shows everyone's progress as each swipe is saved, not at the next heartbeat" do
      step (Active swiper { upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (withPeople [ me, friend ] (decided "a" false []))
        `shouldEqual` Tuple (Active swiper { presence { people = [ me, friend ] }, history = [ nope "a" ] } (Swiping (restaurant "b"))) []
      step (Active swiper (Swiping (restaurant "b"))) (withPeople [ me, friend ] (decided "a" false []))
        `shouldEqual` Tuple (Active swiper { presence { people = [ me, friend ] } } (Swiping (restaurant "b"))) []

    it "keeps the last five swipes to take back" do
      let
        swiped = Active swiper { history = map nope [ "e", "d", "c", "b", "a" ], upcoming = [ restaurant "g" ] } (Swiping (restaurant "f"))
      step swiped (decided "f" false [])
        `shouldEqual` Tuple (Active swiper { history = map nope [ "f", "e", "d", "c", "b" ] } (Swiping (restaurant "g"))) []

    it "takes back the last swipe once nothing else is on its way" do
      step (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) (Session Undo)
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], outbox { waiting = true } } (Swiping (restaurant "b"))) [ TakeBack (UserId "u") (nope "a") ]
      step (Active swiper { history = [ nope "a" ], outbox { waiting = true } } (Swiping (restaurant "b"))) (Session Undo)
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], outbox { waiting = true } } (Swiping (restaurant "b"))) []
      step (Active swiper { history = [ nope "a" ], outbox { unsent = [ { id: RestaurantId "a", liked: false } ] } } (Swiping (restaurant "b"))) (Session Undo)
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ], outbox { unsent = [ { id: RestaurantId "a", liked: false } ] } } (Swiping (restaurant "b"))) []
      step (Active swiper (Swiping (restaurant "b"))) (Session Undo) `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) []

    it "doesn't take back a like that made a match" do
      step (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) (Session Undo)
        `shouldEqual` Tuple (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) []

    it "brings the card back, putting the one in front back on the pile" do
      step (Active swiper { history = [ yes "a", nope "z" ], liked = [ restaurant "a" ], upcoming = [ restaurant "c" ], outbox { waiting = true } } (Swiping (restaurant "b"))) (Session (Undid (yes "a") (Just { undone: true, matches: [], othersLiked: [], people: [ me ] })))
        `shouldEqual` Tuple (Active swiper { history = [ nope "z" ], upcoming = [ restaurant "b", restaurant "c" ], presence { people = [ me ] }, returned = Just (yes "a") } (Swiping (restaurant "a"))) []

    it "brings the last card back from the out-of-restaurants screen" do
      step (Active swiper { history = [ nope "a" ], outbox { waiting = true } } NoneLeft) (Session (Undid (nope "a") (Just { undone: true, matches: [], othersLiked: [], people: [] })))
        `shouldEqual` Tuple (Active swiper { returned = Just (nope "a") } (Swiping (restaurant "a"))) []

    it "keeps a like that turned into a match meanwhile, and says so" do
      step (Active swiper { history = [ yes "a" ], liked = [ restaurant "a" ], matches = [ restaurant "z" ], outbox { waiting = true } } (Swiping (restaurant "b"))) (Session (Undid (yes "a") (Just { undone: false, matches: [ RestaurantId "a", RestaurantId "z" ], othersLiked: [], people: [] })))
        `shouldEqual` Tuple (Active swiper { history = [ matchedOn "a" ], liked = [ restaurant "a" ], matches = [ restaurant "a", restaurant "z" ], toast = Just { match: restaurant "a", leaving: false } } (Swiping (restaurant "b"))) [ Vibrate, After toastFor (Session (HideToast (RestaurantId "a"))) ]

    it "gives up quietly when the server can't be reached" do
      step (Active swiper { history = [ nope "a" ], outbox { waiting = true } } (Swiping (restaurant "b"))) (Session (Undid (nope "a") Nothing))
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) []

    it "takes back a swipe with Backspace or Z, but not from behind a sheet" do
      snd (step (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) (KeyPressed "Backspace")) `shouldEqual` [ TakeBack (UserId "u") (nope "a") ]
      snd (step (Active swiper { history = [ nope "a" ] } NoneLeft) (KeyPressed "z")) `shouldEqual` [ TakeBack (UserId "u") (nope "a") ]
      snd (step (Active swiper { history = [ nope "a" ], sheet = Just SessionSheet } (Swiping (restaurant "b"))) (KeyPressed "z")) `shouldEqual` []

    it "starts each new card on its first photo" do
      step (Active swiper { photo = 1, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) []

    it "opens the vibe box with the saved craving to edit, and saves what's typed" do
      step (InLobby lobbyAt { vibe { craving = Just "ramen" } }) (Lobby OpenVibe)
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "ramen" }, vibeBox = Just "ramen" }) []
      step (InLobby lobbyAt { vibeBox = Just "" }) (Lobby (DraftCraving "tacos"))
        `shouldEqual` Tuple (InLobby lobbyAt { vibeBox = Just "tacos" }) []
      step (InLobby lobbyAt { vibeBox = Just " tacos " }) (Lobby SaveCraving)
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeBox = Just " tacos " }) [ StoreCraving (SessionId "s") " tacos " ]
      step (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeBox = Just "tacos" }) (Lobby SaveCraving)
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" }, vibeBox = Just "tacos" }) []
      step (InLobby lobbyAt { vibe { locked = true } }) (Lobby OpenVibe) `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) []

    it "closes the vibe box with Done or Escape, saving what's typed" do
      step (InLobby lobbyAt { vibeBox = Just "tacos" }) (Lobby CloseVibe)
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "tacos" } }) [ StoreCraving (SessionId "s") "tacos", LeaveField "vibe-box" ]
      fst (step (InLobby lobbyAt { vibeBox = Just "" }) (KeyPressed "Escape")) `shouldEqual` InLobby lobbyAt

    it "takes a picked suggestion in place of what was typed" do
      step (InLobby lobbyAt { vibeBox = Just "pat" }) (Lobby (PickChip "patio"))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { chips = [ "patio" ] }, vibeBox = Just "" }) [ StoreChips (SessionId "s") [ "patio" ], LeaveField "vibe-box" ]

    it "keeps what's being typed when the lobby checks the vibe again" do
      step (InLobby lobbyAt { vibeBox = Just "tac" }) (Lobby (VibePolled lobbyAt.vibe { craving = Just "sushi" }))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe { craving = Just "sushi" }, vibeBox = Just "tac" }) [ After pollEvery (Lobby PollVibe) ]

    it "sets the price ceiling at once and saves it, until swiping starts" do
      step (InLobby lobbyAt) (Lobby (SetCeiling (Just 30))) `shouldEqual` Tuple (InLobby lobbyAt { vibe { ceiling = Just 30 } }) [ StoreCeiling (SessionId "s") (Just 30) ]
      step (InLobby lobbyAt { vibe { ceiling = Just 30 } }) (Lobby (SetCeiling Nothing)) `shouldEqual` Tuple (InLobby lobbyAt) [ StoreCeiling (SessionId "s") Nothing ]
      step (InLobby lobbyAt { vibe { locked = true } }) (Lobby (SetCeiling (Just 30))) `shouldEqual` Tuple (InLobby lobbyAt { vibe { locked = true } }) []

    it "toggles a vibe chip and saves it" do
      step (InLobby lobbyAt) (Lobby (ToggleChip "patio")) `shouldEqual` Tuple (InLobby lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) [ StoreChips (SessionId "s") [ "patio" ] ]
      step (InLobby lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) (Lobby (ToggleChip "patio")) `shouldEqual` Tuple (InLobby lobbyAt) [ StoreChips (SessionId "s") [] ]

    it "doesn't change chips once swiping has started" do
      let locked = lobbyAt { vibe = { chips: [ "patio" ], choices: [ patio, veggie ], locked: true, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }
      step (InLobby locked) (Lobby (ToggleChip "drinks")) `shouldEqual` Tuple (InLobby locked) []

    it "shows the vibe others picked and checks again later" do
      step (InLobby lobbyAt) (Lobby (VibePolled { chips: [ "drinks" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] }))
        `shouldEqual` Tuple (InLobby lobbyAt { vibe = { chips: [ "drinks" ], choices: [ patio, veggie ], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [ 10, 20, 30, 40, 60 ] } }) [ After pollEvery (Lobby PollVibe) ]

    it "stops checking the vibe once swiping" do
      step (Active swiper Fetching) (Lobby PollVibe) `shouldEqual` Tuple (Active swiper Fetching) []

    it "keeps the session's vibe for the swiping screen" do
      step (Active swiper Fetching) (Session (Loaded { restaurants: [ restaurant "a" ], othersLiked: [], vibe: [ patio ], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: false }))
        `shouldEqual` Tuple (Active swiper { wanted { vibe = [ patio ] } } (Swiping (restaurant "a"))) []

    it "searches further from the out of restaurants screen" do
      step (Active swiper NoneLeft) (Session SearchFurther) `shouldEqual` Tuple (Active swiper Fetching) [ SearchPast (UserId "u") (Just here) 5000.0 ]

    it "searches further without leaving the card being swiped" do
      step (Active swiper (Swiping (restaurant "a"))) (Session SearchFurther)
        `shouldEqual` Tuple (Active swiper { searching = Just Widening } (Swiping (restaurant "a"))) [ Widen (UserId "u") (Just here) 5000.0 ]

    it "adds the new ring after the cards still to come" do
      step (Active swiper { searching = Just Widening, upcoming = [ restaurant "b" ] } (Swiping (restaurant "a"))) (Session (Widened { restaurants: [ restaurant "z" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 10000.0, maxRadius: 50000.0, rev: Revision 0, more: false }))
        `shouldEqual` Tuple (Active swiper { reach { radius = 10000.0 }, upcoming = [ restaurant "b", restaurant "z" ] } (Swiping (restaurant "a"))) []

    it "doesn't search further than the furthest Google goes" do
      step (Active swiper { reach { radius = 50000.0 } } NoneLeft) (Session SearchFurther) `shouldEqual` Tuple (Active swiper { reach { radius = 50000.0 } } NoneLeft) []

    it "keeps the wider radius it was given" do
      step (Active swiper Fetching) (Session (Loaded { restaurants: [ restaurant "z" ], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 10000.0, maxRadius: 50000.0, rev: Revision 0, more: false }))
        `shouldEqual` Tuple (Active swiper { reach { radius = 10000.0 } } (Swiping (restaurant "z"))) []

    describe "getting more at the same radius" do
      let
        more rs = { restaurants: rs, othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: true }
        cards ids = map restaurant ids
        withMore = swiper { reach { more = true } }
      it "asks for more once the cards run low" do
        step (Active withMore { upcoming = cards [ "b", "c", "d", "e", "f" ] } (Swiping (restaurant "a"))) (decided "a" false [])
          `shouldEqual` Tuple (Active withMore { upcoming = cards [ "c", "d", "e", "f" ], history = [ nope "a" ], searching = Just GettingMore } (Swiping (restaurant "b"))) [ GetMore (UserId "u") (Just here) ]
      it "doesn't ask while there are plenty, there are no more, or a search is on its way" do
        snd (step (Active withMore { upcoming = cards [ "b", "c", "d", "e", "f", "g" ] } (Swiping (restaurant "a"))) (decided "a" false [])) `shouldEqual` []
        snd (step (Active swiper { upcoming = cards [ "b" ] } (Swiping (restaurant "a"))) (decided "a" false [])) `shouldEqual` []
        snd (step (Active withMore { upcoming = cards [ "b" ], searching = Just Widening } (Swiping (restaurant "a"))) (decided "a" false [])) `shouldEqual` []
      it "adds them behind the cards still to come, leaving out any already there" do
        step (Active withMore { upcoming = cards [ "b" ], searching = Just GettingMore } (Swiping (restaurant "a"))) (Session (GotMore (more (cards [ "a", "b", "x" ])) { more = false }))
          `shouldEqual` Tuple (Active swiper { upcoming = cards [ "b", "x" ] } (Swiping (restaurant "a"))) []
      it "shows the first at once when out of cards" do
        step (Active withMore { searching = Just GettingMore } NoneLeft) (Session (GotMore (more (cards [ "x", "y", "z", "w", "v", "u" ]))))
          `shouldEqual` Tuple (Active withMore { upcoming = cards [ "y", "z", "w", "v", "u" ] } (Swiping (restaurant "x"))) []
      it "keeps asking while more come back thin" do
        step (Active withMore { searching = Just GettingMore } NoneLeft) (Session (GotMore (more (cards [ "x" ]))))
          `shouldEqual` Tuple (Active withMore { searching = Just GettingMore } (Swiping (restaurant "x"))) [ GetMore (UserId "u") (Just here) ]
      it "drops more from before the vibe changed" do
        step (Active withMore { wanted { rev = Revision 1 }, searching = Just GettingMore } (Swiping (restaurant "a"))) (Session (GotMore (more (cards [ "x" ]))))
          `shouldEqual` Tuple (Active withMore { wanted { rev = Revision 1 } } (Swiping (restaurant "a"))) []
      it "searches further next if getting more failed" do
        step (Active withMore { searching = Just GettingMore } NoneLeft) (Session MoreFailed)
          `shouldEqual` Tuple (Active swiper NoneLeft) [ reportShown (Active swiper NoneLeft) "/api/restaurants" "Couldn't get more restaurants" ]

    it "opens and closes the list of matches" do
      step (Active swiper (Swiping (restaurant "a"))) (Session ToggleMatches)
        `shouldEqual` Tuple (Active swiper { sheet = Just MatchesSheet } (Swiping (restaurant "a"))) []

    it "sends a heartbeat from any screen, and keeps the people it hears back" do
      step (Active swiper (Swiping (restaurant "a"))) (Session Heartbeat) `shouldEqual` Tuple (Active swiper (Swiping (restaurant "a"))) [ SendHeartbeat (UserId "u") 10 ]
      step (Active swiper NoneLeft) (Session Heartbeat) `shouldEqual` Tuple (Active swiper NoneLeft) [ SendHeartbeat (UserId "u") 10 ]
      step (Active swiper (Swiping (restaurant "a"))) (Session (HeardBack (Just { people: [ friend ], matches: [], next: 10, vibeRev: Revision 0, vibeChangesLeft: 3 })))
        `shouldEqual` Tuple (Active swiper { presence { people = [ friend ] }, changesLeft = Just 3 } (Swiping (restaurant "a"))) [ After (seconds 10) (Session Heartbeat) ]

    it "waits as long as the backend says before the next heartbeat" do
      step (Active swiper NoneLeft) (Session (HeardBack (Just { people: [], matches: [], next: 5, vibeRev: Revision 0, vibeChangesLeft: 3 })))
        `shouldEqual` Tuple (Active swiper { presence { heartbeatIn = 5 }, changesLeft = Just 3 } NoneLeft) [ After (seconds 5) (Session Heartbeat) ]

    it "keeps the last interval when a heartbeat fails" do
      step (Active swiper { presence { heartbeatIn = 5 } } NoneLeft) (Session (HeardBack Nothing))
        `shouldEqual` Tuple (Active swiper { presence { heartbeatIn = 5 } } NoneLeft) [ After (seconds 5) (Session Heartbeat) ]

    it "keeps going when a heartbeat fails" do
      step (Active swiper { presence { people = [ friend ] } } NoneLeft) (Session (HeardBack Nothing))
        `shouldEqual` Tuple (Active swiper { presence { people = [ friend ] } } NoneLeft) [ After (seconds 10) (Session Heartbeat) ]

    it "celebrates a match heard about while out of cards" do
      step (Active swiper { liked = [ restaurant "a" ] } NoneLeft) (Session (HeardBack (Just { people: [], matches: [ RestaurantId "a" ], next: 10, vibeRev: Revision 0, vibeChangesLeft: 3 })))
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], matches = [ restaurant "a" ], changesLeft = Just 3 } (Matched (restaurant "a"))) [ Vibrate, After (seconds 10) (Session Heartbeat) ]

    it "leaves matches heard about while swiping to the next decision" do
      step (Active swiper { liked = [ restaurant "a" ] } (Swiping (restaurant "b"))) (Session (HeardBack (Just { people: [], matches: [ RestaurantId "a" ], next: 10, vibeRev: Revision 0, vibeChangesLeft: 3 })))
        `shouldEqual` Tuple (Active swiper { liked = [ restaurant "a" ], changesLeft = Just 3 } (Swiping (restaurant "b"))) [ After (seconds 10) (Session Heartbeat) ]

    it "shows when there are no restaurants left" do
      step (Active swiper (Swiping (restaurant "a"))) (decided "a" false [])
        `shouldEqual` Tuple (Active swiper { history = [ nope "a" ] } NoneLeft) []

    it "shows errors" do
      step Loading (FailedToLoad (failure "nope")) `shouldEqual` Tuple (ServerError "nope") [ ReportError { message: "nope", screen: "loading", request: Just "/api/undo", status: Just 404 } ]
      -- With the screen the person was on
      snd (step (Active swiper (Swiping (restaurant "a"))) (FailedToLoad (failure "Unknown user")))
        `shouldEqual` [ ReportError { message: "Unknown user", screen: "swiping", request: Just "/api/undo", status: Just 404 } ]

    it "names a request by its route, never with the ids in it" do
      routeOf "addtosession/abc?user=xyz" `shouldEqual` "/api/addtosession/:session"
      routeOf "places?q=thai" `shouldEqual` "/api/places"
      routeOf "decision" `shouldEqual` "/api/decision"
      routeOf "vibe/abc" `shouldEqual` "/api/vibe/:session"
      routeOf "newsession" `shouldEqual` "/api/newsession"
      contains (Pattern "xyz") (routeOf "addtosession/abc?user=xyz") `shouldEqual` false

    it "reports a failed search, but not a successful one" do
      snd (step (Active swiper (Swiping (restaurant "a"))) (Session ReloadFailed))
        `shouldEqual` [ reportShown (Active swiper (Swiping (restaurant "a"))) "/api/restaurants" "Couldn't search again with the new vibe" ]
      snd (step (Active swiper Fetching) (Session (Loaded { restaurants: [], othersLiked: [], vibe: [], craving: Nothing, ceiling: Nothing, radius: 5000.0, maxRadius: 50000.0, rev: Revision 0, more: false })))
        `shouldEqual` []
      snd (step (InLobby lobbyAt) (JoinSession (SessionId "s") "link")) `shouldEqual` [ CheckVibe (SessionId "s") ]

-- | A failed request, as the API reports it: the session is gone
failure :: String -> Failure
failure message = { message, request: "/api/undo", status: Just 404 }

gone :: Failure
gone = failure "Session not found"
