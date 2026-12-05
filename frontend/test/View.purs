-- | What each screen renders
module Test.View (spec) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import Flame.Renderer.String (render)
import Tender.Effects (Effect(..), toastSlide)
import Tender.Message (Message(..), SessionMessage(..))
import Tender.Model (DraftStatus(..), LobbySheet(..), Lookup(..), Model(..), Screen(..), Searching(..), Sheet(..), VibeNews(..), draftOf, loadingDraft)
import Tender.Types (RestaurantId(..), Revision(..), SessionId(..), UserId(..))
import Tender.Types (Status(..)) as Status
import Tender.View (view)
import Test.Fixtures (bare, blankPicker, decided, friend, kelowna, kelownaPlace, lobbyAt, matchedOn, me, nope, patio, veggie, restaurant, step, swiper, yes)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = do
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
      renders (Active swiper { wanted { vibe = [ patio ] } } (Swiping card)) "☀️ Patio</span><span class=\"rounded-lg bg-white/20 px-3 py-1 text-sm font-bold text-white backdrop-blur\">Pub</span></div>"
      renders (Active swiper { wanted { vibe = [ patio ] }, sheet = Just DetailsSheet } (Swiping card)) ">Cafe<"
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
      renders (Active swiper { presence { people = [ me, { you: false, status: Status.Swiping, swiped: 3, left: Just 12 } ] } } (Swiping (restaurant "a"))) ">F1<"
    it "offers to change the vibe from the session sheet, and shows the editor" do
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) "Change the vibe"
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) "Anything goes"
      let draft = (draftOf lobbyAt.vibe { chips = [ "patio" ], craving = Just "tacos", ceiling = Just 20, choices = [ patio, veggie ], ceilings = [ 20, 30 ] })
      -- A chosen chip is pressed and ticked; one not chosen is neither
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "<path d=\"M20 6 9 17l-5-5\" /></svg>☀️ Patio</button>"
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "aria-pressed=\"false\">🥦 Veggie</button>"
      -- One price at a time, as radio buttons, the chosen one ticked
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "<legend class=\"mb-2 font-display text-lg\">Price per person</legend>"
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "type=\"radio\" name=\"vibe-edit-price\" checked=\"checked\">"
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "<path d=\"M20 6 9 17l-5-5\" /></svg>Under $20</span>"
      -- Off until something changes
      renders (Active swiper { sheet = Just (VibeEditor draft) } (Swiping (restaurant "a"))) "disabled=\"disabled\" aria-busy=\"false\">"
      renders (Active swiper { sheet = Just (VibeEditor draft { craving = "sushi" }) } (Swiping (restaurant "a"))) "aria-busy=\"false\"><svg"
      renders (Active swiper { sheet = Just (VibeEditor (loadingDraft Nothing swiper.wanted)) } (Swiping (restaurant "a"))) "Getting the group&#39;s vibe…"
      renders (Active swiper { sheet = Just (VibeEditor draft { status = Saving }) } (Swiping (restaurant "a"))) "Changing…"
      renders (Active swiper { sheet = Just (VibeEditor draft { status = Refused "Too many changes" }) } (Swiping (restaurant "a"))) "Too many changes"

    it "offers a different vibe when nothing is left, first once the search can't go further" do
      -- Below searching further while that's possible
      renders (Active swiper NoneLeft) "Search further (up to 10 km)"
      renders (Active swiper NoneLeft) ">Change the vibe</button>"
      -- The main action once it can't
      renders (Active swiper { reach { radius = 50000.0 } } NoneLeft) "bg-brand-500 text-white shadow-pop hover:bg-brand-600\"><svg class=\"w-5 h-5\""

    it "says how many changes the group has left, and stops at none" do
      let editing left = Active swiper { sheet = Just (VibeEditor (draftOf lobbyAt.vibe) { craving = "sushi" }), changesLeft = left } (Swiping (restaurant "a"))
      renders (editing (Just 2)) "2 changes left this hour"
      renders (editing (Just 1)) "1 change left this hour"
      renders (editing (Just 0)) "The group has used this hour&#39;s changes. Try again later."
      renders (editing (Just 0)) "disabled=\"disabled\" aria-busy=\"false\">"
      rendersNot (editing Nothing) "left this hour"

    it "says when someone changed the vibe" do
      let wanted = { vibe: [ patio ], craving: Just "tacos", ceiling: Just 20, rev: Revision 1 }
      let
        after n = { places: n, afterThis: true }
        theyChanged rev fresh = Active swiper { vibeNews = Just (TheyChanged rev fresh), wanted = wanted } (Swiping (restaurant "a"))
      renders (theyChanged (Revision 1) (after 14)) "The vibe changed: Under $20 · ☀️ Patio · “tacos”. 14 new places fit it, after this card."
      renders (theyChanged (Revision 1) (after 1)) "1 new place fits it, after this card."
      -- Out of cards, the new ones start at once, so there's no "after"
      renders (theyChanged (Revision 1) { places: 3, afterThis: false }) "3 new places fit it.<"
      -- A change that brought nothing new says so, rather than promise cards
      renders (theyChanged (Revision 1) (after 0)) "You&#39;ve seen every place that fits it."
      renders (Active swiper { vibeNews = Just (TheyChanged (Revision 0) (after 2)) } (Swiping (restaurant "a"))) "The vibe changed: anything goes."
      -- Floating over the cards, so the card doesn't move
      renders (theyChanged (Revision 0) (after 2)) "fixed inset-x-4 z-10"
      -- The person who changed it can undo it
      renders (Active swiper { vibeNews = Just (YouChanged (Revision 1) swiper.wanted (after 2)), wanted = wanted } (Swiping (restaurant "a"))) "You changed the vibe: Under $20"
      renders (Active swiper { vibeNews = Just (YouChanged (Revision 1) swiper.wanted (after 2)), wanted = wanted } (Swiping (restaurant "a"))) "aria-label=\"Undo the change to the vibe\">Undo</button>"
      rendersNot (theyChanged (Revision 1) (after 2)) "aria-label=\"Undo the change to the vibe\">Undo</button>"

    it "shows one notice at a time, unsent swipes before the location warning" do
      renders (Active swiper { loc = Nothing, outbox { unsent = [ { id: RestaurantId "a", liked: true } ] } } (Swiping (restaurant "b"))) "Your swipes are saved"
      rendersNot (Active swiper { loc = Nothing, outbox { unsent = [ { id: RestaurantId "a", liked: true } ] } } (Swiping (restaurant "b"))) "get your location"
    it "shows the craving with the vibe in the session sheet" do
      renders (Active swiper { sheet = Just SessionSheet, wanted { vibe = [ patio ], craving = Just "ramen" } } (Swiping (restaurant "a"))) ">“ramen”<"
    it "offers the invite and a new session in the session sheet" do
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) "Show QR code"
      renders (Active swiper { sheet = Just (InviteCode "https://example.com/s") } (Swiping (restaurant "a"))) "QR code to join this session"
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) ">Share invite<"
      renders (Active swiper { sheet = Just SessionSheet, copied = true } (Swiping (restaurant "a"))) ">Link copied!<"
      renders (Active swiper { sheet = Just SessionSheet } (Swiping (restaurant "a"))) ">Start a new session<"
    it "slides the toast away after a while or when dismissed, unless a newer one replaced it" do
      let shown id = Just { match: restaurant id, leaving: false }
      step (Active swiper { toast = shown "a" } (Swiping (restaurant "b"))) (Session (HideToast (RestaurantId "a")))
        `shouldEqual` Tuple (Active swiper { toast = Just { match: restaurant "a", leaving: true } } (Swiping (restaurant "b"))) [ After toastSlide (Session (ToastGone (RestaurantId "a"))) ]
      step (Active swiper { toast = Just { match: restaurant "a", leaving: true } } (Swiping (restaurant "b"))) (Session (ToastGone (RestaurantId "a")))
        `shouldEqual` Tuple (Active swiper (Swiping (restaurant "b"))) []
      step (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) (Session (HideToast (RestaurantId "a")))
        `shouldEqual` Tuple (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) []
      step (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) (Session (ToastGone (RestaurantId "a")))
        `shouldEqual` Tuple (Active swiper { toast = shown "z" } (Swiping (restaurant "b"))) []
    it "keeps the toast up through the next swipe" do
      let shown id = Just { match: restaurant id, leaving: false }
      step (Active swiper { toast = shown "z", upcoming = [ restaurant "c" ] } (Swiping (restaurant "b"))) (decided "b" false [])
        `shouldEqual` Tuple (Active swiper { toast = shown "z", history = [ nope "b" ] } (Swiping (restaurant "c"))) []
    it "offers undo beside Nope and Like, saying what it takes back" do
      renders (Active swiper (Swiping (restaurant "b"))) "disabled=\"disabled\" aria-label=\"Nothing to undo\""
      renders (Active swiper { history = [ nope "a" ] } (Swiping (restaurant "b"))) "aria-label=\"Undo nope on a\""
      renders (Active swiper { history = [ yes "a" ] } (Swiping (restaurant "b"))) "aria-label=\"Undo like on a\""
      renders (Active swiper { history = [ matchedOn "a" ] } (Swiping (restaurant "b"))) "disabled=\"disabled\" aria-label=\"Can&#39;t undo a match on a\""
    it "offers undo when out of restaurants" do
      renders (Active swiper { history = [ nope "a" ] } NoneLeft) "aria-label=\"Undo last swipe\""
      rendersNot (Active swiper NoneLeft) "Undo last swipe"
      -- Beside the vibe, in the same row, rather than another button below
      renders (Active swiper { history = [ nope "a" ] } NoneLeft) "Change the vibe</button><button class=\"inline-flex w-14"
    it "waits for more nearby before saying they've run out, and only then offers to go further" do
      rendersNot (Active swiper { searching = Just GettingMore, reach { more = true } } NoneLeft) "That&#39;s everything nearby"
      renders (Active swiper { searching = Just GettingMore, reach { more = true } } NoneLeft) "Loading"
      rendersNot (Active swiper { reach { more = true } } NoneLeft) "Search further"
      renders (Active swiper NoneLeft) "Search further"
    it "keeps undo in place, busy, while it's on its way when out of restaurants" do
      let undoing = Active swiper { history = [ nope "a" ], outbox { waiting = true } } NoneLeft
      renders undoing "disabled=\"disabled\" title=\"Bringing back\""
      renders undoing "aria-busy=\"true\""
      renders undoing "motion-safe:animate-spin"
      rendersNot (Active swiper { history = [ nope "a" ], outbox { unsent = [ { id: RestaurantId "b", liked: false } ] } } NoneLeft) "Undo last swipe"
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
      renders (Active swiper { presence { people = [ { you: true, status: Status.Swiping, swiped: 5, left: Just 0 }, { you: false, status: Status.Swiping, swiped: 3, left: Just 12 }, { you: false, status: Status.Done, swiped: 9, left: Just 0 } ] } } NoneLeft) "Waiting on Friend 1 (12 left)"
    it "tells people their swipes are waiting while some are unsent" do
      renders (Active swiper { outbox { unsent = [ { id: RestaurantId "a", liked: true } ] } } (Swiping (restaurant "b"))) "Your swipes are saved"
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
      renders (InLobby lobbyAt { vibe { craving = Just "ramen" }, vibeBox = Just "tac" }) "value=\"tac\""
    it "filters the suggestions by what's typed while the box is open" do
      renders (InLobby lobbyAt { vibeBox = Just "veg" }) ">🥦 Veggie</button>"
      rendersNot (InLobby lobbyAt { vibeBox = Just "veg" }) ">☀️ Patio</button>"
      renders (InLobby lobbyAt { vibeBox = Just "veg" }) ">Done<"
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
      renders (Active swiper { sheet = Just SessionSheet, wanted { ceiling = Just 30 } } (Swiping (restaurant "a"))) ">Under $30<"
      renders (Active swiper { wanted { ceiling = Just 30 } } NoneLeft) "You&#39;ve seen every place that fits</h1><p class=\"font-bold\">Under $30</p>"
      renders (Active swiper { wanted { ceiling = Just 30, vibe = [ patio ] } } NoneLeft) "Under $30 · ☀️ Patio"
      -- Without a vibe, it's the places nearby that have run out
      renders (Active swiper NoneLeft) "That&#39;s everything nearby"
      rendersNot (Active swiper NoneLeft) "every place that fits"
    it "shows the QR code full screen when tapped" do
      renders (InLobby lobbyAt { sheet = Just BigQR }) "Tap to close"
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
        shown = Active swiper { wanted { vibe = chips } } (Swiping (restaurant "a"))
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
      renders (Active swiper { reach { radius = 40000.0 } } NoneLeft) "Search further (up to 50 km)"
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
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace }, sheet = Just (PlacePicker blankPicker) }) ">Use our locations<"
      rendersNot (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) "Use our locations"
      rendersNot (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker) }) ">Cancel<"
      renders (InLobby lobbyAt { vibe { locked = true } }) "· Locked in"
      rendersNot (InLobby lobbyAt { vibe { locked = true } }) "Somewhere else?"
      renders (InLobby lobbyAt { vibe { place = Just kelownaPlace }, placeChanged = true }) "Someone set the place to Kelowna"
      renders (InLobby lobbyAt { placeChanged = true }) "Someone switched back to your own locations"
      renders (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Results [ kelowna ] }) }) "Where are you eating?"
      renders (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Results [ kelowna ] }) }) "Kelowna, BC, Canada"
      renders (InLobby lobbyAt { sheet = Just (PlacePicker blankPicker { lookup = Results [] }) }) "Nothing matched"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, friend, { you: false, status: Status.Away, swiped: 0, left: Nothing } ] } } NoneLeft) "2 here · 1 done"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, { you: false, status: Status.Away, swiped: 0, left: Nothing } ] } } NoneLeft) "border-dashed"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, friend ] } } NoneLeft) ">You<"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, friend ] } } NoneLeft) ">Friend 1<"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, friend ] } } NoneLeft) ">12 left<"
      renders (Active swiper { sheet = Just SessionSheet, presence { people = [ me, friend ] } } NoneLeft) "width: 20%"
      renders (Active swiper { loc = Nothing } (Swiping (restaurant "a"))) "Showing places near where your group started"
      renders (Active swiper NoneLeft) "Start a new session<"
