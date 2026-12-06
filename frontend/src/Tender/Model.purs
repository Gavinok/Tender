-- | What the app knows: the model, the state of each screen, and small pure
-- | functions on them. `Tender.App` changes it in response to messages.
module Tender.Model
  ( Model(..)
  , Screen(..)
  , Sheet(..)
  , Draft
  , DraftStatus(..)
  , draftOf
  , loadingDraft
  , changed
  , editable
  , cravingField
  , Lobby
  , LobbySheet(..)
  , NoLocation
  , Picker
  , Lookup(..)
  , looking
  , shownResults
  , Swiper
  , Reach
  , Searching(..)
  , OwnChange
  , reloading
  , VibeNews(..)
  , Fresh
  , newsRev
  , Outbox
  , Presence
  , Wanted
  , Swipe
  , Toast
  , Decision
  , newLobby
  , newSwiper
  , newPicker
  , screenName
  , canUndo
  , undoable
  , remember
  , markMatched
  , newMatches
  , likedFirst
  , sheetOpen
  , toggle
  , withoutDetails
  , tidy
  , unsaved
  , pickerOf
  , withPicker
  , toPlace
  , locOf
  ) where

import Prelude

import Data.Array (cons, elem, filter, head, notElem, null, take, uncons)
import Data.Foldable (all)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Show.Generic (genericShow)
import Data.String (trim)
import Tender.Types (ErrorMessage, Found, Loc, Person, Place, Restaurant, RestaurantId, Revision(..), SessionId, Url, UserId)
import Tender.Vibe (Chip, Vibe)

-- | What we know once the user has joined a session
type Swiper =
  { session :: SessionId
  , user :: UserId
  -- | Nothing when the browser couldn't find the user, who then gets the
  -- | session's location
  , loc :: Maybe Loc
  , wanted :: Wanted
  -- | How many more times the group can change the vibe this hour, once a
  -- | heartbeat has said
  , changesLeft :: Maybe Int
  , reach :: Reach
  -- The cards
  -- | Restaurants still to show, fetched once when swiping starts
  , upcoming :: Array Restaurant
  -- | Which of the current card's photos is showing
  , photo :: Int
  -- | Restaurants someone else in the session liked, shown first and badged
  , othersLiked :: Array RestaurantId
  -- | The swipe just taken back, whose card flies back in from its side
  , returned :: Maybe Swipe
  -- | A search on its way while swiping, if any
  , searching :: Maybe Searching
  -- What this person decided
  -- | Restaurants this person liked, newest first, to show when one becomes a match
  , liked :: Array Restaurant
  , matches :: Array Restaurant
  -- | The last few swipes, newest first, to take back
  , history :: Array Swipe
  , outbox :: Outbox
  , presence :: Presence
  -- What's shown over the cards
  -- | The sheet over the cards, if one is open
  , sheet :: Maybe Sheet
  -- | A match after the first, mentioned over the cards until the next swipe
  , toast :: Maybe Toast
  -- | Show that the invite link was just copied
  , copied :: Boolean
  -- | Whether they closed the warning that their location wasn't found
  , warningDismissed :: Boolean
  -- | News that the vibe just changed, shown over the cards for a few seconds
  , vibeNews :: Maybe VibeNews
  }

-- | The sheets that slide up over the cards, one at a time
data Sheet
  -- | The list of matches
  = MatchesSheet
  -- | Who's here, the vibe and the invite
  | SessionSheet
  -- | Everything about the card in front
  | DetailsSheet
  -- | Changing the vibe for the whole group
  | VibeEditor Draft
  -- | The invite link's QR code full screen, for scanning across a table.
  -- | Closing it goes back to the session sheet it was opened from.
  | InviteCode Url

derive instance Eq Sheet
derive instance Generic Sheet _
-- | Written out in full, as a sheet can hold the sheet to go back to
instance Show Sheet where
  show sheet = genericShow sheet

-- | The vibe being changed while swiping, with the chips and prices on
-- | offer, and the vibe it started from, so a change can be told apart
-- | from none
type Draft =
  { chips :: Array String
  , craving :: String
  , ceiling :: Maybe Int
  , choices :: Array Chip
  , ceilings :: Array Int
  , was :: { chips :: Array String, craving :: Maybe String, ceiling :: Maybe Int }
  , status :: DraftStatus
  -- | Where cancelling goes back to: the session sheet, or the cards
  , returnTo :: Maybe Sheet
  }

data DraftStatus
  -- | Fetching the group's vibe and what's on offer
  = Opening
  | CouldNotOpen ErrorMessage
  | Editing
  | Saving
  -- | The change didn't go through, with why, e.g. too many changes lately
  | Refused ErrorMessage

derive instance Eq DraftStatus
derive instance Generic DraftStatus _
instance Show DraftStatus where
  show = genericShow

-- | A draft of the group's vibe as it is now
draftOf :: Vibe -> Draft
draftOf v =
  { chips: v.chips
  , craving: fromMaybe "" v.craving
  , ceiling: v.ceiling
  , choices: v.choices
  , ceilings: v.ceilings
  , was: { chips: v.chips, craving: v.craving, ceiling: v.ceiling }
  , status: Editing
  , returnTo: Nothing
  }

-- | The editor as it opens, from the vibe the cards came with, while the
-- | group's vibe and what's on offer load
loadingDraft :: Maybe Sheet -> Wanted -> Draft
loadingDraft returnTo w =
  (draftOf { chips: map _.id w.vibe, choices: [], locked: true, place: Nothing, craving: w.craving, ceiling: w.ceiling, ceilings: [] }) { status = Opening, returnTo = returnTo }

-- | Whether the draft differs from the vibe it started from, chips in any order
changed :: Draft -> Boolean
changed d =
  not (all (_ `elem` d.was.chips) d.chips && all (_ `elem` d.chips) d.was.chips)
    || tidy d.craving /= d.was.craving
    || d.ceiling /= d.was.ceiling

-- | The id of the vibe editor's craving field, to take the cursor out of
cravingField :: String
cravingField = "vibe-edit-craving"

-- | Whether the draft can be edited: not while it loads or saves
editable :: Draft -> Boolean
editable d = case d.status of
  Editing -> true
  Refused _ -> true
  _ -> false

-- | Open the sheet, or close it if it's the one open
toggle :: ∀ a. Eq a => a -> Maybe a -> Maybe a
toggle sheet open = if open == Just sheet then Nothing else Just sheet

-- | The details belong to the card in front, so they close when it changes
withoutDetails :: Maybe Sheet -> Maybe Sheet
withoutDetails open = if open == Just DetailsSheet then Nothing else open

-- | How far the session searches, in metres, and how far it can go, and
-- | whether there are more places to fetch before going further
type Reach = { radius :: Number, maxRadius :: Number, more :: Boolean }

-- | What's on its way to the server. While a swipe or an undo is
-- | `waiting`, or swipes are `unsent` (oldest first, sent again in the
-- | background), undo waits: it could otherwise overtake the swipe it takes
-- | back.
type Outbox = { unsent :: Array Decision, waiting :: Boolean }

-- | Everyone in the session as of the last heartbeat, and the seconds until
-- | the next, as the backend last said
type Presence = { people :: Array Person, heartbeatIn :: Int }

-- | What the group asked for, as the last search used it: the vibe chips,
-- | the craving typed, and the most a meal can cost a person in dollars.
-- | `rev` counts changes made while swiping; a newer one means search again.
type Wanted = { vibe :: Array Chip, craving :: Maybe String, ceiling :: Maybe Int, rev :: Revision }

-- | The searches that run while swiping
data Searching
  -- | For the ring past how far the session reaches
  = Widening
  -- | For more at the same radius, as the cards run low
  | GettingMore
  -- | With the vibe someone changed, and if it was this person, what they
  -- | changed it from
  | Reloading (Maybe OwnChange)

-- | A change this person made: the revision it made, and the vibe before
-- | it, to undo it
type OwnChange = { rev :: Revision, before :: Wanted }

-- | Whether a search with a changed vibe is on its way
reloading :: Maybe Searching -> Boolean
reloading = case _ of
  Just (Reloading _) -> true
  _ -> false

-- | News about the vibe over the cards, each with the revision it's about,
-- | so news of an earlier change can't clear a later one's
data VibeNews
  -- | Someone in the group changed it
  = TheyChanged Revision Fresh
  -- | This person changed it, with the vibe before, to undo
  | YouChanged Revision Wanted Fresh
  -- | Undoing it was refused, with why
  | UndoRefused Revision ErrorMessage

derive instance Eq VibeNews
derive instance Generic VibeNews _
instance Show VibeNews where
  show = genericShow

-- | What a change brought this person: how many places they haven't
-- | decided on fit it, and whether those come after the card in front.
-- | Each person's differs, as their own decisions are left out.
type Fresh = { places :: Int, afterThis :: Boolean }

newsRev :: VibeNews -> Revision
newsRev = case _ of
  TheyChanged rev _ -> rev
  YouChanged rev _ _ -> rev
  UndoRefused rev _ -> rev

derive instance Eq Searching
derive instance Generic Searching _
instance Show Searching where
  show = genericShow

-- | A swipe that can be taken back, unless it made a match
type Swipe = { restaurant :: Restaurant, liked :: Boolean, matched :: Boolean }

-- | How many swipes can be taken back in a row
undoDepth :: Int
undoDepth = 5

-- | A match mentioned over the cards. `leaving` while it slides away.
type Toast = { match :: Restaurant, leaving :: Boolean }

-- | A swipe
type Decision = { id :: RestaurantId, liked :: Boolean }

-- | What a user who has joined a session is looking at
data Screen
  = Fetching
  | Swiping Restaurant
  | Matched Restaurant
  | NoneLeft

derive instance Eq Screen
derive instance Generic Screen _
instance Show Screen where
  show = genericShow

type Lobby =
  { session :: SessionId
  , link :: Url
  -- | Show that the link was just copied
  , copied :: Boolean
  , vibe :: Vibe
  -- | What covers the lobby, if anything
  , sheet :: Maybe LobbySheet
  -- | Someone else just changed where the group is eating, so it's pointed out
  , placeChanged :: Boolean
  -- | The craving as it's typed while the vibe box is open, which shows the
  -- | chips as suggestions. Saved on Enter, Done or leaving the box.
  , vibeBox :: Maybe String
  }

-- | What covers the lobby: one at a time, as each covers the other's button
data LobbySheet
  -- | The QR code full screen, for scanning across a table
  = BigQR
  -- | Choosing where the group is eating
  | PlacePicker Picker

derive instance Eq LobbySheet
derive instance Generic LobbySheet _
instance Show LobbySheet where
  show = genericShow

-- | Looking up where the group is eating
type Picker = { query :: String, lookup :: Lookup }

-- | Where the lookup is
data Lookup
  = NotLooked
  -- | Waiting for the places, with the last ones still shown
  | Looking (Maybe (Array Found))
  | Results (Array Found)
  | LookupFailed ErrorMessage

derive instance Eq Lookup
derive instance Generic Lookup _
instance Show Lookup where
  show = genericShow

-- | Whether a lookup is on its way
looking :: Lookup -> Boolean
looking = case _ of
  Looking _ -> true
  _ -> false

-- | The places to show: the last ones found, also while looking again
shownResults :: Lookup -> Maybe (Array Found)
shownResults = case _ of
  Looking last -> last
  Results found -> Just found
  _ -> Nothing

-- | Joined, with why there's no location and the place lookup if it's open
type NoLocation = { session :: SessionId, user :: UserId, message :: ErrorMessage, picker :: Maybe Picker }

-- | The model represents the state of the app
data Model
  = Loading
  -- | Waiting to start, with the link others can use to join
  | InLobby Lobby
  | Active Swiper Screen
  | ServerError ErrorMessage
  -- | Joined, but there's no location to search from: the user's couldn't be
  -- | found and nobody else in the session has one yet
  | NeedLocation NoLocation

derive instance Eq Model
derive instance Generic Model _
instance Show Model where
  show = genericShow

-- | Which screen the model is on, as error reports name it
screenName :: Model -> String
screenName = case _ of
  Loading -> "loading"
  InLobby _ -> "lobby"
  ServerError _ -> "server-error"
  NeedLocation _ -> "need-location"
  Active _ Fetching -> "fetching"
  Active _ (Swiping _) -> "swiping"
  Active _ (Matched _) -> "matched"
  Active _ NoneLeft -> "none-left"

-- | Whether the newest swipe can be taken back now: nothing is on its way to
-- | the server or waiting to be sent, it didn't make a match, and a card or
-- | the out-of-restaurants screen is showing
canUndo :: Swiper -> Screen -> Boolean
canUndo swiper screen = not swiper.outbox.waiting && undoable swiper && showing
  where
  showing = case screen of
    Swiping _ -> true
    NoneLeft -> true
    _ -> false

-- | Whether the newest swipe can be taken back once nothing is on its way:
-- | it didn't make a match and no swipes are waiting to be sent
undoable :: Swiper -> Boolean
undoable swiper = null swiper.outbox.unsent && maybe false (not <<< _.matched) (head swiper.history)

-- | Add a swipe to the ones that can be taken back, keeping the last few
remember :: Swipe -> Array Swipe -> Array Swipe
remember swipe history = take undoDepth (cons swipe history)

-- | The newest swipe made a match after all
markMatched :: Array Swipe -> Array Swipe
markMatched history = case uncons history of
  Just { head: newest, tail } -> cons newest { matched = true } tail
  Nothing -> history

-- | A typed craving, or Nothing for blank
tidy :: String -> Maybe String
tidy typed = if trim typed == "" then Nothing else Just (trim typed)

-- | What is typed in the vibe box, if it differs from the saved craving
unsaved :: Lobby -> Maybe String
unsaved lobby = case lobby.vibeBox of
  Just typed | tidy typed /= lobby.vibe.craving -> Just typed
  _ -> Nothing

-- | Whether a sheet is covering the cards
sheetOpen :: Swiper -> Boolean
sheetOpen swiper = isJust swiper.sheet

newPicker :: Picker
newPicker = { query: "", lookup: NotLooked }

pickerOf :: Model -> Maybe Picker
pickerOf = case _ of
  InLobby { sheet: Just (PlacePicker p) } -> Just p
  NeedLocation n -> n.picker
  _ -> Nothing

-- | Change the open picker, wherever it is
withPicker :: Model -> (Maybe Picker -> Maybe Picker) -> Model
withPicker model f = case model of
  InLobby lobby -> InLobby lobby
    { sheet = case lobby.sheet of
        Just (PlacePicker p) -> PlacePicker <$> f (Just p)
        other -> maybe other (Just <<< PlacePicker) (f Nothing)
    }
  NeedLocation n -> NeedLocation n { picker = f n.picker }
  _ -> model

toPlace :: Found -> Place
toPlace f = { name: f.name, latitude: f.latitude, longitude: f.longitude }

locOf :: Place -> Loc
locOf p = { latitude: p.latitude, longitude: p.longitude }

-- | Restaurants the user liked that are in the matches and weren't before,
-- | newest first, with them added to the user's matches
newMatches :: Array RestaurantId -> Swiper -> { new :: Array Restaurant, swiper :: Swiper }
newMatches ids swiper =
  let
    new = filter (\l -> elem l.id ids && notElem l.id (_.id <$> swiper.matches)) swiper.liked
  in
    { new, swiper: swiper { matches = new <> swiper.matches } }

-- | Restaurants someone else liked first, otherwise keeping the order
likedFirst :: Array RestaurantId -> Array Restaurant -> Array Restaurant
likedFirst ids rs = filter liked rs <> filter (not <<< liked) rs
  where
  liked r = elem r.id ids

-- | The lobby as it opens, before the first check brings the session's vibe
newLobby :: SessionId -> Url -> Lobby
newLobby session link =
  { session
  , link
  , copied: false
  , vibe: { chips: [], choices: [], locked: false, place: Nothing, craving: Nothing, ceiling: Nothing, ceilings: [] }
  , sheet: Nothing
  , placeChanged: false
  , vibeBox: Nothing
  }

-- | Just joined, before the first search says what there is to swipe on
newSwiper :: SessionId -> UserId -> Maybe Loc -> Swiper
newSwiper session user loc =
  { session
  , user
  , loc
  , wanted: { vibe: [], craving: Nothing, ceiling: Nothing, rev: Revision 0 }
  , changesLeft: Nothing
  , reach: { radius: 0.0, maxRadius: 0.0, more: false }
  , searching: Nothing
  , upcoming: []
  , photo: 0
  , othersLiked: []
  , returned: Nothing
  , liked: []
  , matches: []
  , history: []
  , outbox: { unsent: [], waiting: false }
  , presence: { people: [], heartbeatIn: 10 }
  , sheet: Nothing
  , toast: Nothing
  , copied: false
  , warningDismissed: false
  , vibeNews: Nothing
  }
