-- | A session once swiping has started: the deck, swipes and undo, matches,
-- | who's here, and the sheets over the cards
module Tender.App.Session
  ( inSession
  ) where

import Prelude

import Data.Monoid (guard)

import Data.Array (cons, drop, elem, filter, head, length, null, snoc, uncons)
import Data.Either (either)
import Data.Maybe (Maybe(..), maybe)
import Effect.Class (liftEffect)
import Data.Tuple.Nested ((/\))
import Tender.Api (decide, getRestaurants, heartbeat, undo)
import Tender.Swipe (flyOut)
import Tender.Swipe as Swipe
import Tender.Browser (shareLink, tabHidden, vibrate)
import Tender.Types (Restaurant)
import Tender.Effects (Updated, after, copiedFor, orFail, perform, retryLater, seconds, shareInvite, swipeFailed, toastFor, toastSlide)
import Tender.Message (Message(..))
import Tender.Model (Model(..), Screen(..), Sheet(..), Swiper, canUndo, likedFirst, markMatched, newMatches, remember, toggle, withoutDetails)

-- | Fly the card in front off to its side and send the decision on it
swipeCard :: Swiper -> Restaurant -> Boolean -> Updated
swipeCard swiper r liked =
  let
    decision = { id: r.id, liked }
  in
    Active swiper { waiting = true } (Swiping r) /\
      [ do
          liftEffect $ flyOut (if liked then Swipe.Right else Swipe.Left)
          decide swiper.user r.id liked <#> Just <<< either (swipeFailed decision) (Decided decision)
      ]

-- | Show the next restaurant, or say there are none left
advance :: Swiper -> Updated
advance swiper = case uncons swiper.upcoming of
  Nothing -> Active swiper { returned = Nothing } NoneLeft /\ []
  Just { head, tail } -> Active swiper { upcoming = tail, photo = 0, sheet = withoutDetails swiper.sheet, returned = Nothing } (Swiping head) /\ []

-- | Mention a match over whatever screen follows
withToast :: Restaurant -> Updated -> Model
withToast m (shown /\ _) = case shown of
  Active s screen -> Active s { toast = Just { match: m, leaving: false } } screen
  other -> other

-- | Swiping, or between cards
inSession :: Swiper -> Screen -> Message -> Updated
inSession swiper screen = case screen, _ of
  -- Inviting more people from the session sheet once swiping
  _, ShareInvite -> Active swiper screen /\ [ shareInvite (liftEffect (shareLink swiper.session)) ]
  _, LinkCopied ->
    Active swiper { copied = true } screen /\ [ after copiedFor HideCopied ]
  _, HideCopied -> Active swiper { copied = false } screen /\ []
  Fetching, Loaded found ->
    advance swiper
      { upcoming = likedFirst found.othersLiked found.restaurants
      , othersLiked = found.othersLiked
      , vibe = found.vibe
      , craving = found.craving
      , ceiling = found.ceiling
      , radius = found.radius
      , maxRadius = found.maxRadius
      }
  _, Widened found ->
    let
      grown = swiper
        { upcoming = swiper.upcoming <> likedFirst found.othersLiked found.restaurants
        , othersLiked = found.othersLiked <> swiper.othersLiked
        , radius = found.radius
        , maxRadius = found.maxRadius
        , widening = false
        }
    in
      case screen of
        NoneLeft -> advance grown
        _ -> Active grown screen /\ []
  (Swiping r), SearchFurther | swiper.radius < swiper.maxRadius && not swiper.widening ->
    Active swiper { widening = true } (Swiping r) /\ [ Just <<< orFail Widened <$> getRestaurants swiper.user swiper.loc (Just swiper.radius) ]
  NoneLeft, SearchFurther | swiper.radius < swiper.maxRadius ->
    Active swiper Fetching /\ [ Just <<< orFail Loaded <$> getRestaurants swiper.user swiper.loc (Just swiper.radius) ]
  (Swiping r), Like -> swipeCard swiper r true
  (Swiping r), Dislike -> swipeCard swiper r false
  -- Ignored if it's late and the card has already gone, so a doubled response can't skip one
  (Swiping r), Decided d answer | r.id == d.id ->
    let
      liked = if d.liked then cons r swiper.liked else swiper.liked
      swipe = { restaurant: r, liked: d.liked, matched: d.liked && elem r.id answer.matches }
      { new, swiper: next } = newMatches answer.matches swiper { upcoming = likedFirst answer.othersLiked swiper.upcoming, othersLiked = answer.othersLiked, liked = liked, people = answer.people, history = remember swipe swiper.history, waiting = false }
    in
      -- Celebrate the first match, newest first; later ones get a toast so
      -- swiping isn't interrupted. Any others are in the list of matches.
      case head new of
        Just m
          | null swiper.matches -> Active next (Matched m) /\ [ perform vibrate ]
          | otherwise -> withToast m (advance next) /\ [ perform vibrate, after toastFor (HideToast m.id) ]
        Nothing -> advance next
  -- Late, but who's here and how far along is still news
  _, Decided _ answer -> Active swiper { people = answer.people, waiting = false } screen /\ []
  -- The card has already flown off, so carry on with the next and keep trying
  -- quietly. Only a vanished session is worth stopping for.
  _, NotSent d ->
    let
      queued = swiper { unsent = snoc swiper.unsent d, waiting = false }
      retry = guard (null swiper.unsent) [ retryLater ]
    in
      case screen of
        Swiping r | r.id == d.id ->
          let
            next = queued { liked = if d.liked then cons r queued.liked else queued.liked, history = remember { restaurant: r, liked: d.liked, matched: false } queued.history }
            shown /\ effects = advance next
          in
            shown /\ (effects <> retry)
        _ -> Active queued screen /\ retry
  _, RetryUnsent -> case head swiper.unsent of
    Nothing -> Active swiper screen /\ []
    Just d -> Active swiper screen /\
      [ decide swiper.user d.id d.liked >>= either (const retryLater) (const (pure (Just Resent))) ]
  _, Resent ->
    Active swiper { unsent = drop 1 swiper.unsent } screen /\ if length swiper.unsent > 1 then [ pure (Just RetryUnsent) ] else []
  (Swiping r), NextPhoto ->
    Active swiper { photo = min (swiper.photo + 1) (max 0 (length r.photos - 1)) } (Swiping r) /\ []
  (Swiping r), ToggleDetails ->
    Active swiper { sheet = toggle DetailsSheet swiper.sheet } (Swiping r) /\ []
  (Swiping r), PreviousPhoto ->
    Active swiper { photo = max 0 (swiper.photo - 1) } (Swiping r) /\ []
  -- Taking back the newest swipe. Not optimistic: the card comes back once
  -- the server has forgotten the decision.
  _, Undo | canUndo swiper screen -> case head swiper.history of
    Just swipe -> Active swiper { waiting = true } screen /\
      [ undo swiper.user swipe.restaurant.id <#> Just <<< Undid swipe <<< either (const Nothing) Just ]
    Nothing -> Active swiper screen /\ []
  -- Taken back: the card in front goes back on the pile, and the swiped one
  -- comes back from the side it left
  _, Undid swipe (Just r) | r.undone ->
    let
      pile = case screen of
        Swiping current -> cons current swiper.upcoming
        _ -> swiper.upcoming
    in
      Active
        swiper
          { upcoming = pile
          , history = drop 1 swiper.history
          , liked = filter (\l -> l.id /= swipe.restaurant.id) swiper.liked
          , othersLiked = r.othersLiked
          , people = r.people
          , waiting = false
          , returned = Just swipe
          , photo = 0
          , sheet = withoutDetails swiper.sheet
          }
        (Swiping swipe.restaurant)
        /\ []
  -- It made a match after all, since someone else liked it meanwhile: it
  -- stays, and the match is news
  _, Undid _ (Just r) ->
    let
      { new, swiper: next } = newMatches r.matches swiper { history = markMatched swiper.history, people = r.people, othersLiked = r.othersLiked, waiting = false }
    in
      case head new of
        Just m -> Active next { toast = Just { match: m, leaving: false } } screen /\ [ perform vibrate, after toastFor (HideToast m.id) ]
        Nothing -> Active next screen /\ []
  _, Undid _ Nothing -> Active swiper { waiting = false } screen /\ []
  (Matched _), Continue -> advance swiper
  -- One loop for the whole session, started with it. Skipped while the page
  -- is hidden, so a phone in a pocket shows as away; a failed heartbeat just
  -- waits for the next.
  _, Heartbeat -> Active swiper screen /\
    [ do
        hidden <- liftEffect tabHidden
        if hidden then after (seconds swiper.heartbeatIn) Heartbeat
        else Just <<< HeardBack <<< either (const Nothing) Just <$> heartbeat swiper.user
    ]
  -- Out of cards, new matches are celebrated here; while swiping, each
  -- decision brings them instead
  _, HeardBack heard ->
    let
      -- The backend says when to come back; after a failure, the last it said
      withPeople = maybe swiper (\h -> swiper { people = h.people, heartbeatIn = h.next }) heard
      { new, swiper: next } = case screen, heard of
        NoneLeft, Just h -> newMatches h.matches withPeople
        _, _ -> { new: [], swiper: withPeople }
      again = after (seconds next.heartbeatIn) Heartbeat
    in
      case head new of
        Just m -> Active next (Matched m) /\ [ perform vibrate, again ]
        Nothing -> Active next screen /\ [ again ]
  -- Slides away first, then goes; a newer toast is left alone
  _, HideToast id | map (\t -> t.match.id) swiper.toast == Just id ->
    Active swiper { toast = map _ { leaving = true } swiper.toast } screen /\ [ after toastSlide (ToastGone id) ]
  _, ToastGone id | map (\t -> t.match.id) swiper.toast == Just id ->
    Active swiper { toast = Nothing } screen /\ []
  _, ToggleSession ->
    Active swiper { sheet = toggle SessionSheet swiper.sheet } screen /\ []
  _, DismissWarning ->
    Active swiper { warningDismissed = true } screen /\ []
  _, ToggleMatches ->
    Active swiper { sheet = toggle MatchesSheet swiper.sheet } screen /\ []
  _, _ -> Active swiper screen /\ []
