module Main (main) where

import Prelude

import Effect (Effect)
import Flame as F
import Flame.Subscription.Document as FSD
import Flame.Subscription.Window as FSW
import Tender.App (init, update)
import Tender.Browser (keyOf)
import Tender.Dialog (watch)
import Tender.Message (Message(..), SessionMessage(..))
import Tender.Report (reportUncaught)
import Tender.Swipe (listen, onSwipe)
import Tender.View (view)
import Web.DOM.ParentNode (QuerySelector(..))

-- | Mount the application on the given selector
main :: Effect Unit
main = do
  reportUncaught
  listen
  watch
  F.mount_ (QuerySelector "body")
    { model: init
    , subscribe: [ FSW.onLoad DetermineSession, FSD.onKeydown' (KeyPressed <<< keyOf) ] <> onSwipe { like: Session Like, nope: Session Dislike, previous: Session PreviousPhoto, next: Session NextPhoto }
    , update
    , view
    }
