-- | Telling the server about errors, see Report.js
module Tender.Report
  ( commit
  , sendReport
  , reportUncaught
  ) where

import Prelude

import Effect (Effect)

-- | The commit this app was built from, or "dev"
foreign import commit :: String

-- | Post a report (as JSON) to /api/client-error and forget it, unless it's
-- | the one sent just before
foreign import sendReport :: String -> Effect Unit

-- | Report uncaught JavaScript errors and unhandled rejections. Call once on startup.
foreign import reportUncaught :: Effect Unit
