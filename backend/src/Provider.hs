-- | A source of restaurants, and trying several in order
module Provider (Provider (..), Searched (..), onePage, searchWithFallback) where

import Data.Text (Text)
import Data.Text qualified as T
import Fetch (FetchError, describeFetchError)
import Restaurant (Restaurant (..), metres, roughly)
import Vibe (More, Search (..))

data Provider = Provider
    { providerName :: Text
    , searchNear :: Search -> IO (Either FetchError Searched)
    -- ^ Sources that can't use the vibe search by location alone
    }

-- | What a source found, and how many more pages than one it fetched to find it
data Searched = Searched
    { searchedPlaces :: [Restaurant]
    , morePages :: Int
    -- ^ Each is another paid call, so it's counted against the limits
    , searchedMore :: Maybe More
    -- ^ Where to carry on from for more at the same radius, if there are more
    }
    deriving stock (Eq, Show)

-- | Results from a source that answers in one page, with no more after it
onePage :: Either FetchError [Restaurant] -> Either FetchError Searched
onePage = fmap (\rs -> Searched rs 0 Nothing)

{- | Results from the first provider that finds anything, logging each one
that fails or comes back empty. Nothing when every provider failed, as
opposed to Just [] when they answered but found nothing.
-}
searchWithFallback :: (String -> IO ()) -> [Provider] -> Search -> IO (Maybe Searched)
searchWithFallback warn providers l = go False providers
  where
    withDistance centre r = r{distance = Just (metres centre (location r))}
    -- Without the places decided on, which can be dozens of ids, or the craving (typed text)
    described = "near " ++ roughly (searchLoc l) ++ " within " ++ show (searchRadius l) ++ " m, past " ++ show (searchInner l) ++ " m, chips " ++ show (searchChips l) ++ ", craving " ++ maybe "none" (const "set") (searchCraving l) ++ ", ceiling " ++ show (searchCeiling l) ++ maybe "" (const ", for more") (searchFrom l)
    go answered [] = pure (if answered then Just (Searched [] 0 Nothing) else Nothing)
    go answered (p : rest) = do
        found <- searchNear p l
        case found of
            Right s@(Searched rs@(_ : _) _ _) -> pure (Just s{searchedPlaces = map (withDistance (searchLoc l)) rs})
            Right (Searched [] _ _) -> do
                warn $ T.unpack (providerName p) ++ " found nothing " ++ described
                go True rest
            Left e -> do
                warn $ T.unpack (providerName p) ++ " search " ++ described ++ " failed: " ++ describeFetchError e
                go answered rest
