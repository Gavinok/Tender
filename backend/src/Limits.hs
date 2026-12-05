-- | Counting how much of something each visitor (or the whole site) has
-- | used in a time window, for rate limits. Everything is in memory, which
-- | is enough since the app runs as one instance.
module Limits (
    Limit (..),
    Usage,
    spend,
    charge,
    left,
    Counter,
    newCounter,
    trySpend,
    chargeNow,
    remaining,
    Recent,
    newRecent,
    remember,
    seenRecently,
    rememberAt,
    seenAt,
) where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Restaurant (RestaurantId)

-- | At most this many per window
data Limit = Limit
    { limitWindow :: NominalDiffTime
    , limitMax :: Int
    }
    deriving stock (Show)

-- | Per key, when its window started and how much has been used since
type Usage = Map.Map Text (UTCTime, Int)

{- | Spend some of a key's allowance at the given time, if there's enough
left. Windows are fixed: they reset a window's length after their first
use. Expired keys are dropped as they're passed, so the map doesn't grow
with every visitor ever seen.
-}
spend :: Limit -> UTCTime -> Text -> Int -> Usage -> (Bool, Usage)
spend (Limit window most) now key cost usage =
    let current = Map.filter fresh usage
        used = maybe 0 snd (Map.lookup key current)
        started = maybe now fst (Map.lookup key current)
     in if used + cost > most
            then (False, current)
            else (True, Map.insert key (started, used + cost) current)
  where
    fresh (started, _) = addUTCTime window started > now

{- | Count cost already incurred against a key's allowance at the given
time, even past its limit: a call that was made was paid for, so the next
request should see it
-}
charge :: Limit -> UTCTime -> Text -> Int -> Usage -> Usage
charge (Limit window _) now key cost usage =
    let current = Map.filter (\(started, _) -> addUTCTime window started > now) usage
     in Map.insert key (maybe (now, cost) (\(started, used) -> (started, used + cost)) (Map.lookup key current)) current

-- | How much of a key's allowance is left at the given time
left :: Limit -> UTCTime -> Text -> Usage -> Int
left (Limit window most) now key usage = case Map.lookup key usage of
    Just (started, used) | addUTCTime window started > now -> max 0 (most - used)
    _ -> most

-- | A limit and the usage counted against it
data Counter = Counter Limit (IORef Usage)

newCounter :: Limit -> IO Counter
newCounter l = Counter l <$> newIORef Map.empty

-- | Spend some of the key's allowance now, if there's enough left
trySpend :: Counter -> Text -> Int -> IO Bool
trySpend (Counter l ref) key cost = do
    now <- getCurrentTime
    atomicModifyIORef' ref (\usage -> let (ok, usage') = spend l now key cost usage in (usage', ok))

-- | Count cost already incurred against the key's allowance now
chargeNow :: Counter -> Text -> Int -> IO ()
chargeNow (Counter l ref) key cost = do
    now <- getCurrentTime
    atomicModifyIORef' ref (\usage -> (charge l now key cost usage, ()))

-- | How much of the key's allowance is left now, without spending any
remaining :: Counter -> Text -> IO Int
remaining (Counter l ref) key = do
    now <- getCurrentTime
    left l now key <$> readIORef ref

{- | Ids seen in the last few hours, with when each was last seen. Used to
only serve photos of places our own searches returned.
-}
data Recent = Recent NominalDiffTime (IORef (Map.Map RestaurantId UTCTime))

newRecent :: NominalDiffTime -> IO Recent
newRecent for = Recent for <$> newIORef Map.empty

-- | Record the ids as seen at the given time, dropping ones seen too long ago
rememberAt :: NominalDiffTime -> UTCTime -> [RestaurantId] -> Map.Map RestaurantId UTCTime -> Map.Map RestaurantId UTCTime
rememberAt for now ids seen =
    Map.union (Map.fromList [(i, now) | i <- ids]) (Map.filter (\t -> addUTCTime for t > now) seen)

-- | Whether the id was seen recently enough at the given time
seenAt :: NominalDiffTime -> UTCTime -> RestaurantId -> Map.Map RestaurantId UTCTime -> Bool
seenAt for now i seen = maybe False (\t -> addUTCTime for t > now) (Map.lookup i seen)

remember :: Recent -> [RestaurantId] -> IO ()
remember (Recent for ref) ids = do
    now <- getCurrentTime
    atomicModifyIORef' ref (\seen -> (rememberAt for now ids seen, ()))

seenRecently :: Recent -> RestaurantId -> IO Bool
seenRecently (Recent for ref) i = do
    now <- getCurrentTime
    seenAt for now i <$> readIORef ref
