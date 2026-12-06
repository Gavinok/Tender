{-# LANGUAGE DeriveAnyClass #-}

module Db (initDb, initSchema, DbPool, openPool, withConn, addUserToDb, joinSession, maxPerSession, pruneInactiveFor, touchEvery, migrations, sessionLocation, getPlace, setPlace, getCraving, setCraving, getCeiling, setCeiling, sessionRadius, widenSearch, decidedBy, getVibe, setVibe, vibeRev, Wanted (..), sameWanted, currentWanted, changeWanted, recordDecision, isMatch, matchesFor, othersLiked, sessionMembers, Decision (..), getUser, Undo (..), undoDecision) where

import Control.Applicative ((<|>))
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.List (nub)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Pool (Pool, defaultPoolConfig, newPool, setNumStripes, withResource)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple (
    Connection,
    Only (..),
    Query,
    ToRow,
    close,
    execute,
    execute_,
    open,
    query,
    query_,
    withImmediateTransaction,
    withTransaction,
 )
import GHC.Generics (Generic)
import Restaurant (Loc (..), RestaurantId)
import User qualified as U
import Vibe (Ceiling, Chip, Place (..), Revision (..), ceilingDollars, ceilingOf, chipFromId, chipId, defaultRadius, maxRadius)

openDb :: FilePath -> IO Connection
openDb path = do
    conn <- open path
    -- Wait for concurrent writers instead of failing with SQLITE_BUSY
    execute_ conn "PRAGMA busy_timeout = 5000"
    pure conn

-- | Open connections, kept for reuse between requests
type DbPool = Pool Connection

{- | A few connections, closed after a minute unused. The app runs as one
instance, so one pool is all of them.
-}
openPool :: FilePath -> IO DbPool
openPool path = newPool (setNumStripes (Just 1) (defaultPoolConfig (openDb path) close 60 4))

-- | Run the action with a connection from the pool, returning it after
withConn :: DbPool -> (Connection -> IO a) -> IO a
withConn = withResource

-- | Create the schema. Run once at startup.
initDb :: FilePath -> IO ()
initDb path = bracket (openDb path) close $ \conn -> do
    execute_ conn "PRAGMA journal_mode = WAL"
    initSchema conn

{- | Bring the schema up to date. The database's user_version records how
many of the migrations have been applied.
-}
initSchema :: Connection -> IO ()
initSchema conn = do
    applied <- maybe 0 fromOnly . listToMaybe <$> query_ conn "PRAGMA user_version"
    forM_ (drop applied (zip [1 :: Int ..] migrations)) $ \(version, steps) ->
        withTransaction conn $ do
            mapM_ (execute_ conn) steps
            -- PRAGMA does not accept parameters
            execute_ conn (fromString ("PRAGMA user_version = " ++ show version))

-- | Each entry is applied once, in order. Only ever append to this list.
migrations :: [[Query]]
migrations =
    [
        [ -- 1: the original schema, already present in databases from before versioning
          mconcat
            [ "CREATE TABLE IF NOT EXISTS restaurants "
            , "(id TEXT PRIMARY KEY, url TEXT, name Text, rating FLOAT, price TEXT, hours INTEGER, category TEXT,"
            , " imagelink TEXT,"
            , " latitude FLOAT, longitude FLOAT"
            , " )"
            ]
        , "CREATE TABLE IF NOT EXISTS users (userId TEXT, session TEXT)"
        , "CREATE TABLE IF NOT EXISTS likes (userId TEXT, restaurantId TEXT)"
        ]
    ,
        [ -- 2: record dislikes as well as likes, one decision per user and restaurant
          mconcat
            [ "CREATE TABLE decisions "
            , "(userId TEXT NOT NULL, restaurantId TEXT NOT NULL, liked INTEGER NOT NULL,"
            , " PRIMARY KEY (userId, restaurantId))"
            ]
        , "INSERT OR IGNORE INTO decisions SELECT userId, restaurantId, 1 FROM likes"
        , "DROP TABLE likes"
        ]
    , -- 3: restaurants come fresh from Google Places, whose terms don't allow
      -- storing them. Decisions keep only the place id, which is allowed.
      ["DROP TABLE restaurants"]
    , -- 4: one location per session, so everyone in it sees the same restaurants
      ["CREATE TABLE sessions (session TEXT PRIMARY KEY, latitude REAL NOT NULL, longitude REAL NOT NULL)"]
    , -- 5: vibe chips the group picks in the lobby, as comma separated ids
      ["CREATE TABLE session_vibes (session TEXT PRIMARY KEY, chips TEXT NOT NULL)"]
    , -- 6: how far the session searches, in metres, widened by "search further"
      ["ALTER TABLE sessions ADD COLUMN radius REAL NOT NULL DEFAULT 5000"]
    ,
        [ -- 7: when people joined and vibes changed, so old ones can be deleted
          "ALTER TABLE users ADD COLUMN joined INTEGER NOT NULL DEFAULT 0"
        , "ALTER TABLE session_vibes ADD COLUMN updated INTEGER NOT NULL DEFAULT 0"
        ]
    , -- 8: where the group said they're eating, used instead of their locations
      ["CREATE TABLE session_places (session TEXT PRIMARY KEY, name TEXT NOT NULL, latitude REAL NOT NULL, longitude REAL NOT NULL, updated INTEGER NOT NULL DEFAULT 0)"]
    , -- 9: what the group typed they're in the mood for, beside the chips
      ["ALTER TABLE session_vibes ADD COLUMN craving TEXT"]
    , -- 10: the most a meal can cost a person, in dollars
      ["ALTER TABLE session_vibes ADD COLUMN ceiling INTEGER"]
    , -- 11: counts changes to the vibe while swiping, so everyone's next search follows
      ["ALTER TABLE session_vibes ADD COLUMN rev INTEGER NOT NULL DEFAULT 0"]
    ,
        [ -- 12: when each session was last used, so it expires whole once nobody uses it
          "CREATE TABLE session_activity (session TEXT PRIMARY KEY, active INTEGER NOT NULL)"
        , -- Sessions already here were last used when anyone joined or changed the vibe or place
          "INSERT INTO session_activity (session, active) SELECT session, max(t) FROM (SELECT session, joined AS t FROM users UNION ALL SELECT session, updated FROM session_vibes UNION ALL SELECT session, updated FROM session_places) GROUP BY session"
        ]
    ]

addUserToDb :: Connection -> U.User -> IO ()
addUserToDb conn (U.User i s) =
    execute conn "INSERT INTO users (userId, session, joined) VALUES (?, ?, strftime('%s', 'now'))" (i, s)

-- | Most people in one session
maxPerSession :: Int
maxPerSession = 30

{- | The user's id in the session. Someone coming back (after a reload, say)
keeps the id they had, so their earlier likes still count as theirs and
not as another person's. Anyone else, including an id from another
session, joins as a new user. Counting and adding happen in one write
transaction, so two people joining at once can't take a session past
the limit.
-}
joinSession :: Connection -> U.SessionId -> Maybe U.UserId -> IO (Maybe U.UserId)
joinSession conn s returning = withImmediateTransaction conn $ do
    known <- maybe (pure Nothing) (getUser conn) returning
    joined <- case known of
        Just u | U.session u == s -> pure (Just (U.userId u))
        _ -> do
            members <- query conn "SELECT count(*) FROM users WHERE session = ?" (Only s)
            if maybe 0 fromOnly (listToMaybe members) >= maxPerSession
                then pure Nothing
                else do
                    uid <- U.newUserId
                    addUserToDb conn (U.User uid s)
                    pure (Just uid)
    forM_ joined (const (touchSession conn s))
    pure joined

-- | Seconds between recording that a session was used, so a run of swipes doesn't rewrite it each time
touchEvery :: Int
touchEvery = 5 * 60

{- | Record that the session was used now, unless that was recorded in the
last few minutes. Joining, swiping, searching and changing the vibe count;
heartbeats don't, as everyone sends one every few seconds.
-}
touchSession :: Connection -> U.SessionId -> IO ()
touchSession conn s =
    execute
        conn
        "INSERT INTO session_activity (session, active) VALUES (?, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET active = excluded.active WHERE excluded.active - session_activity.active >= ?"
        (s, touchEvery)

-- | The same, for the session the user is in
touchSessionOf :: Connection -> U.UserId -> IO ()
touchSessionOf conn u =
    execute
        conn
        "INSERT INTO session_activity (session, active) SELECT session, strftime('%s', 'now') FROM users WHERE userId = ? ON CONFLICT (session) DO UPDATE SET active = excluded.active WHERE excluded.active - session_activity.active >= ?"
        (u, touchEvery)

{- | Delete sessions nobody has used for the given number of seconds, each
whole: its people and their likes, its vibe, place and search area.
Sessions only last as long as a meal decision, so a day is plenty. Rows
of a session with no use recorded go by their own age instead.
-}
pruneInactiveFor :: Connection -> Int -> IO ()
pruneInactiveFor conn secs = withTransaction conn $ do
    let cutoff = "strftime('%s', 'now') - ?"
        inactive = "(SELECT session FROM session_activity WHERE active < " ++ cutoff ++ ")"
        untracked = "(SELECT session FROM session_activity)"
        run sql = execute conn (fromString sql) (Only secs)
    run ("DELETE FROM decisions WHERE userId IN (SELECT userId FROM users WHERE session IN " ++ inactive ++ ")")
    run ("DELETE FROM users WHERE session IN " ++ inactive)
    run ("DELETE FROM sessions WHERE session IN " ++ inactive)
    run ("DELETE FROM session_vibes WHERE session IN " ++ inactive)
    run ("DELETE FROM session_places WHERE session IN " ++ inactive)
    run ("DELETE FROM session_activity WHERE active < " ++ cutoff)
    -- Anything a write forgot to record as use, so nothing stays forever
    run ("DELETE FROM decisions WHERE userId IN (SELECT userId FROM users WHERE joined < " ++ cutoff ++ " AND session NOT IN " ++ untracked ++ ")")
    run ("DELETE FROM users WHERE joined < " ++ cutoff ++ " AND session NOT IN " ++ untracked)
    execute_ conn "DELETE FROM sessions WHERE session NOT IN (SELECT session FROM users)"
    run ("DELETE FROM session_vibes WHERE updated < " ++ cutoff ++ " AND session NOT IN (SELECT session FROM users)")
    run ("DELETE FROM session_places WHERE updated < " ++ cutoff ++ " AND session NOT IN (SELECT session FROM users)")

{- | Where the session searches for restaurants: the first location anyone
in it sent. Everyone else gets that one too, so they all see the same
restaurants and can match on them. Someone whose location couldn't be
found sends none and gets the session's, which is Nothing until someone
has sent one.
-}
sessionLocation :: Connection -> U.SessionId -> Maybe Loc -> IO (Maybe Loc)
sessionLocation conn s sent = do
    touchSession conn s
    -- Where the group said they're eating wins over anyone's location
    chosen <- getPlace conn s
    forM_ ((placeLoc <$> chosen) <|> sent) $ \(Loc lat lon) ->
        execute conn "INSERT OR IGNORE INTO sessions (session, latitude, longitude) VALUES (?, ?, ?)" (s, lat, lon)
    found <- query conn "SELECT latitude, longitude FROM sessions WHERE session = ?" (Only s)
    pure $ case found of
        [(lat, lon)] -> Just (Loc lat lon)
        _ -> Nothing

-- | Where the group said they're eating, if they have
getPlace :: Connection -> U.SessionId -> IO (Maybe Place)
getPlace conn s =
    listToMaybe . map (\(n, lat, lon) -> Place n (Loc lat lon))
        <$> query conn "SELECT name, latitude, longitude FROM session_places WHERE session = ?" (Only s)

{- | Set where the group is eating, or with Nothing go back to their own
locations. Like the vibe, it locks once someone starts swiping.
-}
setPlace :: Connection -> U.SessionId -> Maybe Place -> IO ()
setPlace conn s place = withTransaction conn $ do
    touchSession conn s
    (_, locked) <- getVibe conn s
    unless locked $ case place of
        Nothing -> execute conn "DELETE FROM session_places WHERE session = ?" (Only s)
        Just (Place n (Loc lat lon)) ->
            execute
                conn
                "INSERT INTO session_places (session, name, latitude, longitude, updated) VALUES (?, ?, ?, ?, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET name = excluded.name, latitude = excluded.latitude, longitude = excluded.longitude, updated = excluded.updated"
                (s, n, lat, lon)

-- | What the group typed they're in the mood for, if anything
getCraving :: Connection -> U.SessionId -> IO (Maybe Text)
getCraving conn s = do
    found <- query conn "SELECT craving FROM session_vibes WHERE session = ?" (Only s)
    pure $ case found of
        [Only wanted] -> wanted
        _ -> Nothing

-- | Set or clear the craving. Like the chips, it locks once someone starts swiping.
setCraving :: Connection -> U.SessionId -> Maybe Text -> IO ()
setCraving conn s wanted = withImmediateTransaction conn $ do
    touchSession conn s
    (_, locked) <- getVibe conn s
    unless locked $
        execute
            conn
            "INSERT INTO session_vibes (session, chips, craving, updated) VALUES (?, '', ?, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET craving = excluded.craving, updated = excluded.updated"
            (s, wanted)

-- | The most a meal can cost a person, if the group set it
getCeiling :: Connection -> U.SessionId -> IO (Maybe Ceiling)
getCeiling conn s = do
    found <- query conn "SELECT ceiling FROM session_vibes WHERE session = ?" (Only s)
    pure $ case found of
        [Only (Just d)] -> ceilingOf d
        _ -> Nothing

-- | Set or clear the price ceiling. Like the chips, it locks once someone starts swiping.
setCeiling :: Connection -> U.SessionId -> Maybe Ceiling -> IO ()
setCeiling conn s most = withImmediateTransaction conn $ do
    touchSession conn s
    (_, locked) <- getVibe conn s
    unless locked $
        execute
            conn
            "INSERT INTO session_vibes (session, chips, ceiling, updated) VALUES (?, '', ?, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET ceiling = excluded.ceiling, updated = excluded.updated"
            (s, ceilingDollars <$> most)

{- | How many times the vibe has changed while swiping. Everyone's search
uses the vibe as it is, so when this goes up each person searches again.
-}
vibeRev :: Connection -> U.SessionId -> IO Revision
vibeRev conn s = do
    found <- query conn "SELECT rev FROM session_vibes WHERE session = ?" (Only s)
    pure $ case found of
        [Only r] -> r
        _ -> Revision 0

-- | The session's vibe as stored: chips, craving, price ceiling and revision
data Wanted = Wanted [Chip] (Maybe Text) (Maybe Ceiling) Revision
    deriving stock (Eq, Show)

-- | Whether these chips, craving and ceiling are the vibe already stored, in any chip order
sameWanted :: [Chip] -> Maybe Text -> Maybe Ceiling -> Wanted -> Bool
sameWanted chips wanted most (Wanted nowChips nowCraving nowCeiling _) =
    all (`elem` nowChips) chips && all (`elem` chips) nowChips && wanted == nowCraving && most == nowCeiling

currentWanted :: Connection -> U.SessionId -> IO Wanted
currentWanted conn s = Wanted . fst <$> getVibe conn s <*> getCraving conn s <*> getCeiling conn s <*> vibeRev conn s

{- | Change the chips, craving and price ceiling together while swiping,
returning the vibe as stored and whether it changed. Unlike the lobby's
setters this works once the vibe is locked. A change bumps the revision,
which tells everyone to search again; the same vibe again changes nothing,
so it doesn't send everyone searching.
-}
changeWanted :: Connection -> U.SessionId -> [Chip] -> Maybe Text -> Maybe Ceiling -> IO (Bool, Wanted)
changeWanted conn s chips wanted most = withImmediateTransaction conn $ do
    touchSession conn s
    same <- sameWanted chips wanted most <$> currentWanted conn s
    unless same $
        execute
            conn
            "INSERT INTO session_vibes (session, chips, craving, ceiling, rev, updated) VALUES (?, ?, ?, ?, 1, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET chips = excluded.chips, craving = excluded.craving, ceiling = excluded.ceiling, rev = session_vibes.rev + 1, updated = excluded.updated"
            (s, T.intercalate "," (map chipId (nub chips)), wanted, ceilingDollars <$> most)
    (not same,) <$> currentWanted conn s

-- | How far the session searches, in metres
sessionRadius :: Connection -> U.SessionId -> IO Double
sessionRadius conn s = do
    found <- query conn "SELECT radius FROM sessions WHERE session = ?" (Only s)
    pure $ case found of
        [Only r] -> r
        _ -> defaultRadius

{- | Double the session's radius from the one the person was shown, up to
the maximum. Two people pressing "search further" at once only widen it
one step, since both double the same radius.
-}
widenSearch :: Connection -> U.SessionId -> Double -> IO Double
widenSearch conn s from = do
    execute conn "UPDATE sessions SET radius = max(radius, ?) WHERE session = ?" (min maxRadius (from * 2), s)
    sessionRadius conn s

-- | Restaurants the user has already liked or not, to leave out of new searches
decidedBy :: Connection -> U.UserId -> IO [RestaurantId]
decidedBy conn u = map fromOnly <$> query conn "SELECT restaurantId FROM decisions WHERE userId = ? ORDER BY restaurantId" (Only u)

{- | The session's vibe chips, and whether they are locked. They lock once
someone starts swiping, since that runs the session's one search.
-}
getVibe :: Connection -> U.SessionId -> IO ([Chip], Bool)
getVibe conn s = do
    stored <- query conn "SELECT chips FROM session_vibes WHERE session = ?" (Only s)
    started <- query conn "SELECT count(*) FROM sessions WHERE session = ?" (Only s)
    let chips = case stored of
            [Only t] -> mapMaybe chipFromId (T.splitOn "," t)
            _ -> []
    pure (chips, started /= [Only (0 :: Int)])

{- | Replace the session's chips unless they are locked, returning the
result. The transaction takes the write lock up front: in WAL mode a
transaction that reads and then writes fails with SQLITE_BUSY, without
waiting, if another write lands in between.
-}
setVibe :: Connection -> U.SessionId -> [Chip] -> IO ([Chip], Bool)
setVibe conn s chips = withImmediateTransaction conn $ do
    touchSession conn s
    (_, locked) <- getVibe conn s
    if locked
        then getVibe conn s
        else do
            execute
                conn
                "INSERT INTO session_vibes (session, chips, updated) VALUES (?, ?, strftime('%s', 'now')) ON CONFLICT (session) DO UPDATE SET chips = excluded.chips, updated = excluded.updated"
                (s, T.intercalate "," (map chipId (nub chips)))
            pure (nub chips, False)

-- | Whether a user liked a restaurant
data Decision = Decision
    { userId :: !U.UserId
    , restaurantId :: !RestaurantId
    , liked :: !Bool
    }
    deriving stock (Show, Generic)
    deriving anyclass (ToRow)

-- | Record a decision, replacing any earlier one for the same restaurant
recordDecision :: Connection -> Decision -> IO ()
recordDecision conn d = do
    execute
        conn
        ( mconcat
            [ "INSERT INTO decisions (userId, restaurantId, liked) VALUES (?, ?, ?) "
            , "ON CONFLICT (userId, restaurantId) DO UPDATE SET liked = excluded.liked"
            ]
        )
        d
    touchSessionOf conn (userId d)

-- | What undoing a decision did
data Undo
    = Undone
    | {- | The decision was a like someone else in the session shares. A match
      isn't stored, so removing the like would quietly un-match them after
      they'd been told, so it stays.
      -}
      AlreadyMatched
    | -- | There was no decision to undo, e.g. a repeated request
      NothingToUndo
    deriving stock (Eq, Show)

{- | Forget the user's decision on a restaurant, unless it's part of a
match. Checked and removed in one transaction that takes the write lock
first, so a like from someone else can't land in between.
-}
undoDecision :: Connection -> U.User -> RestaurantId -> IO Undo
undoDecision conn u r = withImmediateTransaction conn $ do
    touchSessionOf conn (U.userId u)
    decided <- query conn "SELECT liked FROM decisions WHERE userId = ? AND restaurantId = ?" (U.userId u, r)
    case decided of
        [] -> pure NothingToUndo
        Only liked : _ -> do
            others <-
                if liked
                    then
                        query
                            conn
                            ( mconcat
                                [ "SELECT count(*) FROM decisions JOIN users ON users.userId = decisions.userId "
                                , "WHERE users.session = ? AND decisions.restaurantId = ? AND decisions.liked AND decisions.userId != ?"
                                ]
                            )
                            (U.session u, r, U.userId u)
                    else pure [Only (0 :: Int)]
            if others /= [Only 0]
                then pure AlreadyMatched
                else do
                    execute conn "DELETE FROM decisions WHERE userId = ? AND restaurantId = ?" (U.userId u, r)
                    pure Undone

getUser :: Connection -> U.UserId -> IO (Maybe U.User)
getUser conn u =
    listToMaybe <$> query conn "SELECT userId, session FROM users WHERE userId = ?" (Only u)

{- | Restaurants someone else in the session has liked that this user hasn't
decided on yet, so they can be shown first
-}
othersLiked :: Connection -> U.User -> IO [RestaurantId]
othersLiked conn u =
    map fromOnly
        <$> query
            conn
            ( mconcat
                [ "SELECT DISTINCT decisions.restaurantId FROM decisions "
                , "JOIN users ON users.userId = decisions.userId "
                , "WHERE users.session = ? AND decisions.userId != ? AND decisions.liked "
                , "AND decisions.restaurantId NOT IN (SELECT restaurantId FROM decisions WHERE userId = ?)"
                ]
            )
            (U.session u, U.userId u, U.userId u)

{- | Restaurants the user liked that someone else in their session liked
too. Sent with every decision, so people hear about matches others made
on their next swipe.
-}
matchesFor :: Connection -> U.User -> IO [RestaurantId]
matchesFor conn u =
    map fromOnly
        <$> query
            conn
            ( mconcat
                [ "SELECT decisions.restaurantId FROM decisions "
                , "JOIN users ON users.userId = decisions.userId "
                , "WHERE users.session = ? AND decisions.liked AND decisions.userId != ? "
                , "AND decisions.restaurantId IN (SELECT restaurantId FROM decisions WHERE userId = ? AND liked) "
                , "GROUP BY decisions.restaurantId ORDER BY decisions.restaurantId"
                ]
            )
            (U.session u, U.userId u, U.userId u)

{- | Everyone in the session in the order they joined, each with the
restaurants they have decided on
-}
sessionMembers :: Connection -> U.SessionId -> IO [(U.UserId, Set.Set RestaurantId)]
sessionMembers conn s = do
    rows <-
        query
            conn
            ( mconcat
                [ "SELECT users.userId, decisions.restaurantId FROM users "
                , "LEFT JOIN decisions ON decisions.userId = users.userId "
                , "WHERE users.session = ? ORDER BY users.joined, users.rowid"
                ]
            )
            (Only s)
    -- Rows come grouped by user, in joining order
    pure (foldr add [] rows)
  where
    add (u, r) ((u', rs) : rest) | u == u' = (u, maybe rs (`Set.insert` rs) r) : rest
    add (u, r) acc = (u, maybe Set.empty Set.singleton r) : acc

-- | Whether more than one person in the session has liked the restaurant
isMatch :: Connection -> U.SessionId -> RestaurantId -> IO Bool
isMatch conn s restaurant = do
    likes <-
        query
            conn
            ( mconcat
                [ "SELECT count(*) FROM decisions JOIN users ON users.userId = decisions.userId "
                , "WHERE users.session = ? AND decisions.restaurantId = ? AND decisions.liked"
                ]
            )
            (s, restaurant)
    pure $ case likes of
        [Only n] -> n > (1 :: Int)
        _ -> False
