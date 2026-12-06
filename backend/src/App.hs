module App (
    server,
    application,
    Env (..),
    Limits,
    newLimitsWith,
    newLimitsWithReports,
    visitorLimitReached,
    siteLimitReached,
    sessionFull,
    noLocationYet,
    reportEntry,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, link)
import Control.Exception (SomeException, try)
import Control.Monad (forever, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isPrint)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text qualified as T
import Data.Word (Word64)
import Database.SQLite.Simple (Connection, withImmediateTransaction)
import System.Environment.Blank (getEnv)
import Web.Scotty (
    ActionM,
    Handler (..),
    ScottyM,
    defaultHandler,
    file,
    finish,
    get,
    header,
    json,
    jsonData,
    middleware,
    notFound,
    pathParam,
    post,
    queryParam,
    queryParamMaybe,
    redirect,
    request,
    scotty,
    scottyApp,
    setHeader,
    status,
 )

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Network.HTTP.Types (Status, status200, status204, status400, status403, status404, status409, status413, status415, status429, status502, status503)
import Network.Mime (MimeMap, defaultMimeMap, defaultMimeType, mimeByExt)
import Network.Wai (Application, rawPathInfo, remoteHost)
import Network.Wai.Middleware.AddHeaders (addHeaders)
import Network.Wai.Middleware.RequestLogger (logStdout)
import Network.Wai.Middleware.RequestSizeLimit (defaultRequestSizeLimitSettings, requestSizeLimitMiddleware, setMaxLengthForRequest)
import Network.Wai.Request (RequestSizeException)
import System.Directory (doesFileExist)
import System.Exit (die)
import System.FilePath (takeExtension, (</>))
import Text.Read (readMaybe)

import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Db
import Fetch (FetchError)
import Limits (Counter, Limit (..), Recent, chargeNow, newCounter, newRecent, remaining, remember, seenRecently, trySpend)
import Log (FieldLogger, Fields, LogFormat (..), Logger, Severity (..), newFieldLogger, newLogger)
import OpenStreetMap (openStreetMap)
import Places
import Presence (Deal (..), Presence, Seen (..), dealtNow, lookupAll, newPresence, nextHeartbeatFor, people, pruneStale, seenNow)
import Provider (Provider (..), Searched (..), searchWithFallback)
import Restaurant (Restaurant, RestaurantId (..))
import Restaurant qualified as R
import User qualified as U
import Vibe (Found, More, Revision, Search (..), ceilingOf, chipFromId, craving, maxRadius)
import Wire
import Yelp (YelpKey (..), yelp)

-- | Configuration shared by every request
data Env = Env
    { envDb :: DbPool
    , envProviders :: [Provider]
    -- ^ Tried in order until one finds restaurants
    , envPlacesKey :: Maybe PlacesKey
    -- ^ Needed to show Google's photos
    , envStatic :: Maybe FilePath
    -- ^ The built frontend to serve, when set (in production)
    , envLimits :: Limits
    , envLog :: Logger
    , envLogFields :: FieldLogger
    -- ^ The same log, with named fields beside the message
    , envPresence :: Presence
    -- ^ Who in each session was heard from lately, and what they were shown
    , envFindPlaces :: Maybe (Text -> IO (Either FetchError [Found]))
    -- ^ Looks up where the group says they're eating; needs a Google key
    , envMore :: IORef (Map.Map U.UserId Carry)
    -- ^ Where each person's search carries on from when they ask for more
    , envRevision :: Text
    -- ^ The Cloud Run revision serving this (K_REVISION), "local" otherwise; logged with client errors
    }

{- | Where a person's last search left off, and the vibe's revision and the
radius it was for. Asking for more after either changed finds nothing.
-}
data Carry = Carry Revision Double More

{- | Caps on what costs money. The site-wide daily caps are the hard stop on
cost, since one person can spread requests across addresses; the hourly
per-visitor caps stop one person using up everyone's share.
-}
data Limits = Limits
    { searchesToday :: Counter
    , photosToday :: Counter
    , searchesPerVisitor :: Counter
    , photosPerVisitor :: Counter
    , writesPerVisitor :: Counter
    -- ^ Joins, vibe changes and likes, which all add to the database
    , reportsPerVisitor :: Counter
    -- ^ Error reports, apart from writes so a broken page can't use up someone's swipes
    , reportsToday :: Counter
    -- ^ Error reports for the whole site, so the log can't be flooded from many addresses
    , recentPlaces :: Recent
    -- ^ Places our searches returned lately; photos are only served for these
    , heartbeatsPerUser :: Counter
    -- ^ Presence heartbeats, by user id: people on the same wifi share an address
    , vibeChangesPerSession :: Counter
    -- ^ Changing the vibe while swiping, by session: each change is a new search for everyone
    }

-- | Pages a search may fetch beyond the first; Google gives three at most
maxMorePages :: Int
maxMorePages = 2

-- | Read from TENDER_MAX_SEARCHES_PER_DAY and TENDER_MAX_PHOTOS_PER_DAY, or defaults
newLimits :: IO Limits
newLimits = do
    searches <- numberSetting "TENDER_MAX_SEARCHES_PER_DAY" 300
    photos <- numberSetting "TENDER_MAX_PHOTOS_PER_DAY" 3000
    reports <- numberSetting "TENDER_MAX_REPORTS_PER_DAY" 2000
    newLimitsWithReports searches photos reports

-- | Limits with the given site-wide daily caps on searches and photos
newLimitsWith :: Int -> Int -> IO Limits
newLimitsWith searches photos = newLimitsWithReports searches photos 2000

-- | Limits with the given site-wide daily caps on searches, photos and error reports
newLimitsWithReports :: Int -> Int -> Int -> IO Limits
newLimitsWithReports searches photos reports = do
    let day = 24 * 60 * 60
        hour = 60 * 60
    Limits
        <$> newCounter (Limit day searches)
        <*> newCounter (Limit day photos)
        <*> newCounter (Limit hour 30)
        <*> newCounter (Limit hour 400)
        <*> newCounter (Limit hour 600)
        <*> newCounter (Limit hour 20)
        <*> newCounter (Limit day reports)
        -- Long enough for a session, and place ids may be kept
        <*> newRecent (6 * hour)
        -- One every 10 seconds is expected; this allows bursts
        <*> newCounter (Limit 60 30)
        <*> newCounter (Limit hour 3)

{- | Spend from a visitor's and the site's allowance. Says why not when
either has run out.
-}
allowed :: Counter -> Counter -> Text -> Int -> IO (Maybe Text)
allowed perVisitor site visitor cost = do
    mine <- trySpend perVisitor visitor cost
    if not mine
        then pure (Just visitorLimitReached)
        else do
            ours <- trySpend site "site" cost
            pure $
                if ours
                    then Nothing
                    else Just siteLimitReached

-- | Refuse once the visitor has changed too much this hour
spendWrite :: Env -> ActionM ()
spendWrite env = do
    visitor <- visitorOf
    ok <- liftIO $ trySpend (writesPerVisitor (envLimits env)) visitor 1
    unless ok $ errorResponse status429 visitorLimitReached >> finish

{- | Who is asking, for per-visitor limits. Cloud Run's front end appends the
address it got the request from to X-Forwarded-For, so the last entry is
the real one; earlier entries can be anything the visitor sent.
-}
visitorOf :: ActionM Text
visitorOf = do
    forwarded <- header "X-Forwarded-For"
    case reverse (map T.strip (T.splitOn "," (maybe "" TL.toStrict forwarded))) of
        (lastHop : _) | not (T.null lastHop) -> pure lastHop
        -- Running locally: the connection's address, without its port
        _ -> T.dropWhileEnd (/= ':') . T.pack . show . remoteHost <$> request

{- | Where the session stands for this user after a change: their matches,
what others liked that they haven't decided on, and everyone's progress
-}
sessionState :: Env -> U.User -> IO DecisionResponse
sessionState env u = do
    (matches, others, members) <- withConn (envDb env) $ \c ->
        (,,) <$> matchesFor c u <*> othersLiked c u <*> sessionMembers c (U.session u)
    (now, seenBy) <- lookupAll (envPresence env)
    pure (DecisionResponse matches others (people now (U.userId u) members seenBy))

-- | The lobby's shared choices for the session
lobbyState :: Connection -> U.SessionId -> IO Lobby
lobbyState c s = uncurry Lobby <$> getVibe c s <*> getPlace c s <*> getCraving c s <*> getCeiling c s

{- | Restaurant sources in the order given by TENDER_SOURCES (default
google,yelp,openstreetmap), leaving out the ones without a key
-}
providersFromEnv :: Logger -> Maybe PlacesKey -> Maybe YelpKey -> String -> IO [Provider]
providersFromEnv logAt placesKey yelpKey order = concat <$> traverse provider (T.splitOn "," (T.pack order))
  where
    provider name = case (T.strip name, placesKey, yelpKey) of
        ("google", Just k, _) -> pure [googlePlaces k]
        ("google", Nothing, _) -> skip "Google Places" "GOOGLE_PLACES_KEY"
        ("yelp", _, Just k) -> pure [yelp k]
        ("yelp", _, Nothing) -> skip "Yelp" "YELP_KEY"
        ("openstreetmap", _, _) -> pure [openStreetMap]
        (other, _, _) -> fail ("Unknown source in TENDER_SOURCES: " ++ T.unpack other)
    skip label var = do
        logAt Info $ "Not using " ++ label ++ " since " ++ var ++ " is not set"
        pure []

server :: IO ()
server = do
    format <- getEnv "TENDER_LOG_FORMAT"
    let logFields = newFieldLogger (if format == Just "json" then Json else Plain)
    logAt <- case format of
        Nothing -> pure (newLogger Plain)
        Just "plain" -> pure (newLogger Plain)
        Just "json" -> pure (newLogger Json)
        Just other -> die ("TENDER_LOG_FORMAT should be plain or json, not " ++ show other)
    -- Keys pasted into a secret or env var often end with a newline
    let key = fmap (TE.encodeUtf8 . T.strip . T.pack)
    placesKey <- fmap PlacesKey . key <$> getEnv "GOOGLE_PLACES_KEY"
    yelpKey <- fmap YelpKey . key <$> getEnv "YELP_KEY"
    order <- fromMaybe "google,yelp,openstreetmap" <$> getEnv "TENDER_SOURCES"
    providers <- providersFromEnv logAt placesKey yelpKey order
    logAt Info $ "Restaurant sources: " ++ T.unpack (T.intercalate ", " (map providerName providers))
    dbPath <- fromMaybe "test.db" <$> getEnv "TENDER_DB"
    -- Cloud Run tells the server its port through PORT
    port <- do
        tenderPort <- getEnv "TENDER_PORT"
        numberSetting (maybe "PORT" (const "TENDER_PORT") tenderPort) 5001
    static <- getEnv "TENDER_STATIC"
    -- Cloud Run names the revision it's running
    revision <- maybe "local" T.pack <$> getEnv "K_REVISION"
    initDb dbPath
    pool <- openPool dbPath
    presence <- newPresence
    more <- newIORef Map.empty
    pruneHourly logAt pool presence more
    limits <- newLimits
    scotty port $ do
        -- Cloud Run logs every request itself, so only log them here locally
        unless (format == Just "json") $ middleware logStdout
        app (Env pool providers placesKey static limits logAt logFields presence (findPlaces <$> placesKey) more revision)

{- | Delete sessions older than a day, every hour, so the database (in
memory on Cloud Run) doesn't grow for as long as the server runs. Should
the thread die anyway, the server goes down with it rather than carrying
on without pruning.
-}
pruneHourly :: Logger -> DbPool -> Presence -> IORef (Map.Map U.UserId Carry) -> IO ()
pruneHourly logAt pool presence more = link =<< async (forever prune)
  where
    prune = do
        threadDelay (60 * 60 * 1000000)
        pruneStale (60 * 60) presence
        -- Where searches left off, for people still about
        (_, about) <- lookupAll presence
        atomicModifyIORef' more (\m -> (Map.restrictKeys m (Map.keysSet about), ()))
        result <- try (withConn pool (`pruneOlderThan` (24 * 60 * 60)))
        either (\e -> logAt Error ("Pruning failed: " ++ show (e :: SomeException))) pure result

{- | A number from the environment, or the default when it isn't set.
Anything else stops the server, saying which setting is wrong.
-}
numberSetting :: String -> Int -> IO Int
numberSetting name def = do
    value <- getEnv name
    case value of
        Nothing -> pure def
        Just v -> maybe (die (name ++ " should be a whole number, not " ++ show v)) pure (readMaybe v)

-- | Messages the frontend shows as they are, named so the tests check the same words
visitorLimitReached, siteLimitReached, sessionFull, noLocationYet, vibeChangedTooOften, notSwipingYet :: Text
visitorLimitReached = "You've hit Tender's limit for now. Try again in an hour."
siteLimitReached = "Tender has hit its daily limit. Try again tomorrow."
sessionFull = "This session is full"
noLocationYet = "Nobody else in this session has shared their location yet."
vibeChangedTooOften = "The vibe has changed a lot lately. Try again in a while."
notSwipingYet = "Nobody has started swiping yet, so the vibe is still open in the lobby."

-- | Respond with an error status and a message the frontend can show
errorResponse :: Status -> Text -> ActionM ()
errorResponse s msg = status s >> json (ErrorResponse msg)

-- | Restaurants someone else in the session liked first, otherwise in the source's order
likedFirst :: Set.Set RestaurantId -> [Restaurant] -> [Restaurant]
likedFirst ids = uncurry (<>) . partition ((`Set.member` ids) . R.restaurantId)

{- | Sent with every response. Scripts, fonts and requests only come from
this site. Images can also be data urls (the QR code) and Google's and
Yelp's image servers, which photos redirect to. Styles allow inline
attributes, used for the confetti and the swipe stamps. The app can't be
put in a frame on another site.
-}
securityHeaders :: [(BS.ByteString, BS.ByteString)]
securityHeaders =
    [
        ( "Content-Security-Policy"
        , BS.intercalate
            "; "
            [ "default-src 'self'"
            , "script-src 'self'"
            , "style-src 'self' 'unsafe-inline'"
            , "img-src 'self' data: https://*.googleusercontent.com https://*.yelpcdn.com"
            , "font-src 'self'"
            , "connect-src 'self'"
            , "object-src 'none'"
            , "base-uri 'self'"
            , "form-action 'self'"
            , "frame-ancestors 'none'"
            ]
        )
    , ("X-Content-Type-Options", "nosniff")
    , ("X-Frame-Options", "DENY")
    , ("Referrer-Policy", "strict-origin-when-cross-origin")
    , ("Permissions-Policy", "geolocation=(self), camera=(), microphone=()")
    , ("Strict-Transport-Security", "max-age=31536000")
    ]

-- | Longest each client-supplied field of an error report is kept, in characters
maxReportMessage, maxReportShort, maxReportCommit, maxReportBrowser :: Int
maxReportMessage = 500
maxReportShort = 100
maxReportCommit = 64
maxReportBrowser = 300

{- | A client-supplied field for the log: cut to the length, with anything
not printable (control characters, line and paragraph separators, bidi
overrides, zero-width characters) turned into a space
-}
forLog :: Int -> Text -> Text
forLog n = T.strip . T.map (\c -> if isPrint c then c else ' ') . T.take n

{- | What the log says about a client's report, given the server's revision
and the browser's user agent: the message the app showed, and the rest as
fields. Nothing client-supplied is part of a field's name or the message
beyond the shown text, so a value can't forge another field.
-}
reportEntry :: Text -> Maybe Text -> ClientError -> (Text, Fields)
reportEntry revision agent report =
    ( forLog maxReportMessage (ceMessage report)
    ,
        [ ("revision", revision)
        , ("frontend", field maxReportCommit (ceCommit report))
        , ("kind", case ceKind report of Shown -> "shown"; Uncaught -> "uncaught")
        , ("screen", field maxReportShort (ceScreen report))
        , ("request", field maxReportShort (ceRequest report))
        , ("status", maybe "-" (T.pack . show) (ceStatus report >>= \code -> if code >= 100 && code <= 599 then Just code else Nothing))
        , ("browser", field maxReportBrowser agent)
        ]
    )
  where
    field n = maybe "-" (\t -> let c = forLog n t in if T.null c then "-" else c)

-- | Largest request body accepted, in bytes
maxBody :: Word64
maxBody = 16 * 1024

-- | Longest restaurant id accepted. Google's place ids are under 100 characters.
maxIdLength :: Int
maxIdLength = 200

-- | Width to ask Google for. Cards are at most about 450 css pixels wide.
photoWidth :: Int
photoWidth = 1200

-- | The app as a WAI application, for testing without a server
application :: Env -> IO Application
application = scottyApp . app

app :: Env -> ScottyM ()
app env = do
    let db :: (Connection -> IO a) -> IO a
        db = withConn (envDb env)
    middleware (addHeaders securityHeaders)
    -- Every request body is a few ids at most
    middleware (requestSizeLimitMiddleware (setMaxLengthForRequest (\_ -> pure (Just maxBody)) defaultRequestSizeLimitSettings))
    -- The limit is hit while a handler reads the body, so it's caught here
    defaultHandler $ Handler $ \(_ :: RequestSizeException) ->
        errorResponse status413 "Request too large"

    get "/api/newsession" $
        liftIO U.newSessionId >>= json

    get "/api/addtosession/:session" $ do
        sessionText <- pathParam "session"
        case U.sessionFromText sessionText of
            Nothing -> errorResponse status400 "Invalid session"
            Just s -> do
                -- Set when this browser has been in the session before
                returning <- (>>= U.userFromText) <$> queryParamMaybe "user"
                spendWrite env
                joined <- liftIO $ db $ \c -> joinSession c s returning
                maybe (errorResponse status409 sessionFull) json joined

    {- Heartbeat from someone in a session, every 10 seconds. Answers with
    everyone in it, whether they're swiping, done or away, and the user's
    matches, which the out-of-cards screen celebrates.
    -}
    post "/api/presence" $ do
        PresenceRequest uid <- jsonData
        known <- liftIO $ db (`getUser` uid)
        case known of
            Nothing -> errorResponse status404 "Unknown user"
            Just u -> do
                ok <- liftIO $ trySpend (heartbeatsPerUser (envLimits env)) (U.userIdText uid) 1
                unless ok $ errorResponse status429 "Too many heartbeats" >> finish
                liftIO $ seenNow (envPresence env) uid
                (members, matches, rev) <- liftIO $ db $ \c -> (,,) <$> sessionMembers c (U.session u) <*> matchesFor c u <*> vibeRev c (U.session u)
                changesLeft <- liftIO $ remaining (vibeChangesPerSession (envLimits env)) (U.sessionIdText (U.session u))
                (now, seenBy) <- liftIO $ lookupAll (envPresence env)
                let everyone = people now uid members seenBy
                json (PresenceResponse everyone matches (nextHeartbeatFor everyone) rev changesLeft)

    -- The session's vibe chips, and whether swiping has started and locked them
    get "/api/vibe/:session" $ do
        sessionText <- pathParam "session"
        case U.sessionFromText sessionText of
            Nothing -> errorResponse status400 "Invalid session"
            Just s -> liftIO (db (`lobbyState` s)) >>= json

    post "/api/vibe/:session" $ do
        sessionText <- pathParam "session"
        VibeRequest ids <- jsonData
        case (U.sessionFromText sessionText, traverse chipFromId ids) of
            (Nothing, _) -> errorResponse status400 "Invalid session"
            (_, Nothing) -> errorResponse status400 "Unknown vibe"
            (Just s, Just chips) -> spendWrite env >> liftIO (db $ \c -> setVibe c s chips >> lobbyState c s) >>= json

    -- What the group typed they're in the mood for, shared and locked like the chips
    post "/api/craving/:session" $ do
        sessionText <- pathParam "session"
        CravingRequest typed <- jsonData
        case (U.sessionFromText sessionText, craving typed) of
            (Nothing, _) -> errorResponse status400 "Invalid session"
            (_, Left why) -> errorResponse status400 why
            (Just s, Right wanted) -> spendWrite env >> liftIO (db $ \c -> setCraving c s wanted >> lobbyState c s) >>= json

    -- The most a meal can cost a person, shared and locked like the chips
    post "/api/ceiling/:session" $ do
        sessionText <- pathParam "session"
        CeilingRequest dollars <- jsonData
        case (U.sessionFromText sessionText, traverse ceilingOf dollars) of
            (Nothing, _) -> errorResponse status400 "Invalid session"
            (_, Nothing) -> errorResponse status400 "Not a price on offer"
            (Just s, Just most) -> spendWrite env >> liftIO (db $ \c -> setCeiling c s most >> lobbyState c s) >>= json

    -- Changing the vibe while swiping: everyone's next search uses it. Each
    -- change is a new search for everyone, so a session gets a few an hour.
    post "/api/wanted/:session" $ do
        sessionText <- pathParam "session"
        WantedRequest ids typed dollars <- jsonData
        case (U.sessionFromText sessionText, traverse chipFromId ids, craving typed, traverse ceilingOf dollars) of
            (Nothing, _, _, _) -> errorResponse status400 "Invalid session"
            (_, Nothing, _, _) -> errorResponse status400 "Unknown vibe"
            (_, _, Left why, _) -> errorResponse status400 why
            (_, _, _, Nothing) -> errorResponse status400 "Not a price on offer"
            (Just s, Just chips, Right wanted, Just most) -> do
                -- Before anyone swipes, the lobby's own setters change it
                (_, started) <- liftIO $ db (`getVibe` s)
                unless started $ errorResponse status409 notSwipingYet >> finish
                -- The same vibe again costs nothing: it doesn't count as a
                -- change, so nobody searches again
                now@(Wanted nowChips nowCraving nowCeiling nowRev) <- liftIO $ db $ \c -> currentWanted c s
                if sameWanted chips wanted most now
                    then json (WantedResponse nowChips nowCraving nowCeiling nowRev)
                    else do
                        -- The visitor's limit first, so a refusal there doesn't
                        -- use up one of the session's changes
                        spendWrite env
                        ok <- liftIO $ trySpend (vibeChangesPerSession (envLimits env)) (U.sessionIdText s) 1
                        unless ok $ errorResponse status429 vibeChangedTooOften >> finish
                        (_, Wanted storedChips storedCraving storedCeiling rev) <- liftIO $ db $ \c -> changeWanted c s chips wanted most
                        json (WantedResponse storedChips storedCraving storedCeiling rev)

    -- Where the group is eating, shared and locked like the vibe
    post "/api/place/:session" $ do
        sessionText <- pathParam "session"
        PlaceRequest place <- jsonData
        case U.sessionFromText sessionText of
            Nothing -> errorResponse status400 "Invalid session"
            Just s -> spendWrite env >> liftIO (db $ \c -> setPlace c s place >> lobbyState c s) >>= json

    -- Places matching what someone typed for where they're eating. Each
    -- lookup is a Google call, so it counts like a search.
    get "/api/places" $ do
        q <- T.strip <$> queryParam "q"
        case envFindPlaces env of
            Nothing -> errorResponse status503 "Looking up places needs GOOGLE_PLACES_KEY"
            Just find
                | T.length q < 2 || T.length q > 100 -> errorResponse status400 "Type between 2 and 100 characters"
                | otherwise -> do
                    visitor <- visitorOf
                    let limits = envLimits env
                    refused <- liftIO $ allowed (searchesPerVisitor limits) (searchesToday limits) visitor 1
                    maybe (pure ()) (\why -> errorResponse status429 why >> finish) refused
                    found <- liftIO (find q)
                    case found of
                        Right places -> json places
                        Left e -> do
                            liftIO $ envLog env Warning ("Looking up " ++ show q ++ " failed: " ++ show e)
                            errorResponse status502 "Couldn't look that up. Try again."

    -- Restaurants near the session's location, fresh for each person
    post "/api/restaurants" $ do
        RestaurantsRequest uid here wider wantMore <- jsonData
        known <- liftIO $ db $ \c -> getUser c uid
        case known of
            Nothing -> errorResponse status404 "Unknown user"
            Just u -> do
                -- One transaction, so these all come from the same moment. It writes
                -- (the location, a wider radius), so it takes the write lock up front.
                (located, (chips, _), (wanted, most), radius, (decided, rev)) <- liftIO $ db $ \c -> withImmediateTransaction c $ do
                    let s = U.session u
                    l <- sessionLocation c s here
                    radius <- maybe (sessionRadius c s) (widenSearch c s) wider
                    (l,,,radius,) <$> getVibe c s <*> ((,) <$> getCraving c s <*> getCeiling c s) <*> ((,) <$> decidedBy c uid <*> vibeRev c s)
                l <- maybe (errorResponse status409 noLocationYet >> finish) pure located
                -- Searching further only needs the ring outside what the person saw
                let inner = maybe 0 (min radius) wider
                visitor <- visitorOf
                -- Searching further makes six Google calls
                let cost = if inner > 0 then 6 else 1
                    limits = envLimits env
                    respond rs others more = json (RestaurantsResponse rs others chips wanted most radius maxRadius rev more)
                -- More carries on from this person's last search, if it was
                -- for the same vibe and radius; otherwise there's no more
                from <-
                    if wantMore && isNothing wider
                        then do
                            carried <- liftIO $ Map.lookup uid <$> readIORef (envMore env)
                            case carried of
                                Just (Carry r d m) | r == rev && d == radius -> pure (Just m)
                                _ -> liftIO (db (`othersLiked` u)) >>= \others -> respond [] others False >> finish
                        else pure Nothing
                refused <- liftIO $ allowed (searchesPerVisitor limits) (searchesToday limits) visitor cost
                maybe (pure ()) (\why -> errorResponse status429 why >> finish) refused
                -- A search may fetch more pages, each another call, so only as
                -- many as the visitor and the site have left
                extra <- liftIO $ min maxMorePages <$> (min <$> remaining (searchesPerVisitor limits) visitor <*> remaining (searchesToday limits) "site")
                -- More leaves out what this person was already shown, too
                shownBefore <- if isJust from then liftIO $ maybe Set.empty (fromMaybe Set.empty . deck) . Map.lookup uid . snd <$> lookupAll (envPresence env) else pure Set.empty
                let skip = Set.fromList decided <> shownBefore
                found <- liftIO $ searchWithFallback (envLog env Warning) (envProviders env) (Search l chips radius inner wanted most skip (1 + extra) from)
                case found of
                    Nothing -> errorResponse status502 "Couldn't get restaurants from any source"
                    Just (Searched rs pages next) -> do
                        liftIO $ do
                            -- Already made, so counted even if another request
                            -- used up what was left meanwhile
                            chargeNow (searchesPerVisitor limits) visitor pages
                            chargeNow (searchesToday limits) "site" pages
                            atomicModifyIORef' (envMore env) (\m -> (Map.alter (const (Carry rev radius <$> next)) uid m, ()))
                        liftIO $ remember (recentPlaces (envLimits env)) (map R.restaurantId rs)
                        others <- liftIO $ db $ \c -> othersLiked c u
                        -- Leaving out ones this person already decided on, e.g. before a reload
                        let shown = likedFirst (Set.fromList others) (filter ((`Set.notMember` skip) . R.restaurantId) rs)
                        -- A new search's cards replace the ones held, which the
                        -- frontend drops; more and a wider search's go behind them
                        liftIO $ dealtNow (envPresence env) uid (if wantMore || isJust wider then MoreCards else NewDeck) (map R.restaurantId shown)
                        respond shown others (isJust next)

    -- Redirects to the photo with the given resource name, so the key stays here
    get "/api/photo" $ do
        photo <- queryParam "name"
        case envPlacesKey env of
            Nothing -> errorResponse status404 "Google photos need GOOGLE_PLACES_KEY"
            Just key
                | not (isPhotoName photo) -> errorResponse status400 "Not a photo name"
                | otherwise -> do
                    -- Names look like places/<place>/photos/<photo>
                    let place = RestaurantId $ T.takeWhile (/= '/') (T.drop (T.length "places/") photo)
                    known <- liftIO $ seenRecently (recentPlaces (envLimits env)) place
                    unless known $ errorResponse status404 "Not a place we showed" >> finish
                    visitor <- visitorOf
                    let limits = envLimits env
                    refused <- liftIO $ allowed (photosPerVisitor limits) (photosToday limits) visitor 1
                    maybe (pure ()) (\why -> errorResponse status429 why >> finish) refused
                    found <- liftIO $ photoUri key photo photoWidth
                    case found of
                        Left e -> do
                            liftIO $ envLog env Warning $ "Photo " ++ T.unpack photo ++ " failed: " ++ show e
                            errorResponse status502 "Couldn't get the photo from Google"
                        Right uri -> do
                            -- Lets the browser reuse it for the rest of the session
                            setHeader "Cache-Control" "private, max-age=3600"
                            redirect (TL.fromStrict uri)

    post "/api/decision" $ do
        DecisionRequest uid r l <- jsonData
        found <- liftIO $ db $ \c -> getUser c uid
        case found of
            Nothing -> errorResponse status404 "Unknown user"
            Just _ | let RestaurantId t = r in T.length t > maxIdLength -> errorResponse status400 "Invalid restaurant"
            Just u -> do
                spendWrite env
                liftIO $ do
                    seenNow (envPresence env) (U.userId u)
                    db $ \c -> recordDecision c (Decision (U.userId u) r l)
                liftIO (sessionState env u) >>= json

    -- Taking back a swipe. Not a like that made a match, which someone else
    -- has been told about; a repeat is harmless.
    post "/api/undo" $ do
        UndoRequest uid r <- jsonData
        found <- liftIO $ db $ \c -> getUser c uid
        case found of
            Nothing -> errorResponse status404 "Unknown user"
            Just _ | let RestaurantId t = r in T.length t > maxIdLength -> errorResponse status400 "Invalid restaurant"
            Just u -> do
                spendWrite env
                outcome <- liftIO $ do
                    seenNow (envPresence env) (U.userId u)
                    db $ \c -> undoDecision c u r
                state <- liftIO (sessionState env u)
                json (UndoResponse (outcome /= AlreadyMatched) state)

    {- What the app showed or caught, for the server's log. Kept apart from
    the other writes so a page stuck reporting can't use up someone's swipes.
    The frontend ignores the answer, which never repeats the report.
    -}
    post "/api/client-error" $ do
        visitor <- visitorOf
        let limits = envLimits env
        refused <- liftIO $ allowed (reportsPerVisitor limits) (reportsToday limits) visitor 1
        maybe (pure ()) (\why -> errorResponse status429 why >> finish) refused
        -- scotty reads any body as JSON, so a page on another site could post
        -- one as text/plain without a preflight. Only the app's own are taken.
        contentType' <- fmap (T.toLower . T.strip . T.takeWhile (/= ';') . TL.toStrict) <$> header "Content-Type"
        when (contentType' /= Just "application/json") $ errorResponse status415 "Send JSON" >> finish
        fetchSite <- header "Sec-Fetch-Site"
        when (fetchSite == Just "cross-site") $ errorResponse status403 "Not from here" >> finish
        report <- jsonData
        agent <- fmap TL.toStrict <$> header "User-Agent"
        let (message, fields) = reportEntry (envRevision env) agent report
        when (T.null message) $ errorResponse status400 "Nothing to report" >> finish
        liftIO $ envLogFields env Warning message fields
        status status204

    -- Anything else: the frontend's files, and its page for every other path
    -- (such as /<session>) so links work. Only when a frontend is configured.
    notFound $ do
        path <- requestPath
        case envStatic env of
            Just dir | not ("/api/" `T.isPrefixOf` path) -> serveFrontend dir path
            _ -> errorResponse status404 "Not found"

requestPath :: ActionM Text
requestPath = TE.decodeUtf8 . rawPathInfo <$> request

{- | A file from the built frontend, or its index.html when there is no such
file. Paths with . or .. segments are refused, so nothing outside the
directory can be served.
-}
serveFrontend :: FilePath -> Text -> ActionM ()
serveFrontend dir path = do
    let segments = filter (not . T.null) (T.splitOn "/" path)
        safe = all (`notElem` [".", ".."]) segments
        candidate = dir </> T.unpack (T.intercalate "/" segments)
    isFile <- liftIO $ if safe && not (null segments) then doesFileExist candidate else pure False
    -- notFound starts out as 404. Warp happens to send files as 200 anyway,
    -- but nothing else does.
    status status200
    if isFile
        then do
            setHeader "Content-Type" (contentType candidate)
            setHeader "Cache-Control" (cacheControl candidate)
            file candidate
        else do
            setHeader "Content-Type" "text/html; charset=utf-8"
            setHeader "Cache-Control" "no-cache"
            file (dir </> "index.html")

{- | Parcel puts a hash in every file name but index.html and the web app
manifest, whose links have to stay put. Those are checked on every use; the
rest never change.
-}
cacheControl :: FilePath -> TL.Text
cacheControl candidate
    | takeExtension candidate == ".webmanifest" = "no-cache"
    | otherwise = "public, max-age=31536000, immutable"

-- | From the file's extension, by 'mimeTypes'
contentType :: FilePath -> TL.Text
contentType = TL.fromStrict . TE.decodeUtf8 . mimeByExt mimeTypes defaultMimeType . T.pack

-- | mime-types' table of the common ones, plus the web app manifest it lacks
mimeTypes :: MimeMap
mimeTypes = Map.insert "webmanifest" "application/manifest+json" defaultMimeMap
