{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import Control.Monad (forM_, void)
import Data.Aeson (Value (Array, Null, String), eitherDecode, object, toJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, Value (Object), parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy.Char8 qualified as L8
import Data.Map.Strict qualified as Map
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Database.SQLite.Simple (Connection, Only (..), execute, execute_, query, query_, withConnection)
import Limits (Limit (..), left, rememberAt, seenAt, spend)
import Network.HTTP.Simple (parseRequest_, setRequestHeaders)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (ioProperty, (.&&.), (===))

import Contract qualified
import Data.Set qualified as Set
import Db hiding (restaurantId)
import Endpoints qualified
import Fetch (FetchError (..))
import Fixtures
import OpenStreetMap (nearest, parseOverpass)
import Places
import Properties qualified
import Provider (Provider (..), Searched (..), onePage, searchWithFallback)
import Restaurant
import User
import Vibe
import Yelp (parseYelp)

withTestDb :: (Connection -> IO a) -> IO a
withTestDb act = withConnection ":memory:" $ \conn -> initSchema conn >> act conn

-- | Create a session with the given number of users
sessionWith :: Connection -> Int -> IO (SessionId, [UserId])
sessionWith conn n = do
    s <- newSessionId
    us <- traverse (const newUserId) [1 .. n]
    mapM_ (\u -> addUserToDb conn (User u s)) us
    pure (s, us)

-- | Join a session that isn't full
joinOk :: Connection -> SessionId -> Maybe UserId -> IO UserId
joinOk conn s returning = maybe (fail "session full") pure =<< joinSession conn s returning

-- | Ids written as string literals, in the tests only
instance IsString RestaurantId where
    fromString = RestaurantId . T.pack

like, dislike :: Connection -> UserId -> RestaurantId -> IO ()
like conn u r = recordDecision conn (Decision u r True)
dislike conn u r = recordDecision conn (Decision u r False)

-- | A Nearby Search response in the shape documented by Google
searchResponse :: L8.ByteString
searchResponse =
    L8.unlines
        [ "{\"places\": ["
        , "  {\"id\": \"ChIJ1\", \"displayName\": {\"text\": \"Pho Real\", \"languageCode\": \"en\"},"
        , "   \"location\": {\"latitude\": 48.43, \"longitude\": -123.35},"
        , "   \"rating\": 4.5, \"priceLevel\": \"PRICE_LEVEL_MODERATE\","
        , "   \"priceRange\": {\"startPrice\": {\"currencyCode\": \"CAD\", \"units\": \"20\"}, \"endPrice\": {\"currencyCode\": \"CAD\", \"units\": \"30\"}},"
        , "   \"googleMapsUri\": \"https://maps.google.com/?cid=1\","
        , "   \"shortFormattedAddress\": \"1 Pho St\", \"utcOffsetMinutes\": -420,"
        , "   \"currentOpeningHours\": {\"openNow\": true, \"nextCloseTime\": \"2026-12-03T04:30:00Z\", \"weekdayDescriptions\": [\"Monday: 11:00 AM - 9:30 PM\", \"Tuesday: 11:00 AM - 9:30 PM\", \"Wednesday: 11:00 AM - 9:30 PM\", \"Thursday: 11:00 AM - 9:30 PM\", \"Friday: 11:00 AM - 9:30 PM\", \"Saturday: 11:00 AM - 9:30 PM\", \"Sunday: 11:00 AM - 9:30 PM\"]},"
        , "   \"primaryTypeDisplayName\": {\"text\": \"Vietnamese Restaurant\", \"languageCode\": \"en\"},"
        , "   \"types\": [\"vietnamese_restaurant\", \"bar\", \"noodle_shop\", \"cafe\", \"restaurant\", \"food\", \"point_of_interest\", \"establishment\"],"
        , "   \"photos\": [{\"name\": \"places/ChIJ1/photos/AbC-1_x\", \"widthPx\": 800, \"heightPx\": 600,"
        , "     \"authorAttributions\": [{\"displayName\": \"Sam\", \"uri\": \"//maps.google.com/maps/contrib/1\", \"photoUri\": \"//lh3.googleusercontent.com/a\"}]}],"
        , "   \"generativeSummary\": {\"overview\": {\"text\": \"Bright noodle spot known for its broth.\", \"languageCode\": \"en\"}, \"disclosureText\": {\"text\": \"Summarized with Gemini\", \"languageCode\": \"en\"}},"
        , "   \"editorialSummary\": {\"text\": \"Noodles.\", \"languageCode\": \"en\"},"
        , "   \"reviews\": [{\"rating\": 5, \"relativePublishTimeDescription\": \"a month ago\", \"text\": {\"text\": \"Rich broth.\"},"
        , "     \"authorAttribution\": {\"displayName\": \"Kai\", \"uri\": \"//maps.google.com/maps/contrib/2\"}},"
        , "    {\"rating\": 4, \"authorAttribution\": {\"displayName\": \"Wordless\"}}]},"
        , "  {\"id\": \"ChIJ2\", \"displayName\": {\"text\": \"New Spot\"},"
        , "   \"location\": {\"latitude\": 48.44, \"longitude\": -123.36}}"
        , "]}"
        ]

parseWith :: (Value -> Parser [Restaurant]) -> L8.ByteString -> Either String [Restaurant]
parseWith parser body = eitherDecode body >>= parseEither parser

parse :: L8.ByteString -> Either String [Restaurant]
parse = parseWith (parsePlaces searchedAt)

-- | Wednesday 2 December 2026, 9 AM in Victoria (UTC-7)
searchedAt :: UTCTime
searchedAt = UTCTime (fromGregorian 2026 12 2) (16 * 3600)

-- | A Text Search response for a neighbourhood, in Google's shape
foundResponse :: Value
foundResponse =
    either error id . eitherDecode . L8.unlines $
        [ "{\"places\": ["
        , "  {\"displayName\": {\"text\": \"Fernwood\"}, \"formattedAddress\": \"Fernwood, Victoria, BC, Canada\","
        , "   \"location\": {\"latitude\": 48.43, \"longitude\": -123.34}},"
        , "  {\"displayName\": {\"text\": \"Fernwood Inn\"}, \"location\": {\"latitude\": 48.432, \"longitude\": -123.341}}"
        , "]}"
        ]

provider :: Text -> Either FetchError [Restaurant] -> Provider
provider n result = Provider n (const (pure (onePage result)))

-- | Google's pages, by token: the first page has none
pagesOf :: [[Text]] -> Maybe Text -> IO (Either FetchError ([Restaurant], Maybe Text))
pagesOf pages token =
    let n = maybe 0 (read . T.unpack) token
        here = Loc 48.43 (-123.35)
     in pure $ case drop n pages of
            page : rest -> Right (map (\i -> plain Google i here) page, if null rest then Nothing else Just (T.pack (show (n + 1))))
            [] -> Left (ParseError "no such page")

main :: IO ()
main = hspec $ do
    describe "endpoints" Endpoints.spec
    describe "contract with the frontend" Contract.spec
    describe "properties" Properties.spec
    describe "parsePlaces" $ do
        it "reads the fields shown on the card" $
            parse searchResponse
                `shouldBe` Right
                    [ Restaurant
                        Google
                        "ChIJ1"
                        "Pho Real"
                        (Just "https://maps.google.com/?cid=1")
                        (Just 4.5)
                        (Just Moderate)
                        (Just (PriceRange 20 (Just 30) "CAD"))
                        (Just "Vietnamese Restaurant")
                        ["Bar", "Noodle shop"]
                        [Photo (GooglePhoto "places/ChIJ1/photos/AbC-1_x") (Just (Author "Sam" (Just "https://maps.google.com/maps/contrib/1")))]
                        (Just (Summary "Bright noodle spot known for its broth." (Just "Summarized with Gemini")))
                        [Review (Author "Kai" (Just "https://maps.google.com/maps/contrib/2")) (Just 5) "Rich broth." (Just "a month ago")]
                        []
                        (Loc 48.43 (-123.35))
                        (Just "1 Pho St")
                        (Just True)
                        Nothing
                        (Just "Open until 9:30\xA0PM")
                        [d <> ": 11:00 AM - 9:30 PM" | d <- ["Wednesday", "Thursday", "Friday", "Saturday", "Sunday", "Monday", "Tuesday"]]
                    , (plain Google "ChIJ2" (Loc 48.44 (-123.36))){name = "New Spot"}
                    ]
        it "leaves out reviews with no words" $ do
            let body = "{\"places\": [{\"id\": \"P\", \"displayName\": {\"text\": \"Cafe\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}, \"reviews\": [{\"rating\": 4, \"authorAttribution\": {\"displayName\": \"A\"}}, {\"rating\": 4, \"text\": {\"text\": \"  \"}, \"authorAttribution\": {\"displayName\": \"B\"}}]}]}"
            map reviews <$> parse body `shouldBe` Right [[]]
        it "reads what Google confirms about the chips, skipping what it leaves out" $ do
            let body = "{\"places\": [{\"id\": \"P\", \"displayName\": {\"text\": \"Cafe\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}, \"outdoorSeating\": true, \"goodForGroups\": false, \"servesCocktails\": false, \"servesWine\": true}]}"
            map traits <$> parse body `shouldBe` Right [[("patio", True), ("big-group", False), ("drinks", True)]]
        it "keeps at most five photos" $ do
            let ph i = "{\"name\": \"places/P/photos/" <> L8.pack (show (i :: Int)) <> "\"}"
                body = "{\"places\": [{\"id\": \"P\", \"displayName\": {\"text\": \"Busy\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}, \"photos\": [" <> L8.intercalate "," (map ph [1 .. 10]) <> "]}]}"
            map (length . photos) <$> parse body `shouldBe` Right [5]
        it "uses the editorial summary when there is no AI one" $ do
            let body = "{\"places\": [{\"id\": \"P\", \"displayName\": {\"text\": \"Cafe\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}, \"editorialSummary\": {\"text\": \"Cosy cafe.\"}}]}"
            map summary <$> parse body `shouldBe` Right [Just (Summary "Cosy cafe." Nothing)]
        it "reads Google's price range, open-ended when there's no top end" $ do
            let body = "{\"places\": [{\"id\": \"P\", \"displayName\": {\"text\": \"Steak\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}, \"priceRange\": {\"startPrice\": {\"currencyCode\": \"EUR\", \"units\": \"100\"}}}]}"
            map priceRange <$> parse body `shouldBe` Right [Just (PriceRange 100 Nothing "EUR")]
            priceRangeText (PriceRange 100 Nothing "EUR") `shouldBe` "€100+"
        it "sends the price range as the price, or the level without one" $ do
            let price' r = case toJSON r of
                    Object o -> KM.lookup "price" o
                    _ -> Nothing
            price' pho `shouldBe` Just (String "$20–30")
            price' pho{priceRange = Nothing} `shouldBe` Just (String "$$")
        it "says when a place next closes or opens, in its own time" $ do
            let at h = addUTCTime (h * 3600) searchedAt
                opening = openingText searchedAt (-420)
            opening True (Just (at 12.5)) Nothing `shouldBe` Just "Open until 9:30\xA0PM"
            -- Past midnight is still tonight
            opening True (Just (at 17)) Nothing `shouldBe` Just "Open until 2\xA0\&AM"
            opening False Nothing (Just (at 8)) `shouldBe` Just "Opens 5\xA0PM"
            opening False Nothing (Just (at 26)) `shouldBe` Just "Opens tomorrow 11\xA0\&AM"
            opening False Nothing (Just (at 56)) `shouldBe` Just "Opens Fri 5\xA0PM"
            opening True Nothing Nothing `shouldBe` Nothing
        it "treats a response with no places as an empty list" $
            parse "{}" `shouldBe` Right []
        it "leaves out places closed for now or for good, keeping ones with no status" $ do
            let at i status = "{\"id\": \"" <> i <> "\", \"displayName\": {\"text\": \"" <> i <> "\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}" <> status <> "}"
                status s = ", \"businessStatus\": \"" <> s <> "\""
                body = "{\"places\": [" <> L8.intercalate "," [at "open" (status "OPERATIONAL"), at "shut" (status "CLOSED_PERMANENTLY"), at "away" (status "CLOSED_TEMPORARILY"), at "quiet" ""] <> "]}"
            map name <$> parse body `shouldBe` Right ["open", "quiet"]

    describe "parseYelp" $ do
        it "leaves out businesses that have closed" $ do
            let at i closed = "{\"id\": \"" <> i <> "\", \"name\": \"" <> i <> "\", \"coordinates\": {\"latitude\": 1, \"longitude\": 2}" <> closed <> "}"
                body = "{\"businesses\": [" <> L8.intercalate "," [at "open" ", \"is_closed\": false", at "shut" ", \"is_closed\": true", at "quiet" ""] <> "]}"
            map name <$> parseWith parseYelp body `shouldBe` Right ["open", "quiet"]
        it "reads a business, treating an empty image as no photo" $
            parseWith
                parseYelp
                "{\"businesses\": [{\"id\": \"y1\", \"name\": \"Jam Cafe\", \"url\": \"https://www.yelp.com/biz/jam\", \"image_url\": \"\", \"rating\": 4.5, \"price\": \"$$\", \"categories\": [{\"alias\": \"breakfast\", \"title\": \"Breakfast & Brunch\"}], \"coordinates\": {\"latitude\": 48.42, \"longitude\": -123.36}}]}"
                `shouldBe` Right [Restaurant Yelp "y1" "Jam Cafe" (Just "https://www.yelp.com/biz/jam") (Just 4.5) (Just Moderate) Nothing (Just "Breakfast & Brunch") [] [] Nothing [] [] (Loc 48.42 (-123.36)) Nothing Nothing Nothing Nothing []]
        it "keeps up to two more categories" $ do
            let cat t = "{\"title\": \"" <> t <> "\"}"
                body = "{\"businesses\": [{\"id\": \"y\", \"name\": \"N\", \"coordinates\": {\"latitude\": 1, \"longitude\": 2}, \"categories\": [" <> L8.intercalate "," (map cat ["A", "B", "C", "D"]) <> "]}]}"
            map moreCategories <$> parseWith parseYelp body `shouldBe` Right [["B", "C"]]

    describe "rankFor" $ do
        let with ts name = (plain Google name (Loc 0 0)){traits = ts}
            order chips = map name . rankFor chips
        it "puts places confirmed on every chip first, and ones that fail one last" $
            order [Patio, Veggie] [with [("patio", False)] "fails", with [] "silent", with [("patio", True), ("veggie", True)] "both", with [("patio", True)] "one"]
                `shouldBe` ["both", "silent", "one", "fails"]
        it "ignores chips Google has no attribute for, and keeps the order when none apply" $
            order [DateNight] [with [("patio", False)] "a", with [] "b"] `shouldBe` ["a", "b"]

    describe "parseOverpass" $ do
        it "reads nodes and ways, skipping places without a name" $
            parseWith
                parseOverpass
                ( L8.unlines
                    [ "{\"elements\": ["
                    , " {\"type\": \"node\", \"id\": 1, \"lat\": 48.43, \"lon\": -123.35, \"tags\": {\"amenity\": \"restaurant\", \"name\": \"Pho Real\", \"cuisine\": \"vietnamese;noodle\"}},"
                    , " {\"type\": \"way\", \"id\": 2, \"center\": {\"lat\": 48.44, \"lon\": -123.36}, \"tags\": {\"name\": \"Fish Store\", \"cuisine\": \"fish_and_chips\"}},"
                    , " {\"type\": \"node\", \"id\": 3, \"lat\": 48.45, \"lon\": -123.37, \"tags\": {\"amenity\": \"restaurant\"}}"
                    , "]}"
                    ]
                )
                `shouldBe` Right
                    [ Restaurant OpenStreetMap "osm:node/1" "Pho Real" (Just "https://www.openstreetmap.org/node/1") Nothing Nothing Nothing (Just "Vietnamese") [] [] Nothing [] [] (Loc 48.43 (-123.35)) Nothing Nothing Nothing Nothing []
                    , Restaurant OpenStreetMap "osm:way/2" "Fish Store" (Just "https://www.openstreetmap.org/way/2") Nothing Nothing Nothing (Just "Fish and chips") [] [] Nothing [] [] (Loc 48.44 (-123.36)) Nothing Nothing Nothing Nothing []
                    ]
        it "puts the nearest first" $
            map restaurantId (nearest (Loc 0 0) 2 [plain OpenStreetMap "far" (Loc 0.03 0), plain OpenStreetMap "near" (Loc 0.001 0), plain OpenStreetMap "mid" (Loc 0 0.01)])
                `shouldBe` ["near", "mid"]

    describe "pageUntilNew" $ do
        -- FetchError has no Eq, so failures are compared as shown
        let ids = either (Left . show) (\(Searched rs more _) -> Right (map restaurantId rs, more))
            carryOn = either (Left . show) (Right . searchedMore)
            twenty p = [p <> T.pack (show i) | i <- [1 .. 20 :: Int]]
            three = [twenty "a", twenty "b", twenty "c"]
            seen = Set.fromList (map RestaurantId (twenty "a" <> take 15 (twenty "b")))
        it "stops at the first page when enough of it is new" $
            ids <$> pageUntilNew (const True) Set.empty 3 Nothing (pagesOf three)
                `shouldReturn` Right (map RestaurantId (twenty "a"), 0)
        it "fetches more pages while too few places are new" $
            -- Page two brings 5 new, short of 8; page three brings 20 more
            fmap snd . ids <$> pageUntilNew (const True) seen 3 Nothing (pagesOf three) `shouldReturn` Right 2
        it "fetches no more pages than it's allowed" $
            fmap snd . ids <$> pageUntilNew (const True) seen 2 Nothing (pagesOf three) `shouldReturn` Right 1
        it "counts only places that fit as new" $
            fmap snd . ids <$> pageUntilNew ((/= "a") . T.take 1 . (\(RestaurantId t) -> t) . restaurantId) Set.empty 3 Nothing (pagesOf three) `shouldReturn` Right 1
        it "stops when there are no more pages" $
            ids <$> pageUntilNew (const True) seen 3 Nothing (pagesOf [twenty "a"]) `shouldReturn` Right (map RestaurantId (twenty "a"), 0)
        it "keeps what it found when a later page fails" $
            fmap snd . ids <$> pageUntilNew (const True) seen 3 Nothing (\t -> if t == Just "1" then pure (Left (ParseError "boom")) else pagesOf three t)
                `shouldReturn` Right 1
        it "fails when the first page does" $
            ids <$> pageUntilNew (const True) Set.empty 3 Nothing (const (pure (Left (ParseError "boom")))) `shouldReturn` Left (show (ParseError "boom"))
        it "says where to carry on from when it stops with pages left" $
            carryOn <$> pageUntilNew (const True) Set.empty 3 Nothing (pagesOf three) `shouldReturn` Right (Just (More (Just "1")))
        it "has nowhere to carry on from after the last page" $
            carryOn <$> pageUntilNew (const True) seen 3 Nothing (pagesOf three) `shouldReturn` Right Nothing
        it "carries on from the given page" $
            ids <$> pageUntilNew (const True) Set.empty 3 (Just "2") (pagesOf three) `shouldReturn` Right (map RestaurantId (twenty "c"), 0)
        it "tries a page that failed again next time" $
            carryOn <$> pageUntilNew (const True) seen 3 Nothing (\t -> if t == Just "1" then pure (Left (ParseError "boom")) else pagesOf three t)
                `shouldReturn` Right (Just (More (Just "1")))

    describe "parsePage" $ do
        let now = UTCTime (fromGregorian 2026 1 1) 0
            page body = first (map restaurantId) <$> (eitherDecode body >>= parseEither (parsePage now))
        it "reads the places and the next page's token" $
            page "{\"places\": [{\"id\": \"ChIJ1\", \"displayName\": {\"text\": \"A\"}, \"location\": {\"latitude\": 1, \"longitude\": 2}}], \"nextPageToken\": \"tok\"}"
                `shouldBe` Right ([RestaurantId "ChIJ1"], Just "tok")
        it "has no token on the last page" $
            page "{\"places\": []}" `shouldBe` Right ([], Nothing)

    describe "searchWithFallback" $ do
        let here = Loc 48.43 (-123.35)
            found = [plain OpenStreetMap "a" here]
            search ps = fmap searchedPlaces <$> searchWithFallback (const (pure ())) ps (Search here [] defaultRadius 0 Nothing Nothing Set.empty 1 Nothing)
        it "uses the first source that finds something" $
            search [provider "down" (Left (ParseError "boom")), provider "empty" (Right []), provider "osm" (Right found)]
                `shouldReturn` Just [r{distance = Just 0} | r <- found]
        it "says how far each place is from the search" $ do
            let there = Loc 48.44 (-123.35)
            result <- fmap searchedPlaces <$> searchWithFallback (const (pure ())) [provider "osm" (Right [plain OpenStreetMap "a" there])] (Search here [] defaultRadius 0 Nothing Nothing Set.empty 1 Nothing)
            fmap (map (fmap round . distance)) result `shouldBe` Just [Just (1113 :: Int)]
        it "says nothing was found when a source answered with nothing" $
            search [provider "down" (Left (ParseError "boom")), provider "empty" (Right [])] `shouldReturn` Just []
        it "fails when every source failed" $
            search [provider "down" (Left (ParseError "boom"))] `shouldReturn` Nothing

    describe "searching a ring" $ do
        let centre = Loc 48.43 (-123.35)
        it "spreads six circles around the middle of the ring, each as wide as it" $ do
            let circles = ringCircles centre 5000 10000
            length circles `shouldBe` 6
            mapM_ (\(c, r) -> (round (metres centre c) :: Int, r) `shouldBe` (7500, 2500)) circles
        it "keeps each place between the radii once" $ do
            let at i m = plain Google i (Loc (48.43 + m / 111320) (-123.35))
            map restaurantId (inRing centre 5000 10000 [at "inside" 1000, at "ring" 7000, at "ring" 7000, at "beyond" 20000])
                `shouldBe` ["ring"]

    describe "spend" $ do
        let t0 = UTCTime (fromGregorian 2026 11 22) 0
            at secs = addUTCTime secs t0
            limit = Limit 3600 5
            run = foldl (\(_, u) (t, key, cost) -> spend limit t key cost u) (True, Map.empty)
        it "allows up to the limit, then refuses" $ do
            fst (run [(at 0, "a", 1), (at 1, "a", 4)]) `shouldBe` True
            fst (run [(at 0, "a", 1), (at 1, "a", 4), (at 2, "a", 1)]) `shouldBe` False
        it "counts each key separately" $
            fst (run [(at 0, "a", 5), (at 1, "b", 5)]) `shouldBe` True
        it "refuses a cost bigger than what's left, keeping the rest" $ do
            fst (run [(at 0, "a", 2), (at 1, "a", 6)]) `shouldBe` False
            fst (run [(at 0, "a", 2), (at 1, "a", 6), (at 2, "a", 3)]) `shouldBe` True
        it "starts again once the window is over" $
            fst (run [(at 0, "a", 5), (at 3601, "a", 5)]) `shouldBe` True
        it "forgets keys whose window is over" $
            Map.keys (snd (run [(at 0, "a", 1), (at 3601, "b", 1)])) `shouldBe` ["b"]
        it "says how much is left, all of it for a new key or once the window is over" $ do
            let used = snd (run [(at 0, "a", 2)])
            left limit (at 1) "a" used `shouldBe` 3
            left limit (at 1) "b" used `shouldBe` 5
            left limit (at 3601) "a" used `shouldBe` 5

    describe "recently seen places" $ do
        let t0 = UTCTime (fromGregorian 2026 11 22) 0
            at secs = addUTCTime secs t0
            seen = rememberAt 3600 (at 0) ["p1", "p2"] Map.empty
        it "knows places it was told about" $
            (seenAt 3600 (at 10) "p1" seen, seenAt 3600 (at 10) "other" seen) `shouldBe` (True, False)
        it "forgets them after a while" $
            seenAt 3600 (at 3601) "p1" seen `shouldBe` False
        it "drops old ones when remembering new ones" $
            Map.keys (rememberAt 3600 (at 4000) ["p3"] seen) `shouldBe` ["p3"]

    describe "withKey" $ do
        it "hides the key when the request is shown, as in a logged error" $ do
            let req = withKey (PlacesKey "sekret-key") [] (parseRequest_ "https://places.googleapis.com")
            show req `shouldNotContain` "sekret-key"
        it "is needed: without it the key shows up" $
            show (setRequestHeaders [("X-Goog-Api-Key", "sekret-key")] (parseRequest_ "https://places.googleapis.com"))
                `shouldContain` "sekret-key"

    describe "isPhotoName" $ do
        it "accepts a photo resource name" $
            isPhotoName "places/ChIJ1/photos/AbC-1_x" `shouldBe` True
        it "rejects anything else" $
            mapM_
                ((`shouldBe` False) . isPhotoName)
                [ ""
                , "places/ChIJ1"
                , "places/ChIJ1/photos/"
                , "places/ChIJ1/photos/a/media"
                , "places/../photos/a"
                , "places/ChIJ1/photos/a?key=x"
                , "v1/places:searchNearby"
                ]

    describe "Loc JSON" $ do
        it "reads a real place" $
            eitherDecode "{\"latitude\":48.43,\"longitude\":-123.35}" `shouldBe` Right (Loc 48.43 (-123.35))
        it "rejects coordinates off the globe, and null" $
            mapM_
                (\body -> (eitherDecode body :: Either String Loc) `shouldSatisfy` either (const True) (const False))
                [ "{\"latitude\":500,\"longitude\":0}"
                , "{\"latitude\":0,\"longitude\":-180.5}"
                , "{\"latitude\":null,\"longitude\":0}"
                ]

    describe "Price" $ do
        it "is sent as the symbols the frontend shows" $
            map toJSON [minBound .. maxBound :: Price] `shouldBe` ["Free", "$", "$$", "$$$", "$$$$"]
        it "reads Yelp's symbols" $
            map priceFromSymbol ["$", "$$$$", "cheap"] `shouldBe` [Just Inexpensive, Just VeryExpensive, Nothing]

    -- Its full shape is pinned with the other responses, in Contract
    describe "Restaurant JSON" $ do
        it "sends null for missing details" $
            case toJSON ((plain Google "ChIJ2" (Loc 1 2)){name = "New Spot"}) of
                Object o -> (KM.lookup "photos" o, KM.lookup "rating" o) `shouldBe` (Just (Array mempty), Just Null)
                v -> expectationFailure ("not an object: " ++ show v)

    describe "isMatch" $ do
        it "is a match once two users in the session like it" $ withTestDb $ \conn -> do
            (s, [u1, u2]) <- sessionWith conn 2
            like conn u1 "a"
            isMatch conn s "a" `shouldReturn` False
            like conn u2 "a"
            isMatch conn s "a" `shouldReturn` True
        it "only counts the restaurant asked about" $ withTestDb $ \conn -> do
            (s, [u1, u2]) <- sessionWith conn 2
            mapM_ (like conn u1) ["a", "b"]
            like conn u2 "a"
            isMatch conn s "b" `shouldReturn` False
        it "ignores the same user liking twice" $ withTestDb $ \conn -> do
            (s, [u1, _]) <- sessionWith conn 2
            like conn u1 "a" >> like conn u1 "a"
            isMatch conn s "a" `shouldReturn` False
        it "does not count dislikes" $ withTestDb $ \conn -> do
            (s, [u1, u2]) <- sessionWith conn 2
            like conn u1 "a" >> dislike conn u2 "a"
            isMatch conn s "a" `shouldReturn` False
        it "uses the latest decision when a user changes their mind" $ withTestDb $ \conn -> do
            (s, [u1, u2]) <- sessionWith conn 2
            like conn u1 "a" >> dislike conn u2 "a" >> like conn u2 "a"
            isMatch conn s "a" `shouldReturn` True
        it "ignores likes from other sessions" $ withTestDb $ \conn -> do
            (s, [u1]) <- sessionWith conn 1
            (_, [other]) <- sessionWith conn 1
            like conn u1 "a" >> like conn other "a"
            isMatch conn s "a" `shouldReturn` False

    describe "joinSession" $ do
        it "gives a new person a new id" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            a <- joinOk conn s Nothing
            b <- joinOk conn s Nothing
            a `shouldNotBe` b
        it "keeps the id of someone coming back to the session" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            a <- joinOk conn s Nothing
            joinSession conn s (Just a) `shouldReturn` Just a
        it "doesn't let an id from another session in" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            (other, _) <- sessionWith conn 0
            a <- joinOk conn other Nothing
            b <- joinOk conn s (Just a)
            b `shouldNotBe` a
        it "treats an unknown id as a new person" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            stranger <- newUserId
            b <- joinOk conn s (Just stranger)
            b `shouldNotBe` stranger
        it "means a reload doesn't turn one person's like into a match" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            me <- joinOk conn s Nothing
            like conn me "a"
            me' <- joinOk conn s (Just me)
            like conn me' "a"
            isMatch conn s "a" `shouldReturn` False
        it "turns away new people once the session is full, but not returning ones" $ withTestDb $ \conn -> do
            (s, u : _) <- sessionWith conn maxPerSession
            joinSession conn s Nothing `shouldReturn` Nothing
            joinSession conn s (Just u) `shouldReturn` Just u

    describe "pruneInactiveFor" $ do
        let lastUse conn sid = query conn "SELECT active FROM session_activity WHERE session = ?" (Only sid) :: IO [Only Int]
            unusedFor conn sid secs = execute conn "UPDATE session_activity SET active = active - ? WHERE session = ?" (secs :: Int, sid)
            rowsOf conn sid table = query conn (fromString ("SELECT count(*) FROM " ++ table ++ " WHERE session = ?")) (Only sid) :: IO [Only Int]
            tables = ["users", "sessions", "session_vibes", "session_places", "session_activity"]
        it "deletes a session nobody has used for a day, whole, and keeps one in use" $ withTestDb $ \conn -> do
            (old, [o]) <- sessionWith conn 1
            (fresh, [f]) <- sessionWith conn 1
            forM_ [(old, o), (fresh, f)] $ \(sid, u) -> do
                like conn u "a"
                -- The place first: starting to swipe locks it
                setPlace conn sid (Just (Place "Here" (Loc 0 0)))
                _ <- setVibe conn sid []
                void (sessionLocation conn sid (Just (Loc 0 0)))
            unusedFor conn old 100000
            pruneInactiveFor conn 86400
            decidedBy conn o `shouldReturn` []
            decidedBy conn f `shouldReturn` ["a"]
            forM_ tables $ \table -> do
                rowsOf conn old table `shouldReturn` [Only 0]
                rowsOf conn fresh table `shouldReturn` [Only 1]
        it "keeps a session in use whole, though everyone in it joined over a day ago" $ withTestDb $ \conn -> do
            (sid, [a, b]) <- sessionWith conn 2
            like conn a "x" >> like conn b "x"
            execute_ conn "UPDATE users SET joined = joined - 100000"
            pruneInactiveFor conn 86400
            isMatch conn sid "x" `shouldReturn` True
        it "goes by the age of the rows of a session with no use recorded" $ withTestDb $ \conn -> do
            (old, [o]) <- sessionWith conn 1
            (fresh, [f]) <- sessionWith conn 1
            execute conn "UPDATE users SET joined = joined - 100000 WHERE userId = ?" (Only o)
            pruneInactiveFor conn 86400
            fmap session <$> getUser conn o `shouldReturn` Nothing
            fmap session <$> getUser conn f `shouldReturn` Just fresh
            rowsOf conn old "users" `shouldReturn` [Only 0]
        it "records use at most every few minutes" $ withTestDb $ \conn -> do
            (sid, [u]) <- sessionWith conn 1
            like conn u "a"
            [Only first] <- lastUse conn sid
            unusedFor conn sid 60
            like conn u "b"
            lastUse conn sid `shouldReturn` [Only (first - 60)]
            unusedFor conn sid touchEvery
            like conn u "c"
            lastUse conn sid >>= (`shouldSatisfy` all ((>= first) . fromOnly))
        it "counts joining, swiping, undoing, searching and changing the vibe or place as use" $ withTestDb $ \conn -> do
            (sid, [u]) <- sessionWith conn 1
            like conn u "a"
            let uses =
                    [ void (joinSession conn sid (Just u))
                    , like conn u "b"
                    , void (undoDecision conn (User u sid) "b")
                    , setPlace conn sid Nothing
                    , void (setVibe conn sid [])
                    , setCraving conn sid (Just "tacos")
                    , setCeiling conn sid Nothing
                    , void (sessionLocation conn sid (Just (Loc 0 0)))
                    , void (changeWanted conn sid [] (Just "ramen") Nothing)
                    ]
            forM_ uses $ \use -> do
                execute conn "UPDATE session_activity SET active = 0 WHERE session = ?" (Only sid)
                use
                lastUse conn sid >>= (`shouldSatisfy` all ((> 0) . fromOnly))
        it "records when sessions already in the database were last used, as the schema gains it" $ withConnection ":memory:" $ \conn -> do
            forM_ (zip [1 :: Int ..] (take 11 migrations)) $ \(version, steps) -> do
                mapM_ (execute_ conn) steps
                execute_ conn (fromString ("PRAGMA user_version = " ++ show version))
            sid <- newSessionId
            u <- newUserId
            execute conn "INSERT INTO users (userId, session, joined) VALUES (?, ?, 100)" (u, sid)
            execute conn "INSERT INTO session_vibes (session, chips, updated) VALUES (?, '', 250)" (Only sid)
            initSchema conn
            lastUse conn sid `shouldReturn` [Only 250]

    describe "matchesFor" $ do
        it "lists what this user and someone else in the session both liked" $ withTestDb $ \conn -> do
            (s, [me, friend, other]) <- sessionWith conn 3
            (_, [stranger]) <- sessionWith conn 1
            mapM_ (like conn me) ["a", "b", "c", "d"]
            like conn friend "a" >> like conn other "a" >> like conn other "b"
            dislike conn friend "c"
            like conn stranger "d"
            like conn friend "e" >> like conn other "e"
            matchesFor conn (User me s) `shouldReturn` ["a", "b"]
        it "includes a match someone else completed" $ withTestDb $ \conn -> do
            (s, [first, second]) <- sessionWith conn 2
            like conn first "a"
            matchesFor conn (User first s) `shouldReturn` []
            like conn second "a"
            matchesFor conn (User first s) `shouldReturn` ["a"]

    describe "parseFound" $ do
        it "reads each match's name, address and location" $
            parseEither parseFound foundResponse
                `shouldBe` Right
                    [ Found (Place "Fernwood" (Loc 48.43 (-123.34))) "Fernwood, Victoria, BC, Canada"
                    , Found (Place "Fernwood Inn" (Loc 48.432 (-123.341))) ""
                    ]
        it "treats no matches as none" $
            parseEither parseFound (object []) `shouldBe` Right []

    describe "where the group is eating" $ do
        let fernwood = Place "Fernwood" (Loc 48.43 (-123.34))
        it "is set, replaced and cleared" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            getPlace conn s `shouldReturn` Nothing
            setPlace conn s (Just fernwood)
            getPlace conn s `shouldReturn` Just fernwood
            setPlace conn s Nothing
            getPlace conn s `shouldReturn` Nothing
        it "is where the session searches from, over anyone's location" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            setPlace conn s (Just fernwood)
            sessionLocation conn s (Just (Loc 51.04 (-114.1))) `shouldReturn` Just (Loc 48.43 (-123.34))
        it "can't change once someone has started" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- sessionLocation conn s (Just (Loc 51.04 (-114.1)))
            setPlace conn s (Just fernwood)
            getPlace conn s `shouldReturn` Nothing

    describe "undoDecision" $ do
        it "forgets a nope, so the restaurant is undecided again" $ withTestDb $ \conn -> do
            (s, [me]) <- sessionWith conn 1
            dislike conn me "a"
            undoDecision conn (User me s) "a" `shouldReturn` Undone
            decidedBy conn me `shouldReturn` []
        it "forgets a like nobody else shares" $ withTestDb $ \conn -> do
            (s, [me, friend]) <- sessionWith conn 2
            like conn me "a" >> like conn friend "b" >> dislike conn friend "a"
            undoDecision conn (User me s) "a" `shouldReturn` Undone
            decidedBy conn me `shouldReturn` []
        it "keeps a like that's part of a match" $ withTestDb $ \conn -> do
            (s, [me, friend]) <- sessionWith conn 2
            like conn me "a" >> like conn friend "a"
            undoDecision conn (User me s) "a" `shouldReturn` AlreadyMatched
            decidedBy conn me `shouldReturn` ["a"]
        it "forgets a nope even on a restaurant others matched on" $ withTestDb $ \conn -> do
            (s, [me, friend, other]) <- sessionWith conn 3
            like conn friend "a" >> like conn other "a" >> dislike conn me "a"
            undoDecision conn (User me s) "a" `shouldReturn` Undone
        it "doesn't count a like from another session as a match" $ withTestDb $ \conn -> do
            (s, [me]) <- sessionWith conn 1
            (_, [stranger]) <- sessionWith conn 1
            like conn stranger "a" >> like conn me "a"
            undoDecision conn (User me s) "a" `shouldReturn` Undone
        it "has nothing to undo without a decision, so a repeat is harmless" $ withTestDb $ \conn -> do
            (s, [me]) <- sessionWith conn 1
            undoDecision conn (User me s) "a" `shouldReturn` NothingToUndo
            dislike conn me "a"
            undoDecision conn (User me s) "a" `shouldReturn` Undone
            undoDecision conn (User me s) "a" `shouldReturn` NothingToUndo
        prop "leaves the user's decisions as they were before the swipe it undoes" $ \(earlier :: [(Int, Bool)]) liked ->
            ioProperty $ withTestDb $ \conn -> do
                (s, [me]) <- sessionWith conn 1
                let others = [(fromString ("r" ++ show i), l) | (i, l) <- earlier, i /= 0]
                mapM_ (\(r, l) -> recordDecision conn (Decision me r l)) others
                before <- decidedBy conn me
                recordDecision conn (Decision me "r0" liked)
                outcome <- undoDecision conn (User me s) "r0"
                after <- decidedBy conn me
                pure (outcome === Undone .&&. after === before)

    describe "sessionMembers" $ do
        it "lists everyone in joining order with what they decided on" $ withTestDb $ \conn -> do
            (s, [a, b, c]) <- sessionWith conn 3
            (_, [other]) <- sessionWith conn 1
            like conn a "x" >> dislike conn a "y" >> like conn c "x" >> like conn other "z"
            sessionMembers conn s `shouldReturn` [(a, Set.fromList ["x", "y"]), (b, Set.empty), (c, Set.fromList ["x"])]

    describe "othersLiked" $ do
        it "lists what others in the session liked that this user hasn't decided on" $ withTestDb $ \conn -> do
            (s, [me, friend, other]) <- sessionWith conn 3
            (_, [stranger]) <- sessionWith conn 1
            like conn friend "a" >> like conn friend "b" >> dislike conn other "c" >> like conn other "a"
            like conn stranger "d"
            dislike conn me "b"
            othersLiked conn (User me s) `shouldReturn` ["a"]

    describe "Vibe" $ do
        it "turns the craving and chips into a text query" $ do
            queryTerms Nothing [Patio, Drinks, OpenNow] `shouldBe` "patio cocktails restaurant"
            queryTerms (Just "ramen") [Patio] `shouldBe` "ramen patio restaurant"
        it "tidies a craving, treating blank as none and refusing long ones" $ do
            craving "  spicy   ramen " `shouldBe` Right (Just "spicy ramen")
            craving "   " `shouldBe` Right Nothing
            craving (T.replicate 61 "a") `shouldSatisfy` either (const True) (const False)
        it "only takes the price ceilings on offer" $ do
            map (fmap ceilingDollars . ceilingOf) [20, 30, 40, 60] `shouldBe` map Just [20, 30, 40, 60]
            map ceilingOf [0, 25, 100] `shouldBe` [Nothing, Nothing, Nothing]
        it "asks Google for the levels a place under the ceiling could have" $ do
            let levels = fmap priceLevels . ceilingOf
            levels 20 `shouldBe` Just ["PRICE_LEVEL_INEXPENSIVE"]
            levels 30 `shouldBe` Just ["PRICE_LEVEL_INEXPENSIVE", "PRICE_LEVEL_MODERATE"]
            levels 40 `shouldBe` levels 30
            levels 60 `shouldBe` Just ["PRICE_LEVEL_INEXPENSIVE", "PRICE_LEVEL_MODERATE", "PRICE_LEVEL_EXPENSIVE"]
        it "keeps a place only when its whole range is within the ceiling" $ do
            let costing range = pho{priceRange = range}
                fits d range = maybe False (`fitsUnder` costing range) (ceilingOf d)
            fits 30 (Just (PriceRange 20 (Just 30) "CAD")) `shouldBe` True
            fits 30 (Just (PriceRange 10 (Just 20) "CAD")) `shouldBe` True
            fits 30 (Just (PriceRange 20 (Just 60) "CAD")) `shouldBe` False
            fits 60 (Just (PriceRange 100 Nothing "CAD")) `shouldBe` False
            fits 20 Nothing `shouldBe` True

        it "round trips chip ids" $
            map (chipFromId . chipId) allChips `shouldBe` map Just allChips

    describe "session vibe" $ do
        it "is empty and unlocked for a new session" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            getVibe conn s `shouldReturn` ([], False)
        it "keeps the latest chips anyone set" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- setVibe conn s [Patio]
            setVibe conn s [Drinks, Brunch, Drinks] `shouldReturn` ([Drinks, Brunch], False)
            getVibe conn s `shouldReturn` ([Drinks, Brunch], False)
        it "locks once someone starts swiping" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- setVibe conn s [Patio]
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            setVibe conn s [Brunch] `shouldReturn` ([Patio], True)

    describe "price ceiling" $ do
        it "is any price for a new session, and keeps the latest anyone set" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            getCeiling conn s `shouldReturn` Nothing
            setCeiling conn s (ceilingOf 30)
            fmap ceilingDollars <$> getCeiling conn s `shouldReturn` Just 30
            setCeiling conn s Nothing
            getCeiling conn s `shouldReturn` Nothing
        it "leaves the chips and craving alone" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- setVibe conn s [Patio]
            setCraving conn s (Just "ramen")
            setCeiling conn s (ceilingOf 20)
            getVibe conn s `shouldReturn` ([Patio], False)
            getCraving conn s `shouldReturn` Just "ramen"
        it "locks once someone starts swiping" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            setCeiling conn s (ceilingOf 20)
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            setCeiling conn s (ceilingOf 60)
            fmap ceilingDollars <$> getCeiling conn s `shouldReturn` Just 20

    describe "searching further" $ do
        it "starts at the default radius" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            sessionRadius conn s `shouldReturn` defaultRadius
        it "doubles the radius up to the maximum" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            widenSearch conn s 5000 `shouldReturn` 10000
            widenSearch conn s 10000 `shouldReturn` 20000
            widenSearch conn s 40000 `shouldReturn` maxRadius
            widenSearch conn s maxRadius `shouldReturn` maxRadius
        it "only widens one step when two people ask at once" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            _ <- widenSearch conn s 5000
            widenSearch conn s 5000 `shouldReturn` 10000
        it "knows what each person has already decided on" $ withTestDb $ \conn -> do
            (_, [me, friend]) <- sessionWith conn 2
            like conn me "a" >> dislike conn me "b" >> like conn friend "c"
            decidedBy conn me `shouldReturn` ["a", "b"]

    describe "sessionLocation" $ do
        it "uses the first location sent for everyone in the session" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            sessionLocation conn s (Just (Loc 48.43 (-123.35))) `shouldReturn` Just (Loc 48.43 (-123.35))
            sessionLocation conn s (Just (Loc 49.28 (-123.12))) `shouldReturn` Just (Loc 48.43 (-123.35))
        it "keeps each session's location separate" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            (other, _) <- sessionWith conn 0
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            sessionLocation conn other (Just (Loc 51.04 (-114.1))) `shouldReturn` Just (Loc 51.04 (-114.1))
        it "gives someone without a location the session's" $ withTestDb $ \conn -> do
            (s, _) <- sessionWith conn 0
            sessionLocation conn s Nothing `shouldReturn` Nothing
            _ <- sessionLocation conn s (Just (Loc 48.43 (-123.35)))
            sessionLocation conn s Nothing `shouldReturn` Just (Loc 48.43 (-123.35))

    describe "initSchema" $ do
        it "upgrades a database from before versioning, keeping likes and dropping stored restaurants" $
            withConnection ":memory:" $ \conn -> do
                execute_ conn "CREATE TABLE restaurants (id TEXT PRIMARY KEY, url TEXT, name Text, rating FLOAT, price TEXT, hours INTEGER, category TEXT, imagelink TEXT, latitude FLOAT, longitude FLOAT)"
                execute_ conn "CREATE TABLE users (userId TEXT, session TEXT)"
                execute_ conn "CREATE TABLE likes (userId TEXT, restaurantId TEXT)"
                execute_ conn "INSERT INTO likes VALUES ('u1', 'a'), ('u1', 'a'), ('u2', 'b')"
                initSchema conn
                query_ conn "SELECT userId, restaurantId, liked FROM decisions ORDER BY userId"
                    `shouldReturn` [("u1", "a", True), ("u2", "b", True) :: (String, String, Bool)]
                query_ conn "SELECT name FROM sqlite_master WHERE type = 'table' ORDER BY name"
                    `shouldReturn` [Only ("decisions" :: String), Only "session_activity", Only "session_places", Only "session_vibes", Only "sessions", Only "users"]
        it "can run more than once" $ withTestDb $ \conn ->
            initSchema conn `shouldReturn` ()
