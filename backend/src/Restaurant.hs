{-# LANGUAGE DeriveAnyClass #-}

-- | Restaurants as sent to the frontend. They come fresh from a source
-- | (Google Places, Yelp or OpenStreetMap) for each search and are not
-- | stored, since Google's and Yelp's terms only allow keeping ids.
module Restaurant (Restaurant (..), Source (..), Photo (..), PhotoSource (..), Author (..), Summary (..), Review (..), Loc (..), roughly, metres, RestaurantId (..), Price (..), PriceRange (..), priceRangeText, priceFromSymbol, maxMoreCategories) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)
import GHC.Generics (Generic)

data Loc = Loc
    { latitude :: Double
    , longitude :: Double
    }
    deriving stock (Eq, Generic, Show)
    deriving anyclass (ToJSON)

{- | Where, to the nearest hundredth of a degree (about a kilometre) as
48.44,-123.38: enough to tell cities apart in the logs but not homes.
-}
roughly :: Loc -> String
roughly (Loc lat lon) = hundredths lat ++ "," ++ hundredths lon
  where
    hundredths :: Double -> String
    hundredths x =
        let n = round (x * 100) :: Integer
            (whole, frac) = abs n `divMod` 100
         in (if n < 0 then "-" else "") ++ show whole ++ "." ++ (if frac < 10 then "0" else "") ++ show frac

{- | Only real places: anything else would become the session's location and
fail at every source, after counting against the search limits. aeson
reads null as NaN, so finite is checked too.
-}
instance FromJSON Loc where
    parseJSON = withObject "Loc" $ \o -> do
        lat <- o .: "latitude"
        lon <- o .: "longitude"
        let within limit x = not (isNaN x || isInfinite x) && abs x <= limit
        if within 90 lat && within 180 lon
            then pure (Loc lat lon)
            else fail "latitude must be within ±90 and longitude within ±180"

{- | A place's id at its source: Google's place id, Yelp's business id or
osm:<type>/<id>. Decisions are stored by it.
-}
newtype RestaurantId = RestaurantId Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON, FromField, ToField)

-- | How expensive a place is, shown as Free or $ to $$$$
data Price = Free | Inexpensive | Moderate | Expensive | VeryExpensive
    deriving stock (Bounded, Enum, Eq, Ord, Show)

instance ToJSON Price where
    toJSON = toJSON . priceSymbol

priceSymbol :: Price -> Text
priceSymbol = \case
    Free -> "Free"
    Inexpensive -> "$"
    Moderate -> "$$"
    Expensive -> "$$$"
    VeryExpensive -> "$$$$"

{- | What a meal costs a person, as Google says, in the place's own currency,
e.g. 20 to 30 CAD. No top end for ranges like "$100+".
-}
data PriceRange = PriceRange
    { rangeFrom :: Int
    , rangeTo :: Maybe Int
    , rangeCurrency :: Text
    }
    deriving stock (Eq, Show)

-- | As Google Maps shows it, e.g. "$20–30" or "€100+"
priceRangeText :: PriceRange -> Text
priceRangeText (PriceRange from to currency) =
    symbol <> T.pack (show from) <> maybe "+" (("–" <>) . T.pack . show) to
  where
    symbol
        | currency `elem` ["USD", "CAD", "AUD", "NZD", "MXN"] = "$"
        | currency == "EUR" = "€"
        | currency == "GBP" = "£"
        | currency == "JPY" = "¥"
        | otherwise = currency <> " "

-- | From the symbols Yelp uses, "$" to "$$$$"
priceFromSymbol :: Text -> Maybe Price
priceFromSymbol t = lookup t [(priceSymbol p, p) | p <- [minBound .. maxBound]]

-- | Distance in metres, flat approximation that is fine within 50km
metres :: Loc -> Loc -> Double
metres (Loc lat lon) (Loc lat' lon') =
    let dy = (lat' - lat) * 111320
        dx = (lon' - lon) * 111320 * cos (lat * pi / 180)
     in sqrt (dx * dx + dy * dy)

-- | Who took a photo, which has to be shown with it
data Author = Author
    { authorName :: Text
    , authorUri :: Maybe Text
    }
    deriving stock (Eq, Show)

-- | Where a restaurant came from, which decides the attribution shown
data Source = Google | Yelp | OpenStreetMap
    deriving stock (Eq, Show)

data PhotoSource
    = {- | Google's resource name, places/<place>/photos/<photo>, fetched
      through /photo so the key stays on the server. Expires, so it is
      only good for the session that searched.
      -}
      GooglePhoto Text
    | -- | A public image url
      PhotoUrl Text
    deriving stock (Eq, Show)

data Photo = Photo
    { photoSource :: PhotoSource
    , photoAuthor :: Maybe Author
    }
    deriving stock (Eq, Show)

-- | A few sentences about the place
data Summary = Summary
    { summaryText :: Text
    , summaryDisclosure :: Maybe Text
    -- ^ Google asks for this to be shown with its AI summaries, e.g. "Summarized with Gemini"
    }
    deriving stock (Eq, Show)

-- | What a visitor wrote about the place
data Review = Review
    { reviewAuthor :: Author
    , reviewRating :: Maybe Double
    , reviewText :: Text
    , reviewWhen :: Maybe Text
    -- ^ As Google words it, e.g. "a month ago"
    }
    deriving stock (Eq, Show)

-- | How many categories to send after the main one, to keep cards uncluttered
maxMoreCategories :: Int
maxMoreCategories = 2

data Restaurant = Restaurant
    { source :: Source
    , restaurantId :: RestaurantId
    , name :: Text
    , url :: Maybe Text
    -- ^ The place's page on the source, e.g. Google Maps
    , rating :: Maybe Double
    , price :: Maybe Price
    -- ^ \$ to $$$$
    , priceRange :: Maybe PriceRange
    -- ^ What a meal costs, e.g. "$20–30", shown instead of the price when known
    , category :: Maybe Text
    , moreCategories :: [Text]
    -- ^ Other kinds of place it is, e.g. "Bar" for a pub that's mostly a restaurant
    , photos :: [Photo]
    -- ^ The first is shown on the card first
    , summary :: Maybe Summary
    , reviews :: [Review]
    -- ^ A few, which the summary was drawn from
    , traits :: [(Text, Bool)]
    {- ^ What the source says about the chips, by chip id: true when the place
    has it, false when the source says it doesn't. Left out when it's silent.
    -}
    , location :: Loc
    , address :: Maybe Text
    -- ^ Short, e.g. "123 Main St"
    , openNow :: Maybe Bool
    -- ^ Nothing when the source doesn't say
    , distance :: Maybe Double
    -- ^ Metres from where the search was centred, filled in by the search
    , opening :: Maybe Text
    -- ^ When it next closes or opens, in its own time, e.g. "Open until 9:30 PM"
    , hours :: [Text]
    -- ^ The week's opening hours, a line a day, starting today
    }
    deriving stock (Eq, Show)

instance ToJSON Restaurant where
    toJSON r =
        object
            [ "source" .= sourceName (source r)
            , "id" .= restaurantId r
            , "name" .= name r
            , "url" .= url r
            , "rating" .= rating r
            , "price" .= ((priceRangeText <$> priceRange r) <|> priceSymbol <$> price r)
            , "category" .= category r
            , "moreCategories" .= moreCategories r
            , "address" .= address r
            , "openNow" .= openNow r
            , "opening" .= opening r
            , "hours" .= hours r
            , "distance" .= fmap (round @Double @Int) (distance r)
            , "photos" .= map photoJSON (photos r)
            , "summary" .= fmap (\s -> object ["text" .= summaryText s, "disclosure" .= summaryDisclosure s]) (summary r)
            , "reviews" .= map reviewJSON (reviews r)
            , "confirmed" .= [chip | (chip, True) <- traits r]
            ]
      where
        sourceName :: Source -> Text
        sourceName = \case
            Google -> "google"
            Yelp -> "yelp"
            OpenStreetMap -> "openstreetmap"
        photoJSON p =
            object $
                ("author" .= fmap authorJSON (photoAuthor p)) : case photoSource p of
                    GooglePhoto n -> ["name" .= n]
                    PhotoUrl u -> ["url" .= u]
        reviewJSON v =
            object
                [ "author" .= authorJSON (reviewAuthor v)
                , "rating" .= reviewRating v
                , "text" .= reviewText v
                , "when" .= reviewWhen v
                ]
        authorJSON a = object ["name" .= authorName a, "uri" .= authorUri a]
