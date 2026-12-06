-- | The server's own messages. On Cloud Run they're JSON lines, which
-- Cloud Logging reads as entries with a severity that can be filtered on;
-- locally they're plain lines.
module Log (
    Severity (..),
    Logger,
    Fields,
    FieldLogger,
    LogFormat (..),
    newLogger,
    newFieldLogger,
    renderPlain,
    renderJson,
    quoted,
) where

import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy.Char8 qualified as L8
import Data.Text (Text)
import Data.Text qualified as T
import System.IO (hFlush, hPutStrLn, stderr, stdout)

data Severity = Info | Warning | Error
    deriving stock (Eq, Show)

-- | Log a message at a severity
type Logger = Severity -> String -> IO ()

{- | Named values logged beside a message. The names are the server's own
and never "severity", "message", "time", "httpRequest" or anything starting
with "logging.googleapis.com/", which Cloud Logging reads specially. The
values may be client-supplied, so they are quoted (plain) or encoded (JSON).
-}
type Fields = [(Text, Text)]

-- | Log a message with fields, so entries can be grouped by message and filtered by field
type FieldLogger = Severity -> Text -> Fields -> IO ()

data LogFormat = Plain | Json
    deriving stock (Eq, Show)

newLogger :: LogFormat -> Logger
newLogger fmt severity msg = newFieldLogger fmt severity (T.pack msg) []

newFieldLogger :: LogFormat -> FieldLogger
newFieldLogger Plain severity msg fields = hPutStrLn stderr (T.unpack (renderPlain severity msg fields))
newFieldLogger Json severity msg fields = do
    L8.putStrLn (encode (renderJson severity msg fields))
    hFlush stdout

-- | @Warning: message key="value" key="value"@, Info without the prefix
renderPlain :: Severity -> Text -> Fields -> Text
renderPlain severity msg fields = T.unwords ((prefix <> msg) : [k <> "=" <> quoted v | (k, v) <- fields])
  where
    prefix = case severity of
        Info -> ""
        s -> T.pack (show s) <> ": "

{- | A value in double quotes, with @"@ and @\\@ escaped. Newlines and other
control characters become spaces, so one entry stays on one line. Other
text, UTF-8 included, is left as it is.
-}
quoted :: Text -> Text
quoted v = "\"" <> T.concatMap escape v <> "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | c < ' ' || c == '\DEL' = " "
    escape c = T.singleton c

-- | Cloud Logging reads severity and message of a JSON line; the rest goes in jsonPayload
renderJson :: Severity -> Text -> Fields -> Value
renderJson severity msg fields =
    object (["severity" .= name severity, "message" .= msg] <> [Key.fromText k .= v | (k, v) <- fields])
  where
    name :: Severity -> Text
    name Info = "INFO"
    name Warning = "WARNING"
    name Error = "ERROR"
