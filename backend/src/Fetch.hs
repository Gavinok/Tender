-- | Calling the restaurant sources' JSON APIs
module Fetch (FetchError (..), describeFetchError, fetchJSON) where

import Control.Exception (try)
import Data.Aeson (Value, eitherDecode)
import Data.Aeson.Types qualified as AT
import Data.ByteString.Char8 qualified as S8
import Data.ByteString.Lazy.Char8 qualified as L8
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), host, path, responseStatus, responseTimeoutMicro)
import Network.HTTP.Simple (Request, getResponseBody, getResponseStatusCode, httpLBS, setRequestResponseTimeout)
import Network.HTTP.Types.Status (statusCode)

{- | Never log this with show: an Unreachable shows the whole request,
including a query string with people's coordinates. Use describeFetchError.
-}
data FetchError
    = -- | The request never got a response
      Unreachable HttpException
    | -- | A non 200 status and the body that came with it
      BadStatus Int L8.ByteString
    | -- | The body was not what we expected
      ParseError String
    deriving stock (Show)

{- | Send the request and decode a 200 response, giving up after the given
number of seconds. Network failures and timeouts are returned rather than
thrown, so a slow source fails over to the next one instead of holding up
the search for http-client's default 30 seconds.
-}
fetchJSON :: Int -> (Value -> AT.Parser a) -> Request -> IO (Either FetchError a)
fetchJSON seconds parser req = do
    result <- try (httpLBS (setRequestResponseTimeout (responseTimeoutMicro (seconds * 1000000)) req))
    pure $ case result of
        Left (e :: HttpException) -> Left (Unreachable e)
        Right resp -> case getResponseStatusCode resp of
            200 -> either (Left . ParseError) Right $ do
                v <- eitherDecode (getResponseBody resp)
                AT.parseEither parser v
            code -> Left (BadStatus code (getResponseBody resp))

{- | A failure fit for the logs. Never the request's query string, headers
(the Places key) or body, nor an error page that could echo them back: the
kind of exception, the host and path, a status, and a short start of what
came back.
-}
describeFetchError :: FetchError -> String
describeFetchError (Unreachable e) = case e of
    HttpExceptionRequest req content ->
        kind content ++ " calling " ++ S8.unpack (host req) ++ S8.unpack (path req)
    -- The address is left out; the constructor is the whole story
    InvalidUrlException _ _ -> "InvalidUrlException"
  where
    kind (StatusCodeException resp _) = "StatusCodeException " ++ show (statusCode (responseStatus resp))
    kind (ConnectionFailure inner) = "ConnectionFailure: " ++ cap 200 (oneLine (show inner))
    kind content = takeWhile (\c -> c /= ' ' && c /= '(') (show content)
describeFetchError (BadStatus code body) = "status " ++ show code ++ ": " ++ cap 200 (oneLine (L8.unpack (L8.take 201 body)))
describeFetchError (ParseError msg) = "parse error: " ++ cap 300 (oneLine msg)

oneLine :: String -> String
oneLine = map (\c -> if c == '\n' || c == '\r' then ' ' else c)

cap :: Int -> String -> String
cap n s = if length s > n then take n s ++ "..." else s
