{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

{-| Count pageviews in Spaghetti Analytics.

Reporting happens after the response has been sent, off the request path, and
is disabled when no API key is configured.
-}
module Analytics (
    Analytics,
    loadAnalytics,
    countPageviews,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkFinally)
import Control.Exception (try)
import Control.Monad (guard, void, when)
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.Aeson (encode, object, (.=))
import Data.ByteArray.Encoding (Base (..), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, isDigit)
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.IP (fromSockAddr)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.UUID.Types (fromText, toASCIIBytes)
import Network.HTTP.Client qualified as HC
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (Header, HeaderName, Status, methodGet, methodPost, statusIsServerError, statusIsSuccessful)
import Network.HTTP.Types.URI (encodePathSegments)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.Wai (Middleware)
import Network.Wai qualified as W
import System.Environment (lookupEnv)
import System.Environment.MrEnv (envAsString)
import System.Random (randomIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)


defaultBaseUrl :: String
defaultBaseUrl = "https://spaghetti-analytics.fly.dev"


siteId :: String
siteId = "9d063237-063e-441f-8905-17d8c36dd03c"


maxInFlight :: Int
maxInFlight = 32


{-| Pageview reporting state, loaded once at startup. The key has no 'Show'
instance and is never logged.
-}
data Analytics = Analytics
    { apiKey :: ByteString
    , baseRequest :: HC.Request
    , manager :: HC.Manager
    , inFlight :: IORef Int
    }


{-| Load the analytics configuration from the environment. Returns 'Nothing'
without logging when @<prefix>SPAGHETTI_API_KEY@ is unset or blank.
-}
loadAnalytics :: String -> IO (Maybe Analytics)
loadAnalytics prefix =
    lookupEnv (prefix <> "SPAGHETTI_API_KEY") >>= \case
        Just key
            | not (T.null (T.strip (T.pack key))) ->
                envAsString (prefix <> "SPAGHETTI_URL") defaultBaseUrl
                    >>= \baseUrl ->
                        loadAnalyticsWith baseUrl (encodeUtf8 (T.strip (T.pack key)))
        _ -> pure Nothing


loadAnalyticsWith :: String -> ByteString -> IO (Maybe Analytics)
loadAnalyticsWith baseUrl key =
    (try (HC.parseRequest (endpointFor baseUrl)) :: IO (Either HC.HttpException HC.Request))
        >>= \case
            Left _ -> pure Nothing
            Right request ->
                newTlsManagerWith managerSettings
                    >>= \manager ->
                        Just . Analytics key (prepareRequest request) manager <$> newIORef 0


endpointFor :: String -> String
endpointFor baseUrl = baseUrl <> "/api/v1/sites/" <> siteId <> "/events"


prepareRequest :: HC.Request -> HC.Request
prepareRequest request =
    request
        { HC.redirectCount = 0
        , HC.method = methodPost
        }


managerSettings :: HC.ManagerSettings
managerSettings =
    HC.managerSetInsecureProxy HC.noProxy
        $ HC.managerSetSecureProxy HC.noProxy
        $ tlsManagerSettings
            { HC.managerResponseTimeout = HC.responseTimeoutMicro 1_300_000
            , HC.managerRetryableException = const False
            }


{-| Middleware that reports pageviews after the response has been sent.
@Nothing@ is a no-op.
-}
countPageviews :: Maybe Analytics -> Middleware
countPageviews Nothing = id
countPageviews (Just analytics) = countPageviewsWith analytics


countPageviewsWith :: Analytics -> Middleware
countPageviewsWith analytics app req respond =
    app req $ \response ->
        respond response >>= \result ->
            when (isPageview req response) (dispatch analytics req) >> pure result


isPageview :: W.Request -> W.Response -> Bool
isPageview req response =
    W.requestMethod req == methodGet
        && isSiteHost req
        && statusIsSuccessful (W.responseStatus response)
        && isHtmlResponse (W.responseHeaders response)
        && not (isBackgroundRequest req)


isSiteHost :: W.Request -> Bool
isSiteHost req =
    maybe False ((== "christianrocha.com") . hostName . decodeUtf8With lenientDecode) (headerValue req "Host")
    where
        hostName = T.takeWhile (/= ':') . T.toLower . T.strip


isHtmlResponse :: [Header] -> Bool
isHtmlResponse headers =
    maybe False ((== "text/html") . mediaType . decodeUtf8With lenientDecode) (lookup "Content-Type" headers)
    where
        mediaType = T.toLower . T.strip . T.takeWhile (/= ';')


isBackgroundRequest :: W.Request -> Bool
isBackgroundRequest req =
    any (hasBackgroundToken . decodeUtf8With lenientDecode) (purposeValues req)
    where
        purposeNames = ["Purpose", "Sec-Purpose", "X-Purpose", "X-Moz"]

        purposeValues request =
            [ value
            | (name, value) <- W.requestHeaders request
            , name `elem` purposeNames
            ]

        backgroundTokens = ["prefetch", "prerender", "preview"]

        hasBackgroundToken value =
            let
                lower = T.toLower value
            in
                any (`T.isInfixOf` lower) backgroundTokens


headerValue :: W.Request -> HeaderName -> Maybe ByteString
headerValue req name = lookup name (W.requestHeaders req)


dispatch :: Analytics -> W.Request -> IO ()
dispatch analytics req =
    acquire analytics.inFlight >>= \case
        True ->
            void $
                forkFinally
                    (timeout 3_000_000 (sendEvent analytics req))
                    (\_ -> release analytics.inFlight)
        False -> pure ()


acquire :: IORef Int -> IO Bool
acquire ref =
    atomicModifyIORef' ref $ \count ->
        if count >= maxInFlight
            then (count, False)
            else (count + 1, True)


release :: IORef Int -> IO ()
release ref = atomicModifyIORef' ref (\count -> (count - 1, ()))


sendEvent :: Analytics -> W.Request -> IO ()
sendEvent analytics req =
    maybe (pure ()) (sendEventFor analytics) (pageviewFor req)


sendEventFor :: Analytics -> Pageview -> IO ()
sendEventFor analytics pageview =
    randomIO >>= \eventId ->
        attempt analytics (Event (toASCIIBytes eventId) (encodeEvent pageview))


-- | One pageview event, with an id and body that are stable across retries.
data Event = Event
    { eventId :: ByteString
    , eventBody :: ByteString
    }


attempt :: Analytics -> Event -> IO ()
attempt analytics event =
    attemptOnce analytics event >>= \case
        Left _ -> retry
        Right status
            | statusIsServerError status -> retry
            | otherwise -> pure ()
    where
        retry = void (attemptOnce analytics event)


attemptOnce :: Analytics -> Event -> IO (Either HC.HttpException Status)
attemptOnce analytics event =
    currentTimestamp >>= \timestamp ->
        try $
            HC.withResponse
                (signedRequest analytics event timestamp)
                analytics.manager
                (pure . HC.responseStatus)


signedRequest :: Analytics -> Event -> ByteString -> HC.Request
signedRequest analytics event timestamp =
    analytics.baseRequest
        { HC.requestHeaders =
            [ ("Content-Type", "application/json")
            , ("Authorization", "Bearer " <> analytics.apiKey)
            , ("Idempotency-Key", event.eventId)
            , ("X-Spaghetti-Timestamp", timestamp)
            , ("X-Spaghetti-Signature", signatureFor analytics.apiKey event timestamp)
            ]
        , HC.requestBody = HC.RequestBodyBS event.eventBody
        }


signatureFor :: ByteString -> Event -> ByteString -> ByteString
signatureFor key event timestamp =
    convertToBase Base64URLUnpadded (hmacGetDigest (hmac key content :: HMAC SHA256))
    where
        content =
            BS.intercalate
                "\n"
                [ "spaghetti/v1"
                , BS.pack siteId
                , event.eventId
                , timestamp
                , event.eventBody
                ]


currentTimestamp :: IO ByteString
currentTimestamp =
    (\now -> BS.pack (show (floor now :: Integer))) <$> getPOSIXTime


data Pageview = Pageview
    { path :: Text
    , ip :: Text
    , userAgent :: Text
    , referrer :: Maybe Text
    }


pageviewFor :: W.Request -> Maybe Pageview
pageviewFor req =
    ipFor req <&> \address ->
        Pageview
            { path = requestPath (W.pathInfo req)
            , ip = address
            , userAgent = userAgentFor req
            , referrer = referrerFor req
            }


encodeEvent :: Pageview -> ByteString
encodeEvent pageview =
    LBS.toStrict
        $ encode
        $ object
        $ [ "path" .= pageview.path
          , "ip" .= pageview.ip
          , "user_agent" .= pageview.userAgent
          ]
            <> maybe [] (\referrer -> ["referrer" .= referrer]) pageview.referrer


ipFor :: W.Request -> Maybe Text
ipFor req =
    T.pack . show <$> (flyClientIp req <|> peerIp req)
    where
        flyClientIp request =
            headerValue request "Fly-Client-IP"
                >>= readMaybe . T.unpack . T.strip . decodeUtf8With lenientDecode

        peerIp = fmap fst . fromSockAddr . W.remoteHost


userAgentFor :: W.Request -> Text
userAgentFor req =
    maybe "" (decodeUtf8With lenientDecode) (headerValue req "User-Agent")


referrerFor :: W.Request -> Maybe Text
referrerFor req =
    headerValue req "Referer"
        >>= parseReferrer . T.strip . decodeUtf8With lenientDecode


parseReferrer :: Text -> Maybe Text
parseReferrer value =
    parseURI (T.unpack value) >>= \uri ->
        if allowedScheme uri.uriScheme
            then stripAuthority uri
            else Nothing
    where
        allowedScheme scheme = T.toLower (T.pack scheme) `elem` ["http:", "https:"]


stripAuthority :: URI -> Maybe Text
stripAuthority uri =
    uri.uriAuthority >>= \authority ->
        guard (not (null authority.uriRegName))
            >> pure (T.pack (uri.uriScheme <> "//" <> authority.uriRegName <> authority.uriPort))


requestPath :: [Text] -> Text
requestPath segments =
    case segments of
        [] -> "/"
        _ -> decodeUtf8 (LBS.toStrict (toLazyByteString (encodePathSegments (map redactSegment segments))))


redactSegment :: Text -> Text
redactSegment segment
    | privateSegment segment = "redacted"
    | otherwise = segment


privateSegment :: Text -> Bool
privateSegment segment =
    isJust (fromText segment)
        || T.isInfixOf "@" segment
        || any looksSecret (T.splitOn "-" segment)
    where
        looksSecret part =
            T.length part >= 16
                && T.all isAlphaNum part
                && T.any isDigit part
