{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Sign short-lived browser pageviews locally. No request is sent to Spaghetti here.
module Analytics (Analytics, load, script, tokenEndpoint) where

import Control.Exception (IOException, try)
import Data.Aeson (Value (..), decodeStrict', encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as BS
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Log (logWarn)
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Middleware, Request)
import Network.Wai qualified as W
import Spaghetti.PageToken qualified as Token
import System.Environment (lookupEnv)
import Text.Blaze.Html5 ((!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A


site :: Text
site = "9d063237-063e-441f-8905-17d8c36dd03c"


data Analytics = Analytics
    { signer :: Token.Signer
    , quota :: IORef (Word64, Int)
    }


-- Keep the private key out of the printable server configuration.
load :: IO (Maybe Analytics)
load = do
    key <- lookupEnv "ROCHA_SPAGHETTI_SIGNING_KEY"
    case key >>= Token.signer . T.strip . T.pack of
        Nothing -> do
            logWarn "Analytics disabled: ROCHA_SPAGHETTI_SIGNING_KEY is missing or invalid"
            pure Nothing
        Just signer -> Just . Analytics signer <$> newIORef (0, 0)


issue :: Analytics -> Text -> IO (Maybe Text)
issue analytics path =
    try @IOException (Token.issue analytics.signer site path) >>= \case
        Left _ -> pure Nothing
        Right token -> pure token


-- | Only include a tracker when a signed initial pageview is available.
script :: Maybe Analytics -> Request -> IO H.Html
script (Just analytics) req
    | production req
    , W.requestMethod req == HTTP.methodGet
    , Right path <- decodeUtf8' (W.rawPathInfo req) =
        maybe mempty tag <$> issue analytics path
    where
        tag token =
            H.script ""
                ! A.defer "defer"
                ! H.customAttribute "crossorigin" "anonymous"
                ! H.customAttribute "referrerpolicy" "no-referrer"
                ! A.src "https://spaghetti-analytics.fly.dev/s.js?v=2"
                ! H.dataAttribute "site" (H.textValue site)
                ! H.dataAttribute "token" (H.textValue token)
                ! H.dataAttribute "token-url" "/spaghetti/token"
script _ _ = pure mempty


header :: Request -> HTTP.HeaderName -> Maybe BS.ByteString
header req name =
    case [value | (key, value) <- W.requestHeaders req, key == name] of
        [value] -> Just value
        _ -> Nothing


production :: Request -> Bool
production req =
    header req "Host" == Just "christianrocha.com"
        && (W.isSecure req || header req "X-Forwarded-Proto" == Just "https")
        && not (any ignored (W.requestHeaders req))
    where
        ignored (name, value)
            | name == "User-Agent" = "healthcheck" `BS.isInfixOf` lower
            | name `elem` ["Purpose", "Sec-Purpose", "X-Purpose", "X-Moz"] =
                any (`BS.isInfixOf` lower) ["prefetch", "prerender", "preview"]
            | otherwise = False
            where
                lower = BS.map toLower value


{-| Handle SPA navigation before request logging or redirects. Never echo
the request body, headers or validation errors to the caller.
-}
tokenEndpoint :: Maybe Analytics -> Middleware
tokenEndpoint analytics app req respond
    | W.rawPathInfo req /= "/spaghetti/token" = app req respond
    | W.requestMethod req /= HTTP.methodPost = reject HTTP.status405
    | not (production req) || header req "Origin" /= Just "https://christianrocha.com" = reject HTTP.status403
    | not (BS.null (W.rawQueryString req)) = reject HTTP.status400
    | not json = reject HTTP.status415
    | Just enabled <- analytics = do
        allowed <- reserve enabled
        if allowed
            then
                readPath req >>= \case
                    Left status -> reject status
                    Right path ->
                        issue enabled path >>= \case
                            Just token -> reply HTTP.ok200 (object ["token" .= token])
                            Nothing -> reject HTTP.status400
            else reject HTTP.status429
    | otherwise = reject HTTP.status503
    where
        json = case header req "Content-Type" of
            Just value -> BS.map toLower (BS.takeWhile (/= ';') value) == "application/json"
            Nothing -> False
        reject status = reply status (object [])
        reply status payload =
            respond $ W.responseLBS status [(HTTP.hCacheControl, "private, no-store"), (HTTP.hContentType, "application/json")] (encode payload)


-- A machine-wide signing budget avoids collecting any visitor identifiers.
reserve :: Analytics -> IO Bool
reserve analytics = do
    second <- (`div` 1_000_000_000) <$> getMonotonicTimeNSec
    atomicModifyIORef' analytics.quota $ \(start, count) ->
        if second > start
            then ((second, 1), True)
            else if count < 100 then ((start, count + 1), True) else ((start, count), False)


-- Bound the body even if the request is chunked or has no Content-Length.
readPath :: Request -> IO (Either HTTP.Status Text)
readPath req = readChunks 4096 []
    where
        readChunks remaining chunks = do
            chunk <- W.getRequestBodyChunk req
            if BS.null chunk
                then pure $ parsePath (BS.concat (reverse chunks))
                else
                    if BS.length chunk > remaining
                        then pure (Left HTTP.status413)
                        else readChunks (remaining - BS.length chunk) (chunk : chunks)

        parsePath body =
            case decodeStrict' body of
                Just (Object fields)
                    | KM.size fields == 1
                    , Just (String path) <- KM.lookup "path" fields ->
                        Right path
                _ -> Left HTTP.status400
