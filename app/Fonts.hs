{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

{-| Serve the site's fonts from the same origin.

The fonts live in a private Tigris bucket. At startup the server fetches
every allowlisted font into memory and serves it under @\/fonts\/@. When no
credentials are configured, @\/fonts\/*@ returns 404 and the CSS falls back
to system fonts.
-}
module Fonts (
    FontCache,
    fontFiles,
    loadFonts,
    serveFont,
) where

import Conduit (runConduit, sinkLazy, (.|))
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (SomeException, displayException, try)
import Control.Monad.IO.Class (MonadIO)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Log (logInfo, logWarn)
import Network.HTTP.Client (HttpException (..))
import Network.HTTP.Types (notFound404, status304)
import Network.Minio (
    ConnectInfo,
    MinioErr (..),
    defaultGetObjectOptions,
    fromAWSEnv,
    getObject,
    gorObjectStream,
    runMinio,
    setCreds,
    setRegion,
 )
import System.Environment.MrEnv (envAsString)
import System.FilePath (takeExtension)
import Web.Scotty.Trans qualified as S


{-| The font files the site may serve, as object keys in the bucket and as
paths under @\/fonts\/@. Keep in sync with @css\/fonts.scss@.
-}
fontFiles :: [FilePath]
fontFiles =
    [ "sectra/GT-Sectra-Display-Medium.woff2"
    , "sectra/GT-Sectra-Display-Medium.woff"
    , "sectra/GT-Sectra-Display-Medium.ttf"
    , "sectra/GT-Sectra-Display-Medium-Italic.woff2"
    , "sectra/GT-Sectra-Display-Medium-Italic.woff"
    , "sectra/GT-Sectra-Display-Medium-Italic.ttf"
    , "linear-sans/linearsans-regular-webfont.woff2"
    , "linear-sans/linearsans-regular-webfont.woff"
    , "linear-sans/linearsans-italic-webfont.woff2"
    , "linear-sans/linearsans-italic-webfont.woff"
    , "linear-sans/linearsans-bold-webfont.woff2"
    , "linear-sans/linearsans-bold-webfont.woff"
    , "linear-sans/linearsans-bold-italic-webfont.woff2"
    , "linear-sans/linearsans-bold-italic-webfont.woff"
    , "gt-pantheon/GT-Pantheon-VF.woff2"
    , "gt-pantheon/GT-Pantheon-Italic-VF.woff2"
    , "jetbrains-mono/JetBrainsMono-VF.woff2"
    , "jetbrains-mono/JetBrainsMono-Italic-VF.woff2"
    ]


-- | A font held in memory, with its content type and ETag computed once.
data CachedFont = CachedFont
    { bytes :: LBS.ByteString
    , contentType :: Text
    , etag :: Text
    }


-- | Fonts loaded at startup, keyed by their path under @\/fonts\/@.
type FontCache = Map FilePath CachedFont


{-| Fetch every allowlisted font from the bucket into memory.

Logs a single line and returns an empty cache when @AWS_ACCESS_KEY_ID@ and
@AWS_SECRET_ACCESS_KEY@ aren't both set. Individual failures are logged and
the affected fonts are simply missing from the cache. Credential values are
never logged.
-}
loadFonts :: String -> IO FontCache
loadFonts prefix = do
    bucket <- T.pack <$> envAsString (prefix <> "FONTS_BUCKET") "rocha-fonts"
    endpoint <- envAsString (prefix <> "FONTS_ENDPOINT") "https://fly.storage.tigris.dev"
    fromAWSEnv >>= \case
        Nothing -> do
            logInfo "Fonts not loaded: AWS_ACCESS_KEY_ID/AWS_SECRET_ACCESS_KEY aren't set, /fonts/* will return 404"
            pure Map.empty
        Just creds -> do
            let
                ci = setCreds creds $ setRegion "auto" (fromString endpoint :: ConnectInfo)
            loaded <- mapConcurrently (fetchFont ci bucket) fontFiles
            let
                cache = Map.fromList (catMaybes loaded)
            logInfo $
                "Loaded "
                    <> show (Map.size cache)
                    <> " of "
                    <> show (length fontFiles)
                    <> " fonts from "
                    <> T.unpack bucket
            pure cache


fetchFont :: ConnectInfo -> Text -> FilePath -> IO (Maybe (FilePath, CachedFont))
fetchFont ci bucket path = do
    result <- try $ runMinio ci $ do
        resp <- getObject bucket (T.pack path) defaultGetObjectOptions
        runConduit $ gorObjectStream resp .| sinkLazy
    case result of
        Left (err :: SomeException) -> failed (displayException err)
        Right (Left err) -> failed (describeError err)
        Right (Right bytes) ->
            pure $ Just (path, CachedFont bytes (contentTypeFor path) (etagFor bytes))
    where
        failed reason = do
            logWarn ("Couldn't load font " <> path <> ": " <> reason)
            pure Nothing


{-| Describe a Minio error without echoing the signed request, whose
Authorization header carries the access key.
-}
describeError :: MinioErr -> String
describeError = \case
    MErrHTTP (HttpExceptionRequest _ content) -> "HTTP error: " <> show content
    err -> show err


contentTypeFor :: FilePath -> Text
contentTypeFor path = case takeExtension path of
    ".woff2" -> "font/woff2"
    ".woff" -> "font/woff"
    ".ttf" -> "font/ttf"
    _ -> "application/octet-stream"


-- | A strong ETag: the quoted SHA256 hex of the font's bytes.
etagFor :: LBS.ByteString -> Text
etagFor bytes = "\"" <> T.pack (show (hashlazy bytes :: Digest SHA256)) <> "\""


{-| Serve an allowlisted font from memory, or 404. Honors If-None-Match
with 304.
-}
serveFont :: (MonadIO m) => FontCache -> S.ActionT m ()
serveFont cache = do
    path <- T.unpack <$> S.pathParam "1"
    case Map.lookup path cache of
        Nothing -> S.status notFound404
        Just font -> do
            S.setHeader "Cache-Control" "public, max-age=31536000, immutable"
            S.setHeader "ETag" (TL.fromStrict font.etag)
            ifNoneMatch <- S.header "If-None-Match"
            if maybe False (matches font.etag . TL.toStrict) ifNoneMatch
                then S.status status304
                else do
                    S.setHeader "Content-Type" (TL.fromStrict font.contentType)
                    S.raw font.bytes


{-| If-None-Match uses weak comparison: a @W\/@ prefix is ignored, a list
matches if any entry does, and @*@ matches anything.
-}
matches :: Text -> Text -> Bool
matches etag headerValue = any matchesOne (T.splitOn "," headerValue)
    where
        matchesOne candidate =
            let
                trimmed = T.strip candidate
            in
                trimmed == "*" || stripWeak trimmed == etag
        stripWeak value = fromMaybe value (T.stripPrefix "W/" value)
