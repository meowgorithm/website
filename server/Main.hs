{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Main where

import Control.Concurrent.Async (Concurrently (..))
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.String.Conversions (convertString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as LazyText
import Data.Time (Day, LocalTime, getCurrentTime, localDay, localTimeOfDay, todHour, todMin)
import Data.Time.Zones (utcToLocalTimeTZ)
import Data.Time.Zones.All (TZLabel (America__New_York), tzByLabel)
import Fonts (FontCache, loadFonts, serveFont)
import Log (exitWithErrorMessage, logInfo, logWarn, printLnToStderr)
import Network.HTTP.Types (Status, forbidden403, internalServerError500, notFound404, ok200, statusCode)
import Network.Wai (Middleware, requestHeaders)
import Network.Wai.Handler.Warp as Warp (defaultSettings, setPort)
import Network.Wai.Middleware.RequestLogger (logStdout, logStdoutDev)
import Network.Wai.Middleware.Static qualified as Static
import OgImage (OgBackground, loadOgBackground, renderOg)
import PgpKey (pgpKey)
import Static (hashFiles)
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.Environment.MrEnv (envAsBool, envAsInt, envAsString)
import System.IO (Handle)
import System.Process (ProcessHandle, callProcess, createProcess, env, proc)
import Text.Blaze.Html.Renderer.Text (renderHtml)
import Text.Blaze.Html5 ((!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Read (readMaybe)
import Web.Scotty.Trans qualified as S
import Prelude hiding (readFile, writeFile)


-- Main

main :: IO ()
main = do
    cfg <- getConfig "ROCHA_"
    fonts <- loadFonts "ROCHA_"
    printLnToStderr $ show cfg
    logInfo $ "Running webserver on port " ++ show cfg.port
    _ <-
        runConcurrently $
            (,,)
                <$> Concurrently (runWebserver cfg fonts)
                <*> Concurrently (when cfg.debug $ void $ buildFrontend cfg)
    return ()


-- | In debug mode (aka dev mode), also run the frontend dev server.
buildFrontend :: Config -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)
buildFrontend cfg =
    callProcess "npm" ["install"]
        >> getEnvironment
        >>= \environment ->
            createProcess $
                (proc "npm" ["run", "dev"])
                    { env = Just (setEnvVar "ROCHA_VITE_PORT" (show cfg.vitePort) environment)
                    }


setEnvVar :: String -> String -> [(String, String)] -> [(String, String)]
setEnvVar name value environment =
    (name, value) : filter ((/= name) . fst) environment


-- Config

type StaticFiles = Map.Map FilePath Text


data Config = Config
    { port :: Int
    , vitePort :: Int
    , debug :: Bool
    , staticDir :: Text
    , staticFilesSources :: [Text]
    , staticFiles :: StaticFiles
    }


instance Show Config where
    show (Config port vitePort debug staticDir _ _) =
        "\nConfig:\n  port: "
            <> show port
            <> "\n  vitePort: "
            <> show vitePort
            <> "\n  debug: "
            <> show debug
            <> "\n  staticDir: "
            <> show staticDir
            <> "\n"


getConfig :: String -> IO Config
getConfig prefix =
    Config
        <$> envAsInt (prefix <> "PORT") 8000
        <*> envAsInt (prefix <> "VITE_PORT") 5173
        <*> envAsBool (prefix <> "DEBUG") False
        <*> pure "static"
        <*> pure []
        <*> pure Map.empty


-- Open Graph image

-- | The New York date and time a share image was rendered for.
data MinuteKey = MinuteKey
    { day :: Day
    , hour :: Int
    , minute :: Int
    }
    deriving (Eq)


-- | The share image background and its one-minute render cache.
data OgState = OgState
    { background :: Maybe OgBackground
    , cache :: IORef (Maybe (MinuteKey, LBS.ByteString))
    , cacheLock :: MVar ()
    }


-- | Load the share image background once at startup.
makeOgState :: IO OgState
makeOgState =
    resolveOgBackgroundPath >>= \path ->
        loadOgBackground path >>= \case
            Nothing ->
                logWarn ("Couldn't load Open Graph background from " <> path)
                    >> OgState Nothing <$> newIORef Nothing <*> newMVar ()
            Just bg ->
                logInfo ("Loaded Open Graph background from " <> path)
                    >> OgState (Just bg) <$> newIORef Nothing <*> newMVar ()


{-| Path to the share image background. @ROCHA_OG_BACKGROUND@ overrides the
default. @public\/og-background.png@ is a dev fallback for when Vite hasn't
copied it into @static\/@ yet.
-}
resolveOgBackgroundPath :: IO FilePath
resolveOgBackgroundPath =
    envAsString "ROCHA_OG_BACKGROUND" "" >>= \fromEnv ->
        if not (null fromEnv)
            then pure fromEnv
            else
                doesFileExist "static/og-background.png" >>= \case
                    True -> pure "static/og-background.png"
                    False -> pure "public/og-background.png"


-- | Serve the share image for the current New York time.
serveOg :: Config -> OgState -> S.ActionT IO ()
serveOg cfg ogState =
    case ogState.background of
        Nothing ->
            liftIO (logWarn "Open Graph background isn't loaded, /og.png returns 404")
                >> S.status notFound404
        Just bg ->
            ogPng cfg bg ogState
                >>= \bytes ->
                    S.setHeader "Content-Type" "image/png"
                        >> S.setHeader "Cache-Control" "public, max-age=60"
                        >> S.raw bytes


{-| The share image bytes. In debug mode a @?time=HH:MM@ query parameter
renders that fixed time, uncached. In production the parameter is ignored.
-}
ogPng :: Config -> OgBackground -> OgState -> S.ActionT IO LBS.ByteString
ogPng cfg bg ogState =
    if cfg.debug
        then
            S.queryParamMaybe "time"
                >>= \timeParam ->
                    case timeParam >>= parseFixedTime of
                        Just (hour, minute) -> pure (renderOg bg hour minute)
                        Nothing -> liftIO cached
        else liftIO cached
    where
        cached =
            currentNewYorkMinuteKey >>= \key ->
                withMVar ogState.cacheLock $ \_ ->
                    readIORef ogState.cache >>= \case
                        Just (cachedKey, bytes) | cachedKey == key -> pure bytes
                        _ ->
                            let
                                bytes = renderOg bg key.hour key.minute
                            in
                                writeIORef ogState.cache (Just (key, bytes)) >> pure bytes


-- | Parse a debug @HH:MM@ query parameter.
parseFixedTime :: Text -> Maybe (Int, Int)
parseFixedTime value =
    case T.splitOn ":" value of
        [hourText, minuteText]
            | Just hour <- readMaybe (T.unpack hourText)
            , Just minute <- readMaybe (T.unpack minuteText)
            , hour >= 0 && hour <= 23
            , minute >= 0 && minute <= 59 ->
                Just (hour, minute)
        _ -> Nothing


-- | The current New York minute, with DST handled by the tz database.
currentNewYorkMinuteKey :: IO MinuteKey
currentNewYorkMinuteKey =
    newYorkMinuteKey . utcToLocalTimeTZ (tzByLabel America__New_York) <$> getCurrentTime


newYorkMinuteKey :: LocalTime -> MinuteKey
newYorkMinuteKey localTime =
    MinuteKey
        { day = localDay localTime
        , hour = todHour timeOfDay
        , minute = todMin timeOfDay
        }
    where
        timeOfDay = localTimeOfDay localTime


-- Webserver

-- | HTTP exceptions
data Except
    = Forbidden
    | NotFound
    | Error String
    deriving (Show, Eq, Exception)


-- | HTTP exception handling.
handleException :: Config -> IORef Text -> S.ErrorHandler IO
handleException cfg originRef = S.Handler $ \case
    Forbidden -> respond forbidden403 (shellPage forbidden403 "403 Forbidden")
    NotFound -> respond notFound404 (shellPage notFound404 "404 Not Found")
    Error _ -> respond internalServerError500 (shellPage internalServerError500 "500 Internal Server Error")
    where
        respond status makePage = do
            origin <- liftIO $ readIORef originRef
            let
                assets = if cfg.debug then ViteAssets origin else StaticAssets Map.empty
            S.status status
            S.html $ makePage assets


runWebserver :: Config -> FontCache -> IO ()
runWebserver cfg fonts =
    makeOgState >>= \ogState ->
        hashFiles staticFileInput >>= \case
            Left err ->
                -- Couldn't get hashed files. Exit fatally.
                exitWithErrorMessage $ show err
            Right hashedFiles ->
                -- Got hashed files. Run the webserver.
                let
                    staticFiles :: Map.Map FilePath Text
                    staticFiles = Map.map convertString hashedFiles
                in
                    newIORef "" >>= \originRef ->
                        S.scottyOptsT opts id (webserver cfg{staticFiles = staticFiles} originRef fonts ogState)
    where
        -- In prod mode, also hash the generated CSS and JS files for
        -- cache-busting reasons.
        newCfg :: Config
        newCfg =
            if cfg.debug
                then cfg
                else cfg{staticFilesSources = cfg.staticFilesSources ++ ["static/main.css", "static/main.js"]}

        staticFileInput :: [FilePath]
        staticFileInput = map convertString newCfg.staticFilesSources

        opts :: S.Options
        opts =
            S.defaultOptions
                { S.verbose = 0 -- disable star trek output
                , S.settings = Warp.setPort cfg.port Warp.defaultSettings
                }


webserver :: Config -> IORef Text -> FontCache -> OgState -> S.ScottyT IO ()
webserver cfg originRef fonts ogState = do
    S.middleware $ captureOrigin cfg originRef
    S.middleware (if cfg.debug then logStdoutDev else logStdout)
    S.middleware Static.static
    S.defaultHandler $ handleException cfg originRef

    S.get "/" $ do
        host <- S.header "Host"
        proto <- S.header "X-Forwarded-Proto"
        let
            origin = viteOrigin cfg.vitePort (fmap convertString host) (fmap convertString proto)
        S.html $ shellPage ok200 "Christian Rocha" (pageAssetsFor cfg origin)

    S.get "/og.png" $ serveOg cfg ogState

    S.get (S.regex "^/fonts/(.*)$") $ serveFont fonts

    S.get "/pgp.asc" $
        S.setHeader "Content-Type" "text/plain; charset=utf-8"
            >> S.raw pgpKey

    S.notFound $
        S.throw NotFound


-- | Record the request's Vite origin so error pages can use it too.
captureOrigin :: Config -> IORef Text -> Middleware
captureOrigin cfg originRef app req respond = do
    let
        headers = requestHeaders req
        host = fmap convertString (lookup "Host" headers)
        proto = fmap convertString (lookup "X-Forwarded-Proto" headers)
    writeIORef originRef $ viteOrigin cfg.vitePort host proto
    app req respond


-- | Base URL of the Vite dev server for a request.
viteOrigin :: Int -> Maybe Text -> Maybe Text -> Text
viteOrigin vitePort hostHeader protoHeader =
    scheme <> "://" <> hostname <> ":" <> T.pack (show vitePort)
    where
        scheme =
            case fmap firstProto protoHeader of
                Just proto | not (T.null proto) -> T.toLower proto
                _ -> "http"

        firstProto = T.strip . T.takeWhile (/= ',')

        hostname = maybe "localhost" hostOnly hostHeader

        hostOnly host =
            let
                trimmed = T.strip host
            in
                if "[" `T.isPrefixOf` trimmed
                    then case T.breakOn "]" trimmed of
                        (prefix, suffix)
                            | not (T.null suffix) -> prefix <> "]"
                        _ -> trimmed
                    else T.takeWhile (/= ':') trimmed


-- Pages

-- | Frontend assets loaded by a page.
data PageAssets
    = StaticAssets StaticFiles
    | ViteAssets Text


pageAssetsFor :: Config -> Text -> PageAssets
pageAssetsFor cfg origin =
    if cfg.debug
        then ViteAssets origin
        else StaticAssets cfg.staticFiles


staticAsset :: FilePath -> Text -> StaticFiles -> Text
staticAsset path fallback staticFiles =
    Map.findWithDefault fallback path staticFiles


shellPage :: Status -> Text -> PageAssets -> LazyText.Text
shellPage status title assets =
    page assets bodyClass title (statusCode status)
    where
        bodyClass = if statusCode status == 200 then "" else "error"


page :: PageAssets -> Text -> Text -> Int -> LazyText.Text
page assets bodyClass title status =
    renderHtml $ H.docTypeHtml $ do
        H.head $ do
            H.meta ! A.charset "utf-8"
            H.meta ! A.name "viewport" ! A.content "width=device-width,initial-scale=1,user-scalable=no"
            H.meta ! A.property "og:title" ! A.content "Christian Rocha"
            H.meta ! A.property "og:type" ! A.content "website"
            H.meta ! A.property "og:url" ! A.content "https://christianrocha.com/"
            H.meta ! A.property "og:image" ! A.content "https://christianrocha.com/og.png"
            H.meta ! A.property "og:image:width" ! A.content "1200"
            H.meta ! A.property "og:image:height" ! A.content "630"
            H.meta ! A.name "twitter:card" ! A.content "summary_large_image"
            H.meta ! A.name "twitter:image" ! A.content "https://christianrocha.com/og.png"
            case assets of
                StaticAssets staticFiles -> do
                    H.link ! A.rel "icon" ! A.type_ "image/svg+xml" ! A.href "/static/favicon.svg"
                    H.link ! A.rel "icon" ! A.type_ "image/png" ! A.href "/static/favicon.png"
                    H.link ! A.rel "stylesheet" ! A.href (H.textValue $ staticAsset "static/main.css" "/static/main.css" staticFiles)
                    H.title $ H.text title
                ViteAssets origin -> do
                    H.link ! A.rel "icon" ! A.type_ "image/svg+xml" ! A.href (H.textValue $ origin <> "/favicon.svg")
                    H.link ! A.rel "icon" ! A.type_ "image/png" ! A.href (H.textValue $ origin <> "/favicon.png")
                    H.title $ H.text title
                    H.script "" ! A.type_ "module" ! A.src (H.textValue $ origin <> "/@vite/client")
                    H.script "" ! A.type_ "module" ! A.src (H.textValue $ origin <> "/assets/js/main.js")
        H.body ! bodyAttrs $ do
            H.script ! A.type_ "application/json" ! A.id "flags"
                $ H.text
                $ "{\"status\":" <> T.pack (show status) <> "}"
            case assets of
                StaticAssets staticFiles ->
                    H.script "" ! A.src (H.textValue $ staticAsset "static/main.js" "/static/main.js" staticFiles)
                ViteAssets _ -> pure ()
    where
        bodyAttrs =
            if bodyClass == ""
                then mempty
                else A.class_ (H.textValue bodyClass)
