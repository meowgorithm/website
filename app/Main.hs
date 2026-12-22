{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Main where

import Control.Concurrent.Async (Concurrently (..))
import Control.Exception (Exception)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.String.Conversions (convertString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as LazyText
import Fonts (FontCache, loadFonts, serveFont)
import Log (exitWithErrorMessage, logInfo, printLnToStderr)
import Network.HTTP.Types (forbidden403, internalServerError500, notFound404)
import Network.Wai (Middleware, requestHeaders)
import Network.Wai.Handler.Warp as Warp (defaultSettings, setPort)
import Network.Wai.Middleware.RequestLogger (logStdout, logStdoutDev)
import Network.Wai.Middleware.Static qualified as Static
import Static (hashFiles)
import System.Environment (getEnvironment)
import System.Environment.MrEnv (envAsBool, envAsInt)
import System.IO (Handle)
import System.Process (ProcessHandle, callProcess, createProcess, env, proc)
import Text.Blaze.Html.Renderer.Text (renderHtml)
import Text.Blaze.Html5 ((!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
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
buildFrontend cfg = do
    callProcess "npm" ["install"]
    environment <- getEnvironment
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
    Forbidden -> respond forbidden403 forbiddenPage
    NotFound -> respond notFound404 notFoundPage
    Error _ -> respond internalServerError500 internalServerErrorPage
    where
        respond status makePage = do
            origin <- liftIO $ readIORef originRef
            let assets = if cfg.debug then ViteAssets origin else StaticAssets Map.empty
            S.status status
            S.html $ makePage assets


runWebserver :: Config -> FontCache -> IO ()
runWebserver cfg fonts =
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
                    S.scottyOptsT opts id (webserver cfg{staticFiles = staticFiles} originRef fonts)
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


webserver :: Config -> IORef Text -> FontCache -> S.ScottyT IO ()
webserver cfg originRef fonts = do
    S.middleware $ captureOrigin cfg originRef
    S.middleware (if cfg.debug then logStdoutDev else logStdout)
    S.middleware Static.static
    S.defaultHandler $ handleException cfg originRef

    S.get "/" $ do
        host <- S.header "Host"
        proto <- S.header "X-Forwarded-Proto"
        let origin = viteOrigin cfg.vitePort (fmap convertString host) (fmap convertString proto)
        S.html $ homePage (pageAssetsFor cfg origin)

    S.get (S.regex "^/fonts/(.*)$") $ serveFont fonts

    S.notFound $
        S.throw NotFound


-- | Record the request's Vite origin so error pages can use it too.
captureOrigin :: Config -> IORef Text -> Middleware
captureOrigin cfg originRef app req respond = do
    let headers = requestHeaders req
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
            let trimmed = T.strip host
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


page :: PageAssets -> Text -> Text -> H.Html -> LazyText.Text
page assets bodyClass title content =
    renderHtml $ H.docTypeHtml $ do
        H.head $ do
            H.meta ! A.charset "utf-8"
            H.meta ! A.name "viewport" ! A.content "width=device-width,initial-scale=1,user-scalable=no"
            case assets of
                StaticAssets staticFiles -> do
                    H.link ! A.rel "stylesheet" ! A.href (H.textValue $ staticAsset "static/main.css" "/static/main.css" staticFiles)
                    H.title $ H.text title
                ViteAssets origin -> do
                    H.title $ H.text title
                    H.script "" ! A.type_ "module" ! A.src (H.textValue $ origin <> "/@vite/client")
                    H.script "" ! A.type_ "module" ! A.src (H.textValue $ origin <> "/js/main.ts")
        H.body ! bodyAttrs $ do
            content
            case assets of
                StaticAssets staticFiles ->
                    H.script "" ! A.src (H.textValue $ staticAsset "static/main.js" "/static/main.js" staticFiles)
                ViteAssets _ -> pure ()
    where
        bodyAttrs =
            if bodyClass == ""
                then mempty
                else A.class_ (H.textValue bodyClass)


notFoundPage :: PageAssets -> LazyText.Text
notFoundPage assets =
    page assets "error" "404 Not Found" $ do
        H.h1 "404 Not Found"
        H.p "The resource you requested was not found on this server."


forbiddenPage :: PageAssets -> LazyText.Text
forbiddenPage assets =
    page assets "error" "403 Forbidden" $ do
        H.h1 "403 Forbidden"
        H.p "You are not allowed to taste the forbidden fruit."


internalServerErrorPage :: PageAssets -> LazyText.Text
internalServerErrorPage assets =
    page assets "error" "500 Internal Server Error" $ do
        H.h1 "500 Internal Server Error"
        H.p "Something went wrong."


homePage :: PageAssets -> LazyText.Text
homePage assets =
    page assets "" "Hello" $ do
        H.h1 "Christian Rocha"
        H.p $
            "Christian is an "
                <> H.em "homme d’affaires"
                <> " and creative "
                <> H.em "tour de force"
                <> " who blurs the lines between business, art, design, and technology. "
                <> "He believes these disciplines go hand in hand by the nature of the practice."
        H.p "He has founded two venture-backed companies, built very popular open source software, and created brands with cult-like followings."
        H.p $
            "Christian is currently the founder and CEO of "
                <> (H.a ! A.href "https://charm.sh/" $ "Charm")
                <> "."
        H.p "Christian was born in Los Angeles and live and works in New York."
        H.ul ! A.class_ "contact" $ do
            H.li $ H.a ! A.href "https://linkedin.com/in/meowgorithm" $ "LinkedIn"
            H.li $ H.a ! A.href "https://github.com/meowgorithm" $ "GitHub"
            H.li $ H.a ! A.href "https://x.com/meowgorithm" $ "X"
        H.p $ H.text $ "Copyright © " <> convertString (toRoman 2025) <> " Christian Rocha"


-- Helpers

-- Convert an integer to Roman numerals.
toRoman :: Int -> String
toRoman n = f n numerals
    where
        numerals =
            [ (1000, "M")
            , (900, "CM")
            , (500, "D")
            , (400, "CD")
            , (100, "C")
            , (90, "XC")
            , (50, "L")
            , (40, "XL")
            , (10, "X")
            , (9, "IX")
            , (5, "V")
            , (4, "IV")
            , (1, "I")
            ]
        f 0 _ = ""
        f n' ((value, numeral) : rest)
            | n' >= value = numeral ++ f (n' - value) ((value, numeral) : rest)
            | otherwise = f n' rest
        f _ [] = ""
