{-# LANGUAGE OverloadedStrings #-}

{-| Short-lived Ed25519 grants for browser submissions. Only the public
verification key is registered with Spaghetti. The server consuming the
grant must match that key and claim the nonce atomically with ingestion.
-}
module Spaghetti.PageToken (
    Signer,
    signer,
    publicKey,
    validPublicKey,
    validPath,
    issue,
    verify,
) where

import Control.Monad (guard)
import Crypto.Error (CryptoFailable (..))
import Crypto.PubKey.Ed25519 qualified as Ed
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ByteArrayAccess)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Char (isControl, isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Text.Read (readMaybe)


data Signer = Signer Ed.SecretKey Ed.PublicKey


hex :: (ByteArrayAccess a) => a -> Text
hex = decodeUtf8 . convertToBase Base16


lowerHex :: Text -> Bool
lowerHex = T.all (\c -> isDigit c || (c >= 'a' && c <= 'f'))


decodeHex :: Int -> Text -> Maybe ByteString
decodeHex n value = do
    guard (T.length value == n && lowerHex value)
    either (const Nothing) Just (convertFromBase Base16 (encodeUtf8 value))


crypto :: CryptoFailable a -> Maybe a
crypto (CryptoPassed value) = Just value
crypto (CryptoFailed _) = Nothing


-- | Read the private key once on startup. Keep it out of page templates.
signer :: Text -> Maybe Signer
signer raw = do
    bytes <- T.stripPrefix "spgsk_" (T.strip raw) >>= decodeHex 64
    secret <- crypto (Ed.secretKey bytes)
    pure (Signer secret (Ed.toPublic secret))


publicKey :: Signer -> Text
publicKey (Signer _ key) = hex key


validPublicKey :: Text -> Bool
validPublicKey key = case decodeHex 64 key >>= crypto . Ed.publicKey of
    Just _ -> True
    Nothing -> False


-- | Use the browser's encoded pathname. Never sign a query or fragment.
validPath :: Text -> Bool
validPath path =
    T.isPrefixOf "/" path
        && not (T.isPrefixOf "//" path)
        && T.length path <= 2048
        && not (T.any (\c -> isControl c || isSpace c || c `elem` ['\\', '?', '#']) path)


validSite :: Text -> Bool
validSite site =
    let
        parts = T.splitOn "-" site
    in
        map T.length parts == [8, 4, 4, 4, 12] && all lowerHex parts


message :: Text -> Text -> Text -> Text -> ByteString
message site path stamp nonce =
    encodeUtf8 (T.intercalate "\n" ["spaghetti/page/v1", site, path, stamp, nonce])


{-| Issue one grant for a single load or SPA transition. Never cache the
resulting HTML or endpoint response across visits.
-}
issue :: Signer -> Text -> Text -> IO (Maybe Text)
issue key@(Signer secret public) site path
    | validSite site && validPath path = do
        now <- getPOSIXTime
        let
            stamp = T.pack (show (floor now :: Integer))
        nonce <- hex <$> (getRandomBytes 16 :: IO ByteString)
        let
            signature = Ed.sign secret public (message site path stamp nonce)
        pure (Just (T.intercalate "." ["v1", publicKey key, stamp, nonce, hex signature]))
    | otherwise = pure Nothing


{-| Check the wire format, signature and age. The returned verification key
is an untrusted claim until compared with the site's configured key.
-}
verify :: Integer -> Text -> Text -> Text -> Maybe (Text, Text)
verify now site path token = do
    guard (validSite site && validPath path)
    ["v1", key, stamp, nonce, sig] <- pure (T.splitOn "." token)
    guard (T.length stamp <= 12 && T.length nonce == 32 && lowerHex nonce)
    issued <- readMaybe (T.unpack stamp)
    guard (T.pack (show issued) == stamp && issued <= now + 30 && now < issued + 300)
    public <- decodeHex 64 key >>= crypto . Ed.publicKey
    signature <- decodeHex 128 sig >>= crypto . Ed.signature
    guard (Ed.verify public (message site path stamp nonce) signature)
    pure (key, nonce)
