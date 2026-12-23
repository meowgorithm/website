{-# LANGUAGE TemplateHaskell #-}

module PgpKey (pgpKey) where

import Data.ByteString.Lazy (ByteString)
import Embed (embedFile)


-- | The armored public key, embedded at compile time.
pgpKey :: ByteString
pgpKey =
    $(embedFile "keys/christian-rocha.asc")
