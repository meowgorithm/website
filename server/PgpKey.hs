{-# LANGUAGE TemplateHaskell #-}

module PgpKey (pgpKey) where

import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Language.Haskell.TH.Syntax (addDependentFile, lift, qRunIO)


{-| The armored public key, embedded at compile time. The path is relative
to the package root, which is the working directory for both cabal and
the Nix build.
-}
pgpKey :: ByteString
pgpKey =
    $( let
        path = "keys/christian-rocha.asc"
       in
        addDependentFile path
            >> qRunIO (LBS.readFile path)
            >>= lift
     )
