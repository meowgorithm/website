{-# LANGUAGE TemplateHaskell #-}

module Embed (embedFile) where

import Data.ByteString.Lazy qualified as LBS
import Language.Haskell.TH (Exp, Q)
import Language.Haskell.TH.Syntax (addDependentFile, lift, qRunIO)


{-| Embed a file's contents in the program at compile time as a lazy
'Data.ByteString.Lazy.ByteString'. The path is relative to the package root,
which is the working directory for both cabal and the Nix build. The file is
registered with 'addDependentFile' so GHC rebuilds the module when it changes.
-}
embedFile :: FilePath -> Q Exp
embedFile path =
    addDependentFile path
        >> qRunIO (LBS.readFile path)
        >>= lift
