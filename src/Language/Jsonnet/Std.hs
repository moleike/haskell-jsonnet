{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}

module Language.Jsonnet.Std (
    module Language.Jsonnet.Std.Lib,
    mkStdEnv, mkStdLib
) where

import Data.Binary (decode)
import GHC.Compact (compact, getCompact)
import Language.Jsonnet.Eval (whnf)
import Language.Jsonnet.Eval.Types (Env (..), Importer (..), runEvalM)
import Language.Jsonnet.Marshal (proj)
import Language.Jsonnet.Object (Object)
import Language.Jsonnet.Std.Lib
import Language.Jsonnet.Std.TH (mkStdlib)
import Language.Jsonnet.Value (Value (VNull))
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad.Reader (MonadReader, MonadIO, asks)
import qualified Language.Jsonnet.Value as Value

{-# NOINLINE jsonnet #-}
jsonnet :: Object
jsonnet =
    unsafePerformIO $ do
        compactCore <- compact core
        runEvalM "<stdlib>" dummyImporter emptyEnv $
            whnf (getCompact compactCore) >>= proj
  where
    emptyEnv = Env mempty Nothing Nothing VNull
    core = decode $(mkStdlib)
    dummyImporter = Importer $ \_ _ ->
        fail "Fatal: std.jsonnet attempted to import a file!"

mkStdEnv :: ExtVars -> UserFuncs -> StdEnv
mkStdEnv = StdEnv

-- builtins override some `std.jsonnet` methods, so order matters
mkStdLib :: (MonadIO m, MonadReader StdEnv m) => m Value
mkStdLib = asks ((jsonnet <>) . builtins) >>= Value.mkObj

