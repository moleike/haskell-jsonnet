{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}

module Language.Jsonnet.Import (
    -- * Import plumbing
    ImportResult (..),
    Importer (..),
    ImpKey (..),
    fetchImport,
    loadImport,
) where

import Control.Exception (try)
import Control.Lens (view)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString qualified as BS
import Data.IORef (readIORef, writeIORef)
import Data.Map.Strict qualified as M
import Data.Text.Encoding qualified as TE
import Language.Jsonnet.Common (Import (..))
import Language.Jsonnet.Compiler (compileThrow)
import Language.Jsonnet.Core (Core)
import Language.Jsonnet.Eval.Monad
import Language.Jsonnet.Eval.Types (ImpKey (..), ImportResult (..), Importer (..))
import Language.Jsonnet.Marshal (inj)
import Language.Jsonnet.Value (Value)
import Language.Jsonnet.Value qualified as Value

fetchImport :: String -> EvalM ImportResult
fetchImport path = do
    cf <- view currentFile
    Importer resolve <- view importer
    either throwE pure =<< liftIO (try (resolve cf path))

loadImport :: (Core -> EvalM Value) -> Import -> FilePath -> EvalM Value
loadImport evalCore it fp = do
    ImportResult{..} <- fetchImport fp
    let key = ImpKey it foundAt
    ref <- view loadedModules
    mods <- liftIO $ readIORef ref
    case M.lookup key mods of
        Just val -> pure val
        Nothing -> do
            val <- case it of
                Code -> do
                    core <- compileThrow foundAt (TE.decodeUtf8 content)
                    pure $ Value.mkThunk (withCurrentFile foundAt $ withBaseEnv $ evalCore core)
                Bin -> pure $ inj (BS.unpack content)
                Str -> pure $ inj (TE.decodeUtf8 content)
            ptr <- Value.mkIndirV val
            liftIO $ writeIORef ref (M.insert key ptr mods)
            pure ptr
