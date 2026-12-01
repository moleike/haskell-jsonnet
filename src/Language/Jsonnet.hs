{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

{- |
Module                  : Language.Jsonnet
Copyright               : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer              : Alexandre Moreno <alexmorenocano@gmail.com>
Stability               : experimental
Portability             : non-portable
-}
module Language.Jsonnet (
    JsonnetM,
    interpret,
    Config (..),
    defaultConfig,
    Value (..),
    runJsonnetM,
    compile,
    evaluate,
    ExtVar (..),
    ExtVarType (..),
    ExtVarContent (..),
    interpretExtVar,
    constructExtVars,
)
where

import Control.Monad (filterM, (<=<), (>=>))
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow, handle, throwM, try)
import Control.Monad.Fix (MonadFix)
import Control.Monad.Reader
import Data.Aeson qualified as JSON
import Data.ByteString qualified as BS
import Data.Map.Lazy qualified as M
import Data.Text (Text)
import Data.Text.IO qualified as T
import Language.Jsonnet.Compiler
import Language.Jsonnet.Core
import Language.Jsonnet.Error
import Language.Jsonnet.Eval
import Language.Jsonnet.Eval.Monad
    ( EvalM,
      Importer(Importer),
      ImportResult(ImportResult),
      Env(Env),
      runEvalM,
      asEvalError )
import Language.Jsonnet.Pretty (prettyError)
import Language.Jsonnet.Std
import Language.Jsonnet.Value
import System.Directory (doesFileExist)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.FilePath.Posix (isAbsolute)
import System.IO.Error (tryIOError)

newtype JsonnetM a = JsonnetM
    { unJsonnetM :: ReaderT Config IO a
    }
    deriving newtype
        ( Functor
        , Applicative
        , Monad
        , MonadIO
        , MonadFix
        , MonadReader Config
        , MonadThrow
        , MonadCatch
        , MonadMask
        , MonadFail
        )

data Config = Config
    { fname :: FilePath
    , extVars :: ExtVars
    , userFuncs :: UserFuncs
    , jpaths :: [FilePath]
    }

defaultConfig :: Config
defaultConfig =
    Config
        { fname = mempty
        , extVars = mempty
        , userFuncs = mempty
        , jpaths = mempty
        }
  
mkImporter :: Config -> Importer
mkImporter = Importer . resolveImportPath . jpaths

runEval :: EvalM a -> JsonnetM a
runEval prog = do
    env <- Env mempty Nothing Nothing <$> mkStdlib
    run <- asks (runEvalM <$> fname <*> mkImporter)
    liftIO $ run env prog

runJsonnetM :: Config -> JsonnetM a -> IO (Either Error a)
runJsonnetM conf = try . (`runReaderT` conf) . unJsonnetM

interpret :: Config -> Text -> IO (Either Error JSON.Value)
interpret conf = runJsonnetM conf . (compile >=> evaluate)

-- | evaluate a Core expression with the implicit stdlib
evaluate :: Core -> JsonnetM JSON.Value
evaluate = runEval . manifest

compile :: Text -> JsonnetM Core
compile inp = asks fname >>= flip compileThrow inp

mkStdlib :: JsonnetM Value
mkStdlib = asks (mkStdEnv <$> extVars <*> userFuncs) >>= runReaderT stdlib

manifest :: Core -> EvalM JSON.Value
manifest = handle asEvalError . rnf >=> proj
{-# NOINLINE manifest #-}

data ExtVar = ExtVar
    { extVarType :: !ExtVarType
    , extVarContent :: !ExtVarContent
    }

data ExtVarContent
    = Inline !Text
    | File !FilePath

data ExtVarType
    = ExtStr
    | ExtCode

interpretExtVar :: ExtVar -> IO Value
interpretExtVar = \case
    ExtVar ExtStr s -> VStr <$> readExtVarContent s
    ExtVar ExtCode s -> either dieError pure <=< interpretToValue <=< readExtVarContent $ s
  where
    readExtVarContent :: ExtVarContent -> IO Text
    readExtVarContent = \case
        Inline s -> pure s
        File p -> T.readFile p

    interpretToValue :: Text -> IO (Either Error Value)
    interpretToValue =
        runJsonnetM defaultConfig{fname = "External variable"}
            . (compile >=> runEval . rnf)

    dieError :: Error -> IO a
    dieError = die . show . prettyError

constructExtVars :: [(Text, ExtVar)] -> IO ExtVars
constructExtVars = fmap (ExtVars . M.fromList) . traverse interpretExtVarPair
  where
    interpretExtVarPair :: (Text, ExtVar) -> IO (Text, Value)
    interpretExtVarPair (s, extVar) = (s,) <$> interpretExtVar extVar

resolveImportPath :: [FilePath] -> FilePath -> String -> IO ImportResult
resolveImportPath jpaths baseFile importPath = do
    matches <- filterM doesFileExist candidates
    case matches of
        (firstMatch : _) -> do
            inp <- tryIOError $ BS.readFile firstMatch
            either (throwM . UnresolvedImport importPath) (pure . ImportResult firstMatch) inp
        [] -> throwM $ UnresolvedImport importPath (userError "Could not resolve import path")
  where
    candidates =
        if isAbsolute importPath
            then [importPath]
            else (takeDirectory baseFile </> importPath) : map (</> importPath) jpaths
