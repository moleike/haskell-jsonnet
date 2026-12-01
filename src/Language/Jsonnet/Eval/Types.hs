{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Language.Jsonnet.Eval.Types
Copyright   : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer  : Alexandre Moreno <alexmorenocano@gmail.com>
Stability   : experimental
Portability : non-portable
-}
module Language.Jsonnet.Eval.Types where

import Control.Lens (makeLenses, (&), (.~), (^.))
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..))
import Data.ByteString (ByteString)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as H
import Data.IORef (IORef, newIORef)
import Data.Map (Map)
import Data.Primitive.SmallArray (SmallArray)
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.Generics (Generic)
import Language.Jsonnet.Common (Arg, Import, Name, Visibility (..))
import Language.Jsonnet.Parser.SrcSpan (SrcSpan)

data Env = Env
    { _vars :: [SmallArray Value]
    , _self :: Maybe Value
    , _super :: Maybe Object
    , _std :: Value
    }

-- | Simulated call-stack for error reporting.
data CallStack = CallStack
    { _spans :: [Maybe SrcSpan]
    -- ^ source location of call-sites
    , _scopes :: [Name]
    -- ^ names of called functions
    }

data ImportResult = ImportResult
    { foundAt :: FilePath
    , content :: ByteString
    }

newtype Importer = Importer
    {runImporter :: FilePath -> String -> IO ImportResult}

data ImpKey = ImpKey !Import !FilePath
    deriving (Eq, Ord)

data EvalState = EvalState
    { _env :: Env
    -- ^ binding local variables to their values
    , _baseEnv :: Env
    -- ^ pristine context with only std
    , _callStack :: IORef CallStack
    -- ^ call-stack simulation
    , _currentPos :: IORef (Maybe SrcSpan)
    -- ^ source span of expression being evaluated
    , _currentFile :: FilePath
    -- ^ current file being evaluated
    , _loadedModules :: IORef (Map ImpKey Value)
    -- ^ memoisation of imports
    , _importer :: Importer
    -- ^ resolves import paths
    }

newtype EvalM a = EvalM
    { unEval :: ReaderT EvalState IO a
    }
    deriving newtype
        ( Functor
        , Applicative
        , Monad
        , MonadIO
        , MonadReader EvalState
        , MonadThrow
        , MonadCatch
        , MonadMask
        , MonadFail
        , MonadFix
        )

-- | Per-object memoisation table: keyed by (inheritance-depth, field-name).
newtype Cache = Cache (IORef (HashMap (Int, Text) (IORef Value)))

data Value
    = VNull
    | VBool Bool
    | VStr Text
    | VNum Double
    | VObj Object Cache
    | VArr (Vector Value)
    | VFun Int ([Arg Value] -> EvalM Value)
    | VThunk (EvalM Value)
    | VIndir (IORef Value)
    | VBlackhole

mkIndirV :: (MonadIO m) => Value -> m Value
mkIndirV v@VThunk{} = VIndir <$> liftIO (newIORef v)
mkIndirV v = pure v
{-# INLINE mkIndirV #-}

mkThunk :: EvalM Value -> Value
mkThunk = VThunk
{-# INLINE mkThunk #-}

newCache :: (MonadIO m) => m Cache
newCache = Cache <$> liftIO (newIORef H.empty)
{-# INLINE newCache #-}

mkObj :: (MonadIO m) => Object -> m Value
mkObj o = VObj o <$> newCache
{-# INLINE mkObj #-}

emptyObject :: (MonadIO m, Monoid Object) => m Value
emptyObject = mkObj mempty
{-# INLINE emptyObject #-}

data Object
    = Empty
    | Singleton Text Field
    | Base (HashMap Text Field)
    | Mixin Int Object Object

data Field = Field
    { _fieldVal :: Value
    , _fieldVis :: Visibility
    , _assertField :: Bool
    }
    deriving (Generic)

makeLenses ''Field

instance Semigroup Field where
    l <> r = r & fieldVis .~ (l ^. fieldVis <> r ^. fieldVis)
    {-# INLINE (<>) #-}

-- | Number of prototype layers in an 'Object'.
layers :: Object -> Int
layers Empty = 0
layers (Mixin n _ _) = n
layers _ = 1
{-# INLINE layers #-}

null :: Object -> Bool
null Empty = True
null _ = False
{-# INLINE null #-}

instance Semigroup Object where
    Empty <> r = r
    l <> Empty = l
    l <> r = Mixin (layers l + layers r) l r
    {-# INLINE (<>) #-}

instance Monoid Object where
    mempty = Empty

mkBaseObject :: HashMap Text Field -> Object
mkBaseObject m = case H.size m of
    0 -> Empty
    1 | [(k, f)] <- H.toList m -> Singleton k f
    _ -> Base m
{-# INLINE mkBaseObject #-}

mkSingletonObject :: Text -> Field -> Object
mkSingletonObject = Singleton
{-# INLINE mkSingletonObject #-}

runEvalM :: FilePath -> Importer -> Env -> EvalM a -> IO a
runEvalM fp importer' env' act = do
    mods <- newIORef mempty
    cs <- newIORef emptyStack
    pos <- newIORef Nothing
    let st =
            EvalState
                { _env = env'
                , _baseEnv = env'
                , _callStack = cs
                , _currentPos = pos
                , _currentFile = fp
                , _loadedModules = mods
                , _importer = importer'
                }
    runReaderT (unEval act) st

emptyStack :: CallStack
emptyStack = CallStack{_spans = [], _scopes = ["top-level"]}

makeLenses ''Env
makeLenses ''CallStack
makeLenses ''EvalState
