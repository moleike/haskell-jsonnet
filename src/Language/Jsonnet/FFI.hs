{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Language.Jsonnet.FFI (
    -- * Re-exported from Marshal
    module Language.Jsonnet.Marshal,

    -- * FFI
    Sig (..),
    Fn (..),
    (?=),
    liftF,
    liftF2,
) where

import Control.Applicative
import Control.Monad ((<$!>), (>=>))
import Data.Functor.Compose (Compose (..))
import Data.Maybe (fromMaybe)
import Data.String
import Data.Text qualified as T
import Language.Jsonnet.Common (Arg (..), Name)
import Language.Jsonnet.Error (EvalError (..))
import Language.Jsonnet.Eval.Monad (EvalM, throwE, (<?>))
import Language.Jsonnet.Marshal
import Language.Jsonnet.Value (Value (VFun), expect)
import Language.Jsonnet.Value qualified as Value

alignNamed :: (Traversable f) => f Name -> [Arg a] -> EvalM (f (Name, Maybe a))
alignNamed params args =
    getCompose <$> Value.alignArgs (Compose ((\n -> (n, n)) <$> params)) args

resolveArg :: (Proj a) => Name -> Maybe Value -> Maybe a -> EvalM a
resolveArg name mVal mDef =
    fromMaybe (throwE (MissingArg name)) (proj <$> mVal <|> pure <$> mDef)

infixr 2 :>

-- | Parameter list for a function @f@ returning @r@.
-- Each parameter holds a @p@: its 'Name' when declared, then the
-- matched argument once called.
data Sig f r p where
    Param :: (Proj a) => p -> Maybe a -> Sig (a -> b) b p
    (:>) :: Sig a b p -> Sig b c p -> Sig a c p

deriving instance Functor (Sig f r)
deriving instance Foldable (Sig f r)
deriving instance Traversable (Sig f r)

infix 1 :#

-- | A Haskell function paired with its parameter list
data Fn f where
    (:#) :: (Inj r) => f -> Sig f r Name -> Fn f


infix 3 ?=

(?=) :: (Proj a) => Name -> a -> Sig (a -> b) b Name
n ?= def = Param n (Just def)

instance (f ~ (a -> r), p ~ Name, Proj a) => IsString (Sig f r p) where
    fromString n = Param (T.pack n) Nothing

instance Inj (Fn f) where
    inj (f :# sig) = VFun arity (alignNamed sig >=> flip go f >=> pure . inj)
      where
        arity = length sig

        go :: Sig g s (Name, Maybe Value) -> (g -> EvalM s)
        go (Param (name, mVal) mDef) = \g -> fmap g (resolveArg name mVal mDef)
        go (s1 :> s2) = go s1 >=> go s2

type family IsArrow a :: Bool where
    IsArrow (_ -> _) = 'True
    IsArrow _        = 'False

class AutoFn (isArrow :: Bool) r where
    autoFn :: Int -> f -> Sig f r Name -> Fn f

instance (Inj r) => AutoFn 'False r where
    autoFn _ f sig = f :# sig

instance (Proj a, AutoFn (IsArrow b) b) => AutoFn 'True (a -> b) where
    autoFn !i f sig = autoFn @(IsArrow b) (i + 1) f (sig :> paramAt i)

instance (Proj a, AutoFn (IsArrow b) b) => Inj (a -> b) where
    inj f = inj (autoFn @(IsArrow b) 2 f (paramAt 1))

paramAt :: (Proj a) => Int -> Sig (a -> b) b Name
paramAt i = Param (T.pack ('_' : show i)) Nothing

-- Project Jsonnet closures into positional Haskell callbacks.
instance (Inj a, Proj b) => Proj (a -> EvalM b) where
    proj v = do
        (_, f) <- force _VFun v <?> expect "function"
        pure (\x -> f [Pos (inj x)] >>= proj)
    {-# INLINE proj #-}

instance (Inj a, Inj b, Proj c) => Proj (a -> b -> EvalM c) where
    proj v = do
        (_, f) <- force _VFun v <?> expect "function"
        pure (\x y -> f [Pos (inj x), Pos (inj y)] >>= proj)
    {-# INLINE proj #-}

-- | Lift a unary Haskell function directly onto 'Value'.
liftF :: (Proj a, Inj b) => (a -> b) -> (Value -> EvalM Value)
liftF f v = (inj $!) . f <$!> proj v
{-# INLINE liftF #-}

-- | Lift a binary Haskell function directly onto 'Value'.
liftF2 :: (Proj a, Proj b, Inj c) => (a -> b -> c) -> Value -> Value -> EvalM Value
liftF2 f v1 v2 = (inj $!) <$!> liftA2 f (proj v1) (proj v2)
{-# INLINE liftF2 #-}
