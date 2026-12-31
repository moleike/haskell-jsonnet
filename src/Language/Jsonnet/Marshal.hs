{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module      : Language.Jsonnet.Marshal
Copyright   : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer  : Alexandre Moreno <alexmorenocano@gmail.com>
Stability   : experimental
Portability : non-portable
-}
module Language.Jsonnet.Marshal (
    -- * Marshaling typeclasses
    Inj (..),
    Proj (..),
    HasValue,
    force,
    _VFun,
    
    -- * Formatting
    toString,
) where

import Control.Lens (Prism', makePrisms, matching, prism', review)
import Control.Monad (forM, (>=>))
import Data.Aeson qualified as JSON
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as H
import Data.Scientific (Scientific, fromFloatDigits, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Language.Jsonnet.Common (Visibility (..))
import Language.Jsonnet.Error (EvalError (..))
import Language.Jsonnet.Eval.Monad
import Language.Jsonnet.Eval.Types
import Language.Jsonnet.Object qualified as Object
import Language.Jsonnet.Pretty (ppJsonCompact)
import Language.Jsonnet.Value (expect)
import Language.Jsonnet.Value qualified as Value

makePrisms ''Value

_Integer :: Prism' Value Integer
_Integer = _VNum . prism' fromIntegral (\d -> if Value.isFinite d then Value.exactIntegral d else Nothing)
{-# INLINE _Integer #-}

_Integral :: forall a. (Integral a, Bounded a) => Prism' Value a
_Integral = _VNum . prism' fromIntegral Value.doubleToIntegral
{-# INLINE _Integral #-}

_Scientific :: Prism' Value Scientific
_Scientific = _VNum . prism' toRealFloat (\d -> if Value.isFinite d then Just (fromFloatDigits d) else Nothing)
{-# INLINE _Scientific #-}

force :: Prism' Value a -> Value -> EvalM (Either Value a)
force p = fmap (matching p) . Value.forceWHNF
{-# INLINE force #-}

-- ---------------------------------------------------------------------------
-- Inj / Proj type classes
-- ---------------------------------------------------------------------------

class Inj a where
    inj :: a -> Value

class Proj a where
    proj :: Value -> EvalM a

type HasValue a = (Inj a, Proj a)

instance Inj Value where
    inj = id
    {-# INLINE inj #-}
instance Proj Value where
    proj = Value.forceWHNF
    {-# INLINE proj #-}

instance Inj Bool where
    inj = VBool
    {-# INLINE inj #-}
instance Proj Bool where
    proj v = force _VBool v <?> expect "bool"
    {-# INLINE proj #-}

instance Inj Text where
    inj = VStr
    {-# INLINE inj #-}
instance Proj Text where
    proj v = force _VStr v <?> expect "string"
    {-# INLINE proj #-}

instance {-# OVERLAPPING #-} Inj [Char] where
    inj = VStr . T.pack
    {-# INLINE inj #-}
instance {-# OVERLAPPING #-} Proj [Char] where
    proj = fmap T.unpack . proj
    {-# INLINE proj #-}

instance Inj ByteString where
    inj = VStr . decodeUtf8
    {-# INLINE inj #-}
instance Proj ByteString where
    proj = fmap encodeUtf8 . proj
    {-# INLINE proj #-}

instance Inj Double where
    inj = VNum
    {-# INLINE inj #-}
instance Proj Double where
    proj v = force _VNum v <?> expect "number"
    {-# INLINE proj #-}

instance Inj Scientific where
    inj = review _Scientific
    {-# INLINE inj #-}
instance Proj Scientific where
    proj v = force _Scientific v <?> expect "number"
    {-# INLINE proj #-}

instance Inj Integer where
    inj = review _Integer
    {-# INLINE inj #-}
instance Proj Integer where
    proj v = force _Integer v <?> expect "integer"
    {-# INLINE proj #-}

instance {-# OVERLAPPABLE #-} (Integral a, Bounded a) => Inj a where
    inj = review _Integral
    {-# INLINE inj #-}
instance {-# OVERLAPPABLE #-} (Integral a, Bounded a) => Proj a where
    proj v = force _Integral v <?> expect "integer"
    {-# INLINE proj #-}

instance (Inj a) => Inj (Maybe a) where
    inj = maybe VNull inj
    {-# INLINE inj #-}
instance (Proj a) => Proj (Maybe a) where
    proj =
        Value.forceWHNF >=> \case
            VNull -> pure Nothing
            v -> Just <$> proj v

instance Inj Object where
    inj = VThunk . Value.mkObj
    {-# INLINE inj #-}
instance Proj Object where
    proj v = fst <$> (force _VObj v <?> expect "object")
    {-# INLINE proj #-}

instance (Inj a) => Inj (Vector a) where
    inj = VArr . fmap inj
    {-# INLINE inj #-}
instance (Proj a) => Proj (Vector a) where
    proj v = (force _VArr v <?> expect "array") >>= V.mapM proj
    {-# INLINE proj #-}

instance {-# OVERLAPPABLE #-} (Inj a) => Inj [a] where
    inj = VArr . V.fromList . map inj
    {-# INLINE inj #-}
instance {-# OVERLAPPABLE #-} (Proj a) => Proj [a] where
    proj v = (force _VArr v <?> expect "array") >>= traverse proj . V.toList
    {-# INLINE proj #-}

instance (Inj a) => Inj (HashMap Text a) where
    inj = VThunk . Value.mkObj . mkBaseObject . H.map (\v -> Field (inj v) Visible False)

instance (Proj a) => Proj (HashMap Text a) where
    proj =
        Value.forceWHNF >=> \case
            v@(VObj obj _) -> do
                pairs <- forM (Object.visibleKeys obj) $ \k -> do
                    val <- proj =<< Value.objectLookup v k
                    pure (k, val)
                pure (H.fromList pairs)
            v -> Value.throwTypeMismatch "object" v

instance (Inj a) => Inj (EvalM a) where
    inj = VThunk . fmap inj
    {-# INLINE inj #-}

instance (Inj a) => Inj (KeyMap.KeyMap a) where
    inj = inj . KeyMap.toHashMapText
    {-# INLINE inj #-}

instance (Proj a) => Proj (KeyMap.KeyMap a) where
    proj = fmap KeyMap.fromHashMapText . proj
    {-# INLINE proj #-}

instance Inj JSON.Value where
    inj = \case
        JSON.Null -> VNull
        JSON.Bool b -> inj b
        JSON.Number n -> inj n
        JSON.String s -> inj s
        JSON.Array a -> inj a
        JSON.Object o -> inj o

instance Proj JSON.Value where
    proj =
        Value.forceWHNF >=> \case
            VNull -> pure JSON.Null
            VBool b -> pure (JSON.Bool b)
            VStr s -> pure (JSON.String s)
            v@(VNum _) -> JSON.Number <$> proj v
            VArr a -> JSON.Array <$> V.mapM proj a
            v@(VObj _ _) -> JSON.Object <$> proj v
            VFun{} -> throwE (ManifestError "function")
            _ -> throwE (ManifestError "impossible")

toString :: Value -> EvalM Text
toString =
    Value.forceWHNF >=> \case
        VStr s -> pure s
        v -> T.show . ppJsonCompact <$> proj @JSON.Value v
