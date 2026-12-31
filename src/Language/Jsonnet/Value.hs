{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Language.Jsonnet.Value
Copyright   : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer  : Alexandre Moreno <alexmorenocano@gmail.com>
Stability   : experimental
Portability : non-portable
-}
module Language.Jsonnet.Value (
    -- * Re-exported from Eval.Types
    Value (..),
    Cache,

    -- * Smart constructors & evaluation
    mkObj,
    emptyObject,
    mkIndirV,
    mkThunk,
    forceWHNF,
    alignArgs,
    splitArgs,

    -- * Operations
    objectLookup,
    superLookup,
    equals,
    primitiveEquals,
    compare,
    showTy,
    expect,
    throwTypeMismatch,

    -- * Numeric helpers
    isFinite,
    exactIntegral,
    doubleToIntegral,
    isIntegral,
) where

import Control.Lens (Traversal, mapAccumLOf, (^.))
import Control.Monad (foldM, unless, (>=>))
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bifunctor (first)
import Data.Functor.Const (Const (..))
import Data.HashMap.Strict qualified as H
import Data.HashSet qualified as HS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Language.Jsonnet.Common (Arg (..), Name)
import Language.Jsonnet.Error (EvalError (..))
import Language.Jsonnet.Eval.Monad
import Language.Jsonnet.Eval.Types
import Language.Jsonnet.Object qualified as Object
import Prelude hiding (compare)
import Prelude qualified as P
import Data.Traversable (mapAccumL)


expect :: Text -> Value -> EvalError
expect expected actual = TypeMismatch expected (showTy actual)
{-# INLINE expect #-}

throwTypeMismatch :: Text -> Value -> EvalM a
throwTypeMismatch expected = throwE . expect expected
{-# INLINE throwTypeMismatch #-}

objectLookup :: Value -> Text -> EvalM Value
objectLookup v key =
    forceWHNF v >>= \case
        selfVal@(VObj obj _) -> superLookup selfVal obj key
        v' -> throwTypeMismatch "object" v'
{-# INLINE objectLookup #-}

superLookup :: Value -> Object -> Text -> EvalM Value
superLookup selfVal@(VObj _ cache) obj key = do
    (field, layer, nextSup) <- liftMaybe (NoSuchKey key) (Object.lookupField key obj)
    case field ^. fieldVal of
        VThunk compute ->
            memoizeLookup cache layer key $
                withObjectEnv selfVal nextSup compute
        val -> forceWHNF val
superLookup v _ _ = throwTypeMismatch "object" v
{-# INLINE superLookup #-}

isFinite :: Double -> Bool
isFinite d = not (isNaN d || isInfinite d)
{-# INLINE isFinite #-}

exactIntegral :: (Integral a) => Double -> Maybe a
exactIntegral d =
    let !i = truncate d
     in if fromIntegral i == d then Just i else Nothing
{-# INLINE exactIntegral #-}

doubleToIntegral :: forall a. (Integral a, Bounded a) => Double -> Maybe a
doubleToIntegral d
    | not (isFinite d) = Nothing
    | d < fromIntegral (minBound @a) || d > fromIntegral (maxBound @a) = Nothing
    | otherwise = exactIntegral d
{-# INLINE doubleToIntegral #-}

isIntegral :: Double -> Bool
isIntegral d =
    not (isNaN d || isInfinite d)
        && (abs d >= 4503599627370496 || fromIntegral (truncate d :: Int64) == d)

forceWHNF :: Value -> EvalM Value
forceWHNF = \case
    VIndir ref -> memoize ref
    VThunk m -> m >>= forceWHNF
    v -> pure v

memoize :: IORef Value -> EvalM Value
memoize ref =
    liftIO (readIORef ref) >>= \case
        VBlackhole -> throwE InfiniteRecursion
        VThunk m -> do
            liftIO (writeIORef ref VBlackhole)
            val <- m >>= forceWHNF
            liftIO (writeIORef ref val)
            pure val
        val -> pure val

memoizeLookup :: Cache -> Int -> Text -> EvalM Value -> EvalM Value
memoizeLookup (Cache ref) !depth key compute = do
    let !k = CacheKey depth key
    m <- liftIO (readIORef ref)
    cell <- case H.lookup k m of
        Just c -> pure c
        Nothing -> liftIO $ do
            c <- newIORef (VThunk compute)
            writeIORef ref $! H.insert k c m
            pure c
    memoize cell

splitArgs :: [Arg a] -> EvalM ([a], H.HashMap Name a)
splitArgs (Pos v : rest) = first (v :) <$> splitArgs rest
splitArgs named = ([],) <$> foldM insert H.empty [(T.pack raw, v) | Named raw v <- named]
  where
    insert !m (k, v)
        | T.null k = throwE (BadParam k)
        | H.member k m = throwE (ParamAlreadyBound k)
        | otherwise = pure (H.insert k v m)

alignArgs :: (Traversable f) => f Name -> [Arg a] -> EvalM (f (Maybe a))
alignArgs params args = do
    (pos, named) <- splitArgs args
    let ((remPos, remNamed), aligned) = mapAccumL match (pos, named) params
    unless (P.null remPos) $
        throwE (TooManyArgs (length params))
    case H.keys remNamed of
        [] -> pure aligned
        k : _ ->
            throwE $
                if k `elem` params
                    then ParamAlreadyBound k
                    else BadParam k
  where
    match (v : vs, m) _ = ((vs, m), Just v)
    match ([], m) name = (([], H.delete name m), H.lookup name m)

showTy :: Value -> Text
showTy = \case
    VNull -> "null"
    VBool _ -> "boolean"
    VNum _ -> "number"
    VStr _ -> "string"
    VArr _ -> "array"
    VObj _ _ -> "object"
    VFun _ _ -> "function"
    VThunk _ -> "thunk"
    VIndir _ -> "pointer"
    VBlackhole -> "blackhole"

primitiveEquals :: Value -> Value -> EvalM Bool
primitiveEquals e1 e2 = do
    v1 <- forceWHNF e1
    v2 <- forceWHNF e2
    case (v1, v2) of
        (VNull, VNull) -> pure True
        (VBool a, VBool b) -> pure (a == b)
        (VStr a, VStr b) -> pure (a == b)
        (VNum a, VNum b) -> pure (a == b)
        _
            | showTy v1 /= showTy v2 -> pure False
            | otherwise -> throwE (StdError "primitiveEquals operates on primitive types ")

equals :: Value -> Value -> EvalM Bool
equals e1 e2 = do
    v1 <- forceWHNF e1
    v2 <- forceWHNF e2
    go v1 v2
  where
    go (VArr a) (VArr b)
        | V.length a == V.length b =
            allM (\i -> equals (a V.! i) (b V.! i)) [0 .. V.length a - 1]
        | otherwise = pure False
    go (VObj a c1) (VObj b c2) = do
        let keysA = Object.visibleKeys a
            keysB = Object.visibleKeys b
        if length keysA /= length keysB || HS.fromList keysA /= HS.fromList keysB
            then pure False
            else do
                ok <- allM (uncurry checkAssertions) [(selfA, a), (selfB, b)]
                if ok then allM compareField keysA else pure False
      where
        selfA = VObj a c1
        selfB = VObj b c2
        compareField k = do
            va <- objectLookup selfA k
            vb <- objectLookup selfB k
            equals va vb
    go a b = primitiveEquals a b

    checkAssertions :: Value -> Object -> EvalM Bool
    checkAssertions selfVal obj =
        allM
            ( objectLookup selfVal
                >=> ( \case
                        VBool b -> pure b
                        _ -> pure True
                    )
            )
            (Object.assertionKeys obj)

compare :: Value -> Value -> EvalM Ordering
compare (VNum a) (VNum b) = pure (P.compare a b)
compare (VStr a) (VStr b) = pure (P.compare a b)
compare (VArr a) (VArr b) = do
    as <- mapM forceWHNF (V.toList a)
    bs <- mapM forceWHNF (V.toList b)
    go as bs
  where
    go [] [] = pure EQ
    go [] _ = pure LT
    go _ [] = pure GT
    go (x : xs) (y : ys) = do
        ord <- compare x y
        case ord of
            EQ -> go xs ys
            _ -> pure ord
compare v1 _ = throwTypeMismatch "number, string, or array" v1

allM :: (Monad m, Foldable t) => (a -> m Bool) -> t a -> m Bool
allM p = foldr (\x acc -> p x >>= \b -> if b then acc else pure False) (pure True)
