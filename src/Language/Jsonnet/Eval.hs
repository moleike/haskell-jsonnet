{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : Language.Jsonnet.Eval
Copyright   : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer  : Alexandre Moreno <alexmorenocano@gmail.com>
Stability   : experimental
Portability : non-portable
-}
module Language.Jsonnet.Eval (
    rnf,
    whnf,
) where

import Control.Applicative
import Control.Lens (view, (&), (.~), (^.))
import Control.Monad (foldM, forM, unless, when, (<$!>), (>=>))
import Control.Monad.Reader
import Data.Bits ((.&.), (.|.))
import Data.Bits qualified as Bits
import Data.ByteString qualified as BS
import Data.Foldable
import Data.HashMap.Strict qualified as H
import Data.IORef
import Data.Int (Int64)
import Data.Map qualified as M
import Data.Maybe
import Data.Primitive (indexSmallArray)
import Data.Primitive.SmallArray (smallArrayFromList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector ((!?))
import Data.Vector qualified as V
import Language.Jsonnet.Common hiding (Super)
import Language.Jsonnet.Common qualified as Prim
import Language.Jsonnet.Compiler
import Language.Jsonnet.Core hiding (fieldVal, fieldVis, mkField)
import Language.Jsonnet.Error
import Language.Jsonnet.Eval.Monad
import Language.Jsonnet.Object (Field (..), Object)
import Language.Jsonnet.Object qualified as Object
import Language.Jsonnet.Std.Lib qualified as Lib
import Language.Jsonnet.Value (Inj (..), Proj (..), Value (..))
import Language.Jsonnet.Value qualified as Value
import Prelude hiding (length)

rnf :: Core -> EvalM Value
rnf = whnf >=> Value.forceWHNF

whnf :: Core -> EvalM Value
whnf (CVar _ v) = lookupVar v
whnf (CLoc sp c) = withCurrentPos sp (whnf c)
whnf (CLit l) = pure (whnfLiteral l)
whnf (CObj fields) = whnfObj fields
whnf (CArr cs) = VArr . V.fromList <$> mapM mkValue cs
whnf (CLet bnd body) = whnfLetrec bnd body
whnf (CPrim p) = pure $ VFun 0 (whnfPrim p)
whnf (CApp e es) = whnfApp e es
whnf (CLam ps e) = VFun (length ps) . whnfClos ps e <$> view env
whnf (CComp comp e) = whnfComp comp e
whnf (CImp it path) = whnfImport it path

stripLoc :: Core -> Core
stripLoc (CLoc _ c) = stripLoc c
stripLoc c = c

mkValue :: Core -> EvalM Value
mkValue c = case stripLoc c of
    c'@(CLit _) -> whnf c'
    c'@(CLam _ _) -> whnf c'
    c'@(CPrim _) -> whnf c'
    CVar _ v@(Idx _ _) -> lookupVar v
    CVar _ Self -> asks (^. env . self) >>= maybe (mkThunk c) pure
    _ -> mkThunk c

mkThunk :: Core -> EvalM Value
mkThunk c = do
    rho <- view env
    Value.mkIndirV (Value.mkThunk (withEnv rho (whnf c)))

lookupVar :: Var -> EvalM Value
lookupVar = \case
    Self -> liftMaybe UnboundSelf =<< view (env . self)
    Super -> do
        e <- view env
        liftMaybe UnboundSuper (e ^. self)
            *> maybe Value.emptyObject Value.mkObj (e ^. super)
    Std -> view (env . std)
    Idx d off -> flip indexSmallArray off . (!! d) <$> view (env . vars)
    Unbound v -> throwE (VarNotFound v)

whnfLiteral :: Literal -> Value
whnfLiteral = \case
    Null -> VNull
    Bool b -> VBool b
    String s -> VStr s
    Number n -> VNum n

whnfArgs :: Args Core -> EvalM [Arg Value]
whnfArgs = \case
    as@(Args _ Strict) -> args <$> mapM whnf as
    as@(Args _ Lazy) -> args <$> mapM mkValue as

whnfApp :: Core -> Args Core -> EvalM Value
whnfApp (CPrim Cond) (Args [Pos c, Pos t, Pos e] _) = do
    b <- whnf c >>= proj
    if b then whnf t else whnf e
whnfApp (CPrim (BinOp LAnd)) (Args [Pos e1, Pos e2] _) = do
    b <- whnf e1 >>= proj
    if b then VBool <$> (whnf e2 >>= proj) else pure (VBool False)
whnfApp (CPrim (BinOp LOr)) (Args [Pos e1, Pos e2] _) = do
    b <- whnf e1 >>= proj
    if b then pure (VBool True) else VBool <$> (whnf e2 >>= proj)
whnfApp (CPrim (BinOp Add)) (Args [Pos e1, Pos e2] _)
    | CObj fields <- stripLoc e2 = do
        v1 <- whnf e1 >>= proj
        case v1 of
            VObj x _ -> do
                y <- whnfFields fields
                Value.mkObj (x <> y)
            _ -> do
                v2 <- whnfObj fields
                whnfBinOp Add v1 v2
  where
    stripLoc (CLoc _ c) = stripLoc c
    stripLoc c = c
whnfApp (CPrim (BinOp op)) (Args [Pos e1, Pos e2] _) = do
    v1 <- whnf e1 >>= proj
    v2 <- whnf e2 >>= proj
    whnfBinOp op v1 v2
whnfApp (CPrim (UnyOp op)) (Args [Pos e1] _) =
    whnf e1 >>= proj >>= whnfUnyOp op
whnfApp e es = withStackFrame e $ do
    vs <- whnfArgs es
    whnf e >>= Value.forceWHNF >>= \case
        VFun _ f -> f vs >>= Value.forceWHNF
        v -> Value.throwTypeMismatch "function" v

withStackFrame :: Core -> EvalM a -> EvalM a
withStackFrame (CLoc sp (CVar n _)) e =
    pushStackFrame (n, Just sp) e
withStackFrame (CLoc sp (CLam _ _)) e =
    pushStackFrame ("anonymous", Just sp) e
withStackFrame _ e = e

whnfClos :: [Param Core] -> Core -> Env -> [Arg Value] -> EvalM Value
whnfClos params body rho args = withEnv rho $ mdo
    let (posArgs, namedArgs) = foldr splitArg ([], []) args
        splitArg (Pos v) (ps, ns) = (v : ps, ns)
        splitArg (Named n v) (ps, ns) = (ps, (T.pack n, v) : ns)

    let namedMap = M.fromList namedArgs

    when (length posArgs > length params) $
        throwE $
            TooManyArgs (length params)

    unless (null namedArgs) $ do
        let (posNames, remNames) = splitAt (length posArgs) (map fst params)
        forM_ namedArgs $ \(k, _) ->
            if k `elem` posNames
                then throwE (ParamAlreadyBound k)
                else when (k `notElem` remNames) (throwE $ BadParam k)

    let alignArgs [] [] = pure []
        alignArgs (p : ps) ((_, _) : pms) = do
            rest <- alignArgs ps pms
            pure (p : rest)
        alignArgs [] ((name, defExpr) : pms) = do
            v <- case M.lookup name namedMap of
                Just val -> pure val
                Nothing -> extendVars rib (mkValue defExpr)
            rest <- alignArgs [] pms
            pure (v : rest)

    vals <- alignArgs posArgs params

    let rib = smallArrayFromList vals
    extendVars rib (whnf body)

whnfPrim :: Prim -> [Arg Value] -> EvalM Value
whnfPrim (UnyOp op) [Pos e] = proj e >>= whnfUnyOp op
whnfPrim (BinOp LAnd) [Pos e1, Pos e2] = whnfLogical id e1 e2
whnfPrim (BinOp LOr) [Pos e1, Pos e2] = whnfLogical not e1 e2
whnfPrim (BinOp op) [Pos e1, Pos e2] =
    liftA2 (,) (proj e1) (proj e2) >>= uncurry (whnfBinOp op)
whnfPrim Cond [Pos c, Pos t, Pos e] = whnfCond c t e

whnfBinOp :: BinOp -> Value -> Value -> EvalM Value
whnfBinOp = \case
    Lookup -> whnfLookup
    Add -> whnfAdd
    Sub -> Value.liftF2 @Double (-)
    Mul -> Value.liftF2 @Double (*)
    Div -> noZero $ Value.liftF2 @Double (/)
    Mod -> noZero $ Value.liftF2 @Int64 mod
    Eq -> by id Value.equals
    Ne -> by not Value.equals
    Lt -> by (== LT) Value.compare
    Gt -> by (== GT) Value.compare
    Le -> by (/= GT) Value.compare
    Ge -> by (/= LT) Value.compare
    And -> Value.liftF2 @Int64 (.&.)
    Or -> Value.liftF2 @Int64 (.|.)
    Xor -> Value.liftF2 @Int64 Bits.xor
    ShiftL -> Value.liftF2 @Int64 Bits.shiftL
    ShiftR -> Value.liftF2 @Int64 Bits.shiftR
    LAnd -> Value.liftF2 (&&)
    LOr -> Value.liftF2 (||)
    In -> flip $ Value.liftF2 (\o s -> Lib.objectHasEx o s True)
  where
    noZero _ (VNum _) (VNum 0) = throwE DivByZero
    noZero f v1 v2 = f v1 v2

    by p f v1 v2 = VBool . p <$> f v1 v2

whnfAdd :: Value -> Value -> EvalM Value
whnfAdd x@(VStr a) y@(VStr b) = mappendBy T.null (pure . VStr) x a y b
whnfAdd x@(VStr _) y = append x y
whnfAdd x y@(VStr _) = append x y
whnfAdd x@(VArr a) y@(VArr b) = mappendBy V.null (pure . VArr) x a y b
whnfAdd x@(VObj a _) y@(VObj b _) = mappendBy Object.null Value.mkObj x a y b
whnfAdd (VArr _) y = Value.throwTypeMismatch "array" y
whnfAdd (VObj _ _) y = Value.throwTypeMismatch "object" y
whnfAdd x y = Value.liftF2 @Double (+) x y

mappendBy ::
    (Semigroup a) =>
    (a -> Bool) ->
    (a -> EvalM Value) ->
    Value ->
    a ->
    Value ->
    a ->
    EvalM Value
mappendBy isNull wrap vx x vy y
    | isNull x = pure vy
    | isNull y = pure vx
    | otherwise = wrap $! (x <> y)
{-# INLINE mappendBy #-}

append :: Value -> Value -> EvalM Value
append x y = VStr <$!> liftA2 (<>) (Value.toString x) (Value.toString y)
{-# INLINE append #-}

whnfLogical :: (Inj a, Proj a) => (a -> Bool) -> Value -> Value -> EvalM Value
whnfLogical f e1 e2 = do
    x <- proj e1
    if f x
        then inj <$> (proj @Bool) e2
        else pure (inj x)

whnfUnyOp :: UnyOp -> Value -> EvalM Value
whnfUnyOp = \case
    Compl -> Value.liftF @Int64 Bits.complement
    LNot -> Value.liftF not
    Minus -> Value.liftF @Double negate
    Plus -> Value.liftF @Double id
    Err -> Value.toString >=> throwE . RuntimeError
    Prim.Super -> whnfSuper

whnfSuper :: Value -> EvalM Value
whnfSuper x = do
    e <- view env
    selfVal <- liftMaybe UnboundSuper (e ^. self)
    sup <- liftMaybe NoSuperClass (e ^. super)
    proj x >>= Value.superLookup selfVal sup

whnfImport :: Import -> FilePath -> EvalM Value
whnfImport it fp = do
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
                    pure $ Value.mkThunk (withCurrentFile foundAt $ withBaseEnv $ whnf core)
                Bin -> pure $ inj (BS.unpack content)
                Str -> pure $ inj (TE.decodeUtf8 content)
            ptr <- Value.mkIndirV val
            liftIO $ writeIORef ref (M.insert key ptr mods)
            return ptr

whnfCond :: Value -> Value -> Value -> EvalM Value
whnfCond c e1 e2 = do
    c' <- proj c
    if c'
        then proj e1
        else proj e2

whnfLookup :: Value -> Value -> EvalM Value
whnfLookup v@(VObj _ _) (VStr s) = Value.objectLookup v s
whnfLookup (VArr a) (VNum i)
    | Just i' <- Value.doubleToIntegral i =
        proj =<< liftMaybe (IndexOutOfBounds i) (a !? i')
    | Value.isIntegral i = throwE (IndexOutOfBounds i)
whnfLookup (VArr _) _ =
    throwE (InvalidIndex "array index was not integer")
whnfLookup (VStr s) (VNum i)
    | Just i' <- Value.doubleToIntegral i =
        liftMaybe (IndexOutOfBounds i) $
            if i' < 0 || i' >= T.length s
                then Nothing
                else Just (VStr (T.singleton (T.index s i')))
whnfLookup (VStr _) _ =
    throwE (InvalidIndex "string index was not integer")
whnfLookup v _ = Value.throwTypeMismatch "array/object/string" v

whnfLetrec :: [(Name, Core)] -> Core -> EvalM Value
whnfLetrec binds body = mdo
    vars <- smallArrayFromList <$> mapM (\(_, e) -> extendVars vars (mkValue e)) binds
    extendVars vars (whnf body)

whnfFields :: [CField Core] -> EvalM Object
whnfFields [] = pure mempty
whnfFields [f] = maybe mempty (uncurry Object.mkSingletonObject) <$!> whnfField f
whnfFields xs = Object.mkBaseObject . H.fromList . catMaybes <$> traverse whnfField xs

whnfObj :: [CField Core] -> EvalM Value
whnfObj = whnfFields >=> Value.mkObj

whnfField :: CField Core -> EvalM (Maybe (Text, Field))
whnfField = \case
    CRegularField (RegularField k v vis) ->
        evalKey k >>= traverse \key ->
            (key,) . (\val -> Field val vis False) <$> mkFieldVal v
    CAssertField assertion ->
        Just . ("$$assert_runtime",) . (\val -> Field val Hidden True) <$> mkFieldVal assertion
  where
    evalKey :: Core -> EvalM (Maybe Text)
    evalKey c = case stripLoc c of
        CLit (String key) -> pure (Just key)
        _ -> whnf c >>= proj

    mkFieldVal :: Core -> EvalM Value
    mkFieldVal expr = case stripLoc expr of
        CLit lit -> pure (whnfLiteral lit)
        CVar _ idx@(Idx _ _) -> lookupVar idx
        _ -> do
            baseEnv <- view env
            let !lexEnv = baseEnv & self .~ Nothing & super .~ Nothing
            pure $ Value.mkThunk $ withFieldEnv lexEnv (whnf expr)

whnfIfs :: [Core] -> EvalM Bool
whnfIfs = foldM (\b c -> (b &&) <$> (whnf c >>= proj)) True

whnfComp :: Comp Core -> Core -> EvalM Value
whnfComp (ArrC _ (e, conds)) cs =
    whnf cs >>= Value.forceWHNF >>= \case
        VArr xs -> do
            chunks <- forM xs $ \x ->
                pushVar x $ do
                    b <- whnfIfs conds
                    if b
                        then
                            whnf e >>= Value.forceWHNF >>= \case
                                VArr ys -> pure ys
                                v -> Value.throwTypeMismatch "array" v
                        else pure V.empty
            pure $ VArr (V.concat (V.toList chunks))
        v -> Value.throwTypeMismatch "array" v
whnfComp (ObjC _ (cField, conds)) cs =
    whnf cs >>= Value.forceWHNF >>= \case
        VArr arr -> do
            fields <- V.foldM step H.empty arr
            Value.mkObj (Object.mkBaseObject fields)
        v -> Value.throwTypeMismatch "array" v
  where
    step acc x = pushVar x $ do
        b <- if null conds then pure True else whnfIfs conds
        if b
            then
                whnfField cField >>= \case
                    Nothing -> pure acc
                    Just (k, f)
                        | H.member k acc -> throwE (DuplicateKey k)
                        | otherwise -> pure (H.insert k f acc)
            else pure acc
