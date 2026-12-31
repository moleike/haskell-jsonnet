{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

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
import Control.Monad (foldM, forM, (<$!>), (>=>), zipWithM)
import Control.Monad.Reader
import Data.Bits ((.&.), (.|.))
import Data.Bits qualified as Bits
import Data.Foldable
import Data.HashSet qualified as HS
import Data.Int (Int64)
import Data.Maybe
import Data.Primitive.SmallArray
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector ((!?))
import Data.Vector qualified as V
import Language.Jsonnet.Common hiding (Super)
import Language.Jsonnet.Common qualified as Prim
import Language.Jsonnet.Core hiding (fieldVal, fieldVis, mkField)
import Language.Jsonnet.Error
import Language.Jsonnet.Eval.Monad
import Language.Jsonnet.FFI
import Language.Jsonnet.Import (loadImport)
import Language.Jsonnet.Object (Field (..), Object)
import Language.Jsonnet.Object qualified as Object
import Language.Jsonnet.Std.Lib qualified as Lib
import Language.Jsonnet.Value hiding (mkThunk)
import Language.Jsonnet.Value qualified as Value
import Prelude hiding (length)

rnf :: Core -> EvalM Value
rnf = whnf >=> Value.forceWHNF

whnf :: Core -> EvalM Value
whnf (CVar _ v) = lookupVar v
whnf (CLoc sp c) = withCurrentPos sp (whnf c)
whnf (CLit l) = pure (whnfLiteral l)
whnf (CObj fields) = whnfObj fields
whnf (CArr cs) = (VArr . V.fromList) <$!> mapM mkValue cs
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
    CVar _ v@(Idx d _) | d > 0 -> lookupVar v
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
    Idx d off -> do
        ribs <- view (env . vars)
        let !rib = ribs !! d
        indexSmallArrayM rib off
    Unbound v -> throwE (VarNotFound v)

whnfLiteral :: Literal -> Value
whnfLiteral = \case
    Null -> VNull
    Bool b -> VBool b
    String s -> VStr s
    Number n -> VNum n

whnfArgs :: Args Core -> EvalM [Arg Value]
whnfArgs (Args as Strict) = mapM (evalArg whnf) as
whnfArgs (Args as Lazy) = mapM (evalArg mkValue) as

evalArg :: (Core -> EvalM Value) -> Arg Core -> EvalM (Arg Value)
evalArg f (Pos c) = Pos <$!> f c
evalArg f (Named k c) = Named k <$!> f c
{-# INLINE evalArg #-}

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
whnfApp (CPrim (BinOp op)) (Args [Pos e1, Pos e2] _) = do
    v1 <- whnf e1 >>= Value.forceWHNF
    v2 <- whnf e2 >>= Value.forceWHNF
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
    pushStackFrame n sp e
withStackFrame (CLoc sp (CLam _ _)) e =
    pushStackFrame "anonymous" sp e
withStackFrame _ e = e
{-# INLINE withStackFrame #-}

whnfClos :: [Param Core] -> Core -> Env -> [Arg Value] -> EvalM Value
whnfClos ps e rho args = mdo
    aligned <- alignArgs names args
    vals <- zipWithM (resolve arr) defs aligned
    let arr = smallArrayFromList vals
    withClosureEnv rho arr (whnf e)
  where
    (names, defs) = unzip ps

    resolve _ _ (Just v) = pure v
    resolve arr def _ = withClosureEnv rho arr (mkValue def)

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
    Sub -> numOp (-)
    Mul -> numOp (*)
    Div -> noZero (numOp (/))
    Mod -> noZero (liftF2 @Int64 mod)
    Eq -> eqCmp (==)
    Ne -> eqCmp (/=)
    Lt -> ordCmp (<)
    Gt -> ordCmp (>)
    Le -> ordCmp (<=)
    Ge -> ordCmp (>=)
    And -> liftF2 @Int64 (.&.)
    Or -> liftF2 @Int64 (.|.)
    Xor -> liftF2 @Int64 Bits.xor
    ShiftL -> liftF2 @Int64 Bits.shiftL
    ShiftR -> liftF2 @Int64 Bits.shiftR
    LAnd -> liftF2 (&&)
    LOr -> liftF2 (||)
    In -> flip $ liftF2 (\o s -> Lib.objectHasEx o s True)
  where
    numOp :: (Double -> Double -> Double) -> Value -> Value -> EvalM Value
    numOp f (VNum a) (VNum b) = pure $! VNum (f a b)
    numOp f x y = liftF2 @Double f x y
    {-# INLINE numOp #-}

    noZero _ (VNum _) (VNum 0) = throwE DivByZero
    noZero f x y = f x y
    {-# INLINE noZero #-}

    eqCmp :: (forall a. (Eq a) => a -> a -> Bool) -> Value -> Value -> EvalM Value
    eqCmp f (VNum a) (VNum b) = pure $! VBool (f a b)
    eqCmp f x y = (\b -> VBool (f b True)) <$!> Value.equals x y
    {-# INLINE eqCmp #-}

    ordCmp :: (forall a. (Ord a) => a -> a -> Bool) -> Value -> Value -> EvalM Value
    ordCmp f (VNum a) (VNum b) = pure $! VBool (f a b)
    ordCmp f x y = (\o -> VBool (f o EQ)) <$!> Value.compare x y
    {-# INLINE ordCmp #-}

whnfAdd :: Value -> Value -> EvalM Value
whnfAdd (VNum a) (VNum b) = pure $! VNum (a + b)
whnfAdd x@(VStr a) y@(VStr b) = mappendBy T.null (pure . VStr) x a y b
whnfAdd x@(VStr _) y = append x y
whnfAdd x y@(VStr _) = append x y
whnfAdd x@(VArr a) y@(VArr b) = mappendBy V.null (pure . VArr) x a y b
whnfAdd x@(VObj a _) y@(VObj b _) = mappendBy Object.null Value.mkObj x a y b
whnfAdd (VArr _) y = Value.throwTypeMismatch "array" y
whnfAdd (VObj _ _) y = Value.throwTypeMismatch "object" y
whnfAdd x y = liftF2 @Double (+) x y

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
append x y = VStr <$!> liftA2 (<>) (toString x) (toString y)
{-# INLINE append #-}

whnfLogical :: (Inj a, Proj a) => (a -> Bool) -> Value -> Value -> EvalM Value
whnfLogical f e1 e2 = do
    x <- proj e1
    if f x
        then inj <$> (proj @Bool) e2
        else pure (inj x)

whnfUnyOp :: UnyOp -> Value -> EvalM Value
whnfUnyOp = \case
    Compl -> liftF @Int64 Bits.complement
    LNot -> liftF not
    Minus -> liftF @Double negate
    Plus -> liftF @Double id
    Err -> toString >=> throwE . RuntimeError
    Prim.Super -> whnfSuper

whnfSuper :: Value -> EvalM Value
whnfSuper x = do
    e <- view env
    selfVal <- liftMaybe UnboundSuper (e ^. self)
    sup <- liftMaybe NoSuperClass (e ^. super)
    proj x >>= Value.superLookup selfVal sup

whnfImport :: Import -> FilePath -> EvalM Value
whnfImport = loadImport whnf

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
    vars <- smallArrayFromList <$!> mapM (\(_, e) -> extendVars vars (mkValue e)) binds
    extendVars vars (whnf body)

whnfFields :: [CField Core] -> EvalM Object
whnfFields [] = pure mempty
whnfFields [f] = maybe mempty (uncurry Object.mkSingleton) <$!> whnfField f
whnfFields xs = (Object.fromList . catMaybes) <$!> traverse whnfField xs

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

whnfObj :: [CField Core] -> EvalM Value
whnfObj = whnfFields >=> Value.mkObj

whnfField :: CField Core -> EvalM (Maybe (Text, Field))
whnfField = \case
    CRegularField (RegularField k v vis) ->
        evalKey k >>= \case
            Nothing -> pure mempty
            Just key -> do
                val <- mkFieldVal v
                pure $! Just (key, Field val vis False)
    CAssertField assertion -> do
        val <- mkFieldVal assertion
        pure $! Just ("$$assert_runtime", Field val Hidden True)

whnfIfs :: [Core] -> EvalM Bool
whnfIfs = foldM (\b c -> (b &&) <$> (whnf c >>= proj)) True

whnfComp :: Comp Core -> Core -> EvalM Value
whnfComp (ArrC _ (e, conds)) cs =
    whnf cs >>= Value.forceWHNF >>= \case
        VArr xs -> do
            chunks <- forM xs $ \x ->
                extendVars (pure x) $ do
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
            (_, fields) <- V.foldM go (HS.empty, []) arr
            Value.mkObj (Object.fromList fields)
        v -> Value.throwTypeMismatch "array" v
  where
    go (seen, acc) x = extendVars (pure x) $ do
        b <- if null conds then pure True else whnfIfs conds
        if b
            then
                whnfField cField >>= \case
                    Nothing -> pure (seen, acc)
                    Just (k, f)
                        | HS.member k seen -> throwE (DuplicateKey k)
                        | otherwise -> pure (HS.insert k seen, (k, f) : acc)
            else pure (seen, acc)
