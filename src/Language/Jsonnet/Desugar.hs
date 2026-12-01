{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module    : Language.Jsonnet.Desugar
Copyright : (c) 2020-2021 Alexandre Moreno
SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
Maintainer: Alexandre Moreno <alexmorenocano@gmail.com>
Stability : experimental
Portability: non-portable
-}
module Language.Jsonnet.Desugar (desugar) where

import Control.Monad.State
import Data.Bifunctor
import Data.Fix as F
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Language.Jsonnet.Annotate
import Language.Jsonnet.Common
import Language.Jsonnet.Core
import Language.Jsonnet.Error
import Language.Jsonnet.Parser.SrcSpan
import Language.Jsonnet.Pretty (prettyEvalError)
import Language.Jsonnet.Syntax

type DesugarM = State Int

freshName :: DesugarM Text
freshName = do
    n <- get
    put (n + 1)
    pure $ "$" <> T.pack (show n)

mkVar n = CVar n n

class Desugarer a where
    desugarM :: a -> DesugarM Desugared

desugar :: (Desugarer a) => a -> Desugared
desugar a = evalState (desugarM a) 0

instance Desugarer (Ann ExprF ()) where
    desugarM = foldFixM go . zipWithOutermost
      where
        go (AnnF f (_, b)) = alg b f

instance Desugarer (Ann ExprF SrcSpan) where
    desugarM = foldFixM go . zipWithOutermost
      where
        go (AnnF f (a, b))
            | needsLoc f = CLoc a <$> alg b f
            | otherwise = alg b f

needsLoc :: ExprF a -> Bool
needsLoc = \case
    ENull      -> False
    EBool _    -> False
    EStr _     -> False
    ENum _     -> False
    EArr _     -> False
    ELocal _ _ -> False
    _          -> True

-- | annotate nodes with a boolean denoting outermost objects
zipWithOutermost :: Ann ExprF a -> Ann ExprF (a, Bool)
zipWithOutermost = annZip . inherit go False
  where
    go (Fix (AnnF EObj{} _)) False = (True, True)
    go (Fix (AnnF EObj{} _)) True = (False, True)
    go (Fix (AnnF EObjComp{} _)) False = (True, True)
    go (Fix (AnnF EObjComp{} _)) True = (False, True)
    go _ x = (False, x)

alg :: Bool -> ExprF Desugared -> DesugarM Desugared
alg outermost = \case
    ENull -> pure $ CLit Null
    EBool b -> pure $ CLit (Bool b)
    EStr s -> pure $ CLit (String s)
    ENum n -> pure $ CLit (Number n)
    EIdent i -> pure $ mkVar (T.pack i)
    EFun ps e -> pure $ desugarFun ps e
    EApply e es -> pure $ CApp e es
    ELocal bnds e -> pure $ desugarLet bnds e
    EBinOp Mod e1 e2 ->
        -- operator % is overloaded for both modulo and string formatting
        pure $ stdFunc "mod" (Args [Pos e1, Pos e2] Strict)
    EBinOp op e1 e2 -> pure $ desugarBinOp op e1 e2
    EUnyOp op e -> pure $ desugarUnyOp op e
    EIfElse c t e -> pure $ desugarIfElse c t e
    EIf c t -> pure $ desugarIfElse c t (CLit Null)
    EArr e -> pure $ CArr e
    EObj{..} -> desugarObj outermost locals fields asserts
    ELookup e1 i -> pure $ desugarLookup e1 (CLit (String (T.pack i)))
    EIndex e1 e2 -> pure $ desugarLookup e1 e2
    EErr e -> pure $ desugarErr e
    EAssert a e -> pure $ desugarAssert a e
    ESlice{..} -> pure $ desugarSlice expr start end step
    EArrComp{expr, comp} -> pure $ desugarArrComp expr comp
    EObjComp{field, comp, locals} -> desugarObjComp outermost field comp locals
    EImport it fp -> pure $ CImp it fp

desugarSlice :: Desugared -> Maybe Desugared -> Maybe Desugared -> Maybe Desugared -> Desugared
desugarSlice expr start end step =
    stdFunc
        "slice"
        ( Args
            [ Pos expr
            , Pos $ maybeNull start
            , Pos $ maybeNull end
            , Pos $ maybeNull step
            ]
            Lazy
        )
  where
    maybeNull = fromMaybe (CLit Null)

desugarIfElse :: Desugared -> Desugared -> Desugared -> Desugared
desugarIfElse c t e = CApp (CPrim Cond) (Args [Pos c, Pos t, Pos e] Lazy)

desugarLookup :: Desugared -> Desugared -> Desugared
desugarLookup e1 e2 = CApp (CPrim (BinOp Lookup)) (Args [Pos e1, Pos e2] Strict)

desugarErr :: Desugared -> Desugared
desugarErr e = CApp (CPrim (UnyOp Err)) (Args [Pos e] Lazy)

desugarBinOp :: BinOp -> Desugared -> Desugared -> Desugared
desugarBinOp op e1 e2 = CApp (CPrim (BinOp op)) (Args [Pos e1, Pos e2] Strict)

desugarUnyOp :: UnyOp -> Desugared -> Desugared
desugarUnyOp op e = CApp (CPrim (UnyOp op)) (Args [Pos e] Strict)

desugarObj :: Bool -> [(String, Desugared)] -> [EField Desugared] -> [Assert Desugared] -> DesugarM Desugared
desugarObj outermost locals fields asserts = do
    (hoisted, fields') <- unzip <$> mapM hoistField fields
    let cFields = map desugarField fields'
        cAsserts = map (CAssertField . flip desugarAssert (CLit (Bool True))) asserts
        obj = CObj (cFields <> cAsserts)
    pure $ case concat hoisted of
        [] -> obj
        bs -> CLet bs obj
  where
    bnds =
        if outermost
            then ("$", mkVar "self") : locals
            else locals

    f v@(CLit _) = v
    f v@(CLoc _ (CLit _)) = v
    f v = case bnds of
        [] -> v
        xs -> desugarLet (NE.fromList xs) v

    hoistField (EField key val comp vis ovr)
        | comp && ovr = do
            kName <- freshName
            let kVar = mkVar kName
            pure ([(kName, key)], EField kVar (f val) False vis True)
        | otherwise =
            pure ([], EField key (f val) comp vis ovr)

desugarAssert :: Assert Desugared -> Desugared -> Desugared
desugarAssert (Assert c m) e =
    desugarIfElse
        c
        e
        ( desugarErr $
            fromMaybe
                (CLit $ String "Assertion failed")
                m
        )

desugarArrComp :: Desugared -> NonEmpty (CompSpec Desugared) -> Desugared
desugarArrComp expr = foldr f (CArr [expr])
  where
    f CompSpec{..} e =
        CComp (ArrC (T.pack var) (e, ifspec)) forspec

desugarField :: EField Desugared -> CField Desugared
desugarField EField{..} = mkField key value' visibility
  where
    value' =
        if override
            then
                desugarIfElse
                    (desugarBinOp In key super)
                    (desugarBinOp Add (desugarLookup super key) value)
                    value
            else value
    super = mkVar "super"

-- | ONLY ObjComp requires state to generate a safe `$arr_N` name
desugarObjComp :: Bool -> EField Desugared -> NonEmpty (CompSpec Desugared) -> [(String, Desugared)] -> DesugarM Desugared
desugarObjComp outermost EField{..} comp locals = do
    arrVar <- freshName
    let locals' = if outermost then ("$", mkVar "self") : locals else locals

        kv' =
            desugarField
                ( EField
                    { key = key'
                    , value = value'
                    , visibility
                    , override
                    , computed
                    }
                )
        bnds = NE.zip (fmap var comp) xs
        key' = desugarLet bnds key

        value' = case locals' of
            [] -> desugarLet bnds value
            xs' -> desugarLet bnds $ desugarLet (NE.fromList xs') value

        xs = desugarLookup (mkVar arrVar) . CLit . Number . fromIntegral @Integer <$> [0 ..]
        arrComp = desugarArrComp arr comp
        arr = CArr $ NE.toList $ mkVar . T.pack . var <$> comp

    pure $ CComp (ObjC arrVar (kv', [])) arrComp

stdFunc :: Text -> Args Desugared -> Desugared
stdFunc f =
    CApp
        ( desugarLookup
            (mkVar "std")
            (CLit $ String f)
        )

desugarFun :: [(String, Maybe Desugared)] -> Desugared -> Desugared
desugarFun ps e =
    CLam
        ( fmap
            ( \(n, a) ->
                (T.pack n, fromMaybe (errNotBound n) a)
            )
            ps
        )
        e
  where
    errNotBound n =
        desugarErr $
            CLit $
                String
                    ( T.show $
                        prettyEvalError $
                            ParamNotBound (T.pack n)
                    )

desugarLet :: NonEmpty (String, Desugared) -> Desugared -> Desugared
desugarLet bnds e =
    CLet
        ( toList
            (fmap (first T.pack) bnds)
        )
        e
