{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Language.Jsonnet.Std.Lib (
    ExtVars (..),
    UserFuncs (..),
    StdEnv (..),
    builtins,
    objectFieldsEx,
    objectHasEx,
) where

import Control.Lens ((<&>))
import Control.Monad (foldM, join)
import Control.Monad.Reader
import Crypto.Hash.MD5 qualified as MD5
import Data.Aeson qualified as JSON
import Data.ByteString qualified as B
import Data.ByteString.Base16 qualified as B16
import Data.Fixed (mod')
import Data.Function (on)
import Data.Functor (($>))
import Data.HashMap.Strict qualified as H
import Data.IntSet qualified as IS
import Data.List qualified as L
import Data.Map qualified as Map
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO (hPutStrLn)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Yaml qualified as Yaml
import Language.Jsonnet.Common (Visibility (..))
import Language.Jsonnet.Error (EvalError (ExtVarNotFound, StdError))
import Language.Jsonnet.Eval.Monad (EvalM, getFileName, getLineNum, liftMaybe, throwE)
import Language.Jsonnet.FFI
import Language.Jsonnet.Object (Field (..), Object)
import Language.Jsonnet.Object qualified as Object
import Language.Jsonnet.Value (Value (..))
import Language.Jsonnet.Value qualified as Value
import System.IO (stderr)
import Prelude hiding (compare, foldl, length, repeat, reverse)
import Prelude qualified as P hiding (compare, foldl)

newtype ExtVars = ExtVars (Map Text Value)
    deriving newtype (Semigroup, Monoid)

newtype UserFuncs = UserFuncs (Map Text Value)
    deriving newtype (Semigroup, Monoid)

data StdEnv = StdEnv
    { stdExtVars :: ExtVars
    , stdUserFuncs :: UserFuncs
    }

infixr 0 ~>
(~>) :: (Inj a1) => a2 -> a1 -> (a2, Field)
k ~> v = (k, Field (inj v) Hidden False)

builtins :: StdEnv -> Object
builtins env =
    [ "type" ~> Value.showTy
    , "primitiveEquals" ~> Value.primitiveEquals
    , "equals" ~> Value.equals
    , "length" ~> length
    , "pow" ~> (**) @Double
    , "exp" ~> exp @Double
    , "log" ~> log @Double
    , "exponent" ~> exponent @Double
    , "mantissa" ~> significand @Double
    , "floor" ~> floor @Double @Integer
    , "ceil" ~> ceiling @Double @Integer
    , "sqrt" ~> sqrt @Double
    , "sin" ~> sin @Double
    , "cos" ~> cos @Double
    , "tan" ~> tan @Double
    , "asin" ~> asin @Double
    , "acos" ~> acos @Double
    , "atan" ~> atan @Double
    , "atan2" ~> atan2 @Double
    , "hypot" ~> \a b -> (sqrt @Double) (a * a + b * b)
    , "modulo" ~> mod' @Double
    , "codepoint" ~> fromEnum . T.head
    , "char" ~> T.singleton . toEnum
    , "encodeUTF8" ~> B.unpack . T.encodeUtf8
    , "decodeUTF8" ~> T.decodeUtf8 . B.pack
    , "makeArray" ~> V.generateM @EvalM @Value
    , "filter" ~> V.filterM @EvalM @Value
    , "join" ~> intercalate
    , "repeat" ~> repeat
    , "range" ~> range
    , "reverse" ~> V.reverse @Value
    , "stripChars" ~> stripChars
    , "lstripChars" ~> lstripChars
    , "rstripChars" ~> rstripChars
    , "objectHasEx" ~> objectHasEx
    , "objectFieldsEx" ~> objectFieldsEx
    , "objectRemoveKey" ~> flip (H.delete @Text @Value)
    , "parseJson" ~> JSON.throwDecodeStrict @JSON.Value @EvalM
    , "parseYaml" ~> parseYaml
    , "extVar" ~> liftMaybe . ExtVarNotFound <*> lookupExtVar env
    , "thisFile" ~> getFileName
    , "trace" ~> trace
    , "native" ~> lookupUserFunc env
    , "md5" ~> T.decodeUtf8 . B16.encode . MD5.hash . T.encodeUtf8
    , "sort" ~> sort :# "arr" :> "idF" ?= pure
    , "foldl" ~> foldl
    , "flattenArrays" ~> V.concat @Value
    ]
    
lookupExtVar :: StdEnv -> Text -> Maybe Value
lookupExtVar (StdEnv (ExtVars m) _) k = Map.lookup k m

lookupUserFunc :: StdEnv -> Text -> Maybe Value
lookupUserFunc (StdEnv _ (UserFuncs m)) k = Map.lookup k m

sort :: Value -> (Value -> EvalM Value) -> EvalM Value
sort (VArr arr) keyF
    | V.length arr <= 1 = pure (VArr arr)
    | otherwise = do
        keyed <- traverse (\x -> (,x) <$> keyF x) (V.toList arr)
        VArr . V.fromList . map snd <$> sortByM (Value.compare `on` fst) keyed
sort v _ = Value.throwTypeMismatch "array" v

foldl :: (Value -> Value -> EvalM Value) -> Value -> Value -> EvalM Value
foldl func arrVal initVal =
    Value.forceWHNF arrVal >>= \case
        VArr arr -> V.foldM' func initVal arr
        VStr s -> foldM (\ !acc c -> func acc (VStr (T.singleton c))) initVal (T.unpack s)
        v -> Value.throwTypeMismatch "array or string" v

sortByM :: (Monad m) => (a -> a -> m Ordering) -> [a] -> m [a]
sortByM _ [] = pure []
sortByM _ [x] = pure [x]
sortByM cmp xs = do
    let (l, r) = L.splitAt (P.length xs `div` 2) xs
    join $ liftA2 merge (sortByM cmp l) (sortByM cmp r)
  where
    merge [] ys = pure ys
    merge as [] = pure as
    merge (a : as) (b : bs) =
        cmp a b >>= \case
            GT -> (b :) <$> merge (a : as) bs
            _ -> (a :) <$> merge as (b : bs)

intercalate :: Value -> [Value] -> EvalM Value
intercalate sep arr = go sep (filter notNull arr)
  where
    notNull VNull = False
    notNull _ = True
    go sep'@(VArr _) = app (L.intercalate @Value) sep'
    go sep'@(VStr _) = app T.intercalate sep'
    go _ = const $ throwE (StdError "join's separator must be a string or an array")
    app f sep' arr' = inj <$> (f <$> proj sep' <*> traverse proj arr')

repeat :: Value -> Int -> EvalM Value
repeat what count = case what of
    VStr s -> pure $ VStr (T.replicate count s)
    VArr a
        | count <= 0 -> pure $ VArr mempty
        | count == 1 -> pure $ VArr a
        | otherwise -> pure $ VArr (mconcat (L.replicate count a))
    _ -> throwE (StdError "std.repeat first argument must be an array or a string")

stripChars :: Text -> Text -> Text
stripChars str chars
    | T.null str || T.null chars = str
    | otherwise = T.dropAround (charPred chars) str

lstripChars :: Text -> Text -> Text
lstripChars str chars
    | T.null str || T.null chars = str
    | otherwise = T.dropWhile (charPred chars) str

rstripChars :: Text -> Text -> Text
rstripChars str chars
    | T.null str || T.null chars = str
    | otherwise = T.dropWhileEnd (charPred chars) str

charPred :: Text -> Char -> Bool
charPred chars = case T.uncons chars of
    Nothing -> const False
    Just (c, rest)
        | T.null rest -> (== c)
        | T.length rest < 8 -> (`T.elem` chars)
        | otherwise ->
            let cs = IS.fromList (map fromEnum (T.unpack chars))
             in cs `seq` (\ch -> IS.member (fromEnum ch) cs)

length :: Value -> EvalM Int
length = \case
    VStr s -> pure $ T.length s
    VArr a -> pure $ P.length a
    VObj o _ -> pure $ P.length (objectFieldsEx o True)
    VFun l _ -> pure l
    _ ->
        throwE
            (StdError "length operates on strings, objects, functions and arrays, got ")

range :: Int -> Int -> Vector Value
range from to
    | from > to = V.empty
    | otherwise = V.generate (to - from + 1) (\i -> inj (from + i))

trace :: Text -> Value -> EvalM Value
trace str =
    ($>)
        ( do
            fn <- T.pack <$> getFileName
            ln <- getLineNum
            let loc = maybe fn (\l -> fn <> ":" <> T.pack (show l)) ln
            liftIO $ hPutStrLn stderr ("TRACE: " <> loc <> " " <> str)
        )

parseYaml :: B.ByteString -> EvalM Value
parseYaml bs =
    Yaml.decodeAllThrow @EvalM @JSON.Value bs <&> \case
        [] -> VNull
        [doc] -> inj doc
        docs -> inj docs

objectFieldsEx :: Object -> Bool -> [Text]
objectFieldsEx o = \case
    True -> Object.regularKeys o
    False -> Object.visibleKeys o

objectHasEx :: Object -> Text -> Bool -> Bool
objectHasEx o f all' = f `elem` objectFieldsEx o all'
