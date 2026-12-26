{- | ある型から辿れる型の構成子と欄をすべて集める。分類の表（書き出し・抹消）に漏れがないことを確かめる
テストで使う（新しい型や欄を足したときに、扱いを決めるまで落ちるようにする）。
-}
module Support.TypeWalk
    ( Sample (..)
    , Shape (..)
    , shapeKeys
    , reachableShapes
    )
where

import Control.Exception (SomeException, evaluate, try)
import Data.ByteString (ByteString)
import Data.Data
import Data.Foldable (for_, sequenceA_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Ratio ((%))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Storage.Location (SealedLocator)


data Sample = forall d. Data d => Sample d


-- | 構成子の一つ：型の名前・構成子の名前・欄の名前（名前のない構成子は空）・引数の型。
data Shape = Shape {
    shapeType :: String
    , shapeConstructor :: String
    , shapeFields :: [String]
    , shapeArguments :: [TypeRep]
    }


-- | 分類の表で引く名前：欄の名前。欄に名前のない構成子は構成子の名前。
shapeKeys :: Shape -> [String]
shapeKeys shape
    | null (shapeFields shape) = [shapeConstructor shape]
    | otherwise = shapeFields shape


-- | 中を辿らない型。'Query.Export.recordValue' の葉と同じ並び。
leafTypes :: Set TypeRep
leafTypes =
    Set.fromList
        [ typeRep (Proxy @Text)
        , typeRep (Proxy @String)
        , typeRep (Proxy @Integer)
        , typeRep (Proxy @Int)
        , typeRep (Proxy @Bool)
        , typeRep (Proxy @Day)
        , typeRep (Proxy @UTCTime)
        , typeRep (Proxy @UUID)
        , typeRep (Proxy @Char)
        , typeRep (Proxy @ByteString)
        , typeRep (Proxy @SealedLocator)
        ]


-- | 列・Maybe・Map・Set・組。構造として扱う型。
isStructural :: [String] -> Bool
isStructural = all (\name -> name `elem` ["[]", "(:)", "Nothing", "Just", "fromList"] || take 2 name == "(,")


-- | 欄に置く値の条件（分母が 0 でないなど）か、'Data' の作り方の都合で、'placeholder' では作れない型の実例。
strictExamples :: Map TypeRep Sample
strictExamples =
    Map.fromList
        [ (typeOf money, Sample money)
        , (typeOf ratio, Sample ratio)
        , (typeOf UUID.nil, Sample UUID.nil)
        , (typeOf bytes, Sample bytes)
        ]
    where
        money = Money JPY 0
        bytes = mempty :: ByteString
        ratio = 1 % 2 :: Rational


{- | 欄を満たすだけの値。正格な欄があっても構成子を組み立てられるように、型の最初の構成子から作る
（列は空、数は 0）。中身に意味はなく、型を辿るためだけに使う。
-}
placeholder :: forall d. Data d => d
placeholder = case Map.lookup (typeRep (Proxy @d)) strictExamples of
    Just (Sample sample) | Just example <- cast sample -> example
    _ -> case dataTypeRep dataType of
        AlgRep (simplest : _) -> fromConstrB placeholder simplest
        IntRep -> fromConstr (mkIntegralConstr dataType (0 :: Integer))
        FloatRep -> fromConstr (mkRealConstr dataType (0 :: Double))
        CharRep -> fromConstr (mkCharConstr dataType 'x')
        _ -> error ("no placeholder for " <> dataTypeName dataType)
    where
        dataType = dataTypeOf (placeholder @d)


{- | 渡した値の型から辿れる構成子（構造として扱う型を除く）と、辿れなかった型の名前。
型だけを辿る（各構成子は、欄を 'placeholder' で満たして作る）。
-}
reachableShapes :: [Sample] -> IO ([Shape], [String])
reachableShapes samples = do
    found <- newIORef []
    seen <- newIORef Set.empty
    unwalked <- newIORef []
    let
        walk :: Data d => d -> IO ()
        walk x = do
            let
                t = typeOf x
                dataType = dataTypeOf x
                constrs = dataTypeConstrs dataType
                name = dataTypeName dataType
                record :: Data v => Constr -> v -> IO ()
                record c value =
                    if isStructural (map showConstr constrs)
                        then pure ()
                        else modifyIORef' found (Shape name (showConstr c) (constrFields c) (gmapQ typeOf value) :)
            visited <- Set.member t <$> readIORef seen
            if visited || Set.member t leafTypes || not (isAlgType dataType)
                then pure ()
                else do
                    modifyIORef' seen (Set.insert t)
                    case Map.lookup t strictExamples of
                        Just (Sample sample) -> do
                            record (toConstr sample) sample
                            sequenceA_ (gmapQ walk sample)
                        Nothing -> for_ constrs \c -> do
                            let
                                blank = fromConstrB placeholder c `asTypeOf` x
                            built <- try @SomeException (evaluate (length (gmapQ (const ()) blank)))
                            case built of
                                Left _ -> modifyIORef' unwalked (name :)
                                Right _ -> record c blank *> sequenceA_ (gmapQ walk blank)
    for_ samples \(Sample sample) -> walk sample
    (,) <$> readIORef found <*> readIORef unwalked
