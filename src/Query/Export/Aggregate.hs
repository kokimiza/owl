-- | 集約の型の欄名をそのまま写す出力
module Query.Export.Aggregate
    ( AggregateExport (..)
    , aggregateClassification
    , aggregateExport
    , recordValue
    )
where

import Data.ByteString (ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Data
    ( Data
    , constrFields
    , dataTypeConstrs
    , dataTypeName
    , dataTypeOf
    , gmapQ
    , isAlgType
    , showConstr
    , toConstr
    )
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Typeable (cast)
import Data.UUID.Types (UUID)

import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID
import Steady.Utf8 qualified as Utf8

import Domain.Book (BookState)
import Domain.Storage (SealedLocator (..))
import Query.Export.Classification (FieldExport (..), recordClassification)
import Query.Export.Document


-- | 帳簿の状態の欄の出し方（帳簿全体の出力、FR-EXP-001）。
data AggregateExport
    = -- | "aggregates" に、型の欄名と値のまま出す
      ExportAggregate
    | -- | 上の節で整えて出す（科目・仕訳・証憑など。証憑は所在を除く）
      CuratedSection
    | -- | 出さず、欠落として示す
      WithheldAggregate ExportOmission
    | -- | Tx を確定する途中だけの印（帳簿の記録ではない）
      TransientMark
    deriving stock (Eq, Show)


{- | 帳簿の状態の欄ごとの出し方。欄の名前は 'BookState' の欄名（'Query.ExportSpec' が欄の一覧と一致することを確かめる）。
表にない欄は出さず、'OmissionUnclassifiedAggregates' として示す：集約を足したときに、所在・鍵のような出してはならない
値が黙って出力に加わらないよう、出すことを決めたものだけを出す。
-}
aggregateClassification :: [(String, AggregateExport)]
aggregateClassification =
    [ ("identityState", CuratedSection)
    , ("accountState", CuratedSection)
    , ("periodState", ExportAggregate)
    , ("policyState", ExportAggregate)
    , ("factState", ExportAggregate)
    , ("ledgerState", CuratedSection)
    , ("evidenceState", CuratedSection)
    , ("assessmentState", ExportAggregate)
    , ("legalRuleState", ExportAggregate)
    , ("decisionState", ExportAggregate)
    , ("ingestionState", ExportAggregate)
    , ("clearingState", ExportAggregate)
    , ("reconciliationState", ExportAggregate)
    , ("assetState", ExportAggregate)
    , ("closingState", ExportAggregate)
    , ("reportState", CuratedSection)
    , ("officeState", CuratedSection)
    , ("counterpartyState", CuratedSection)
    , ("journalTemplateState", ExportAggregate)
    , ("contractState", ExportAggregate)
    , ("deadlineState", ExportAggregate)
    , ("taxpayerState", ExportAggregate)
    , ("preservationState", ExportAggregate)
    , -- 原本の保存先（封をした所在）と保管者の名前。原本と同じく出力に含めない
      ("storageState", WithheldAggregate OmissionStorageLocations)
    , ("taxState", ExportAggregate)
    , ("redactionState", ExportAggregate)
    , -- 端末別の原本消去証明と所在。帳簿全体の出力には含めない
      ("originalErasureState", WithheldAggregate OmissionOriginalErasure)
    , ("membershipState", ExportAggregate)
    , ("actorState", ExportAggregate)
    , ("managementState", ExportAggregate)
    , ("agentState", ExportAggregate)
    , ("taxReturnState", ExportAggregate)
    , ("productionProjectState", ExportAggregate)
    , ("royaltyState", ExportAggregate)
    , ("labelState", ExportAggregate)
    , ("lifecycleState", ExportAggregate)
    , ("epochAdvancedInTx", TransientMark)
    , ("actorAdvancePending", TransientMark)
    , ("headState", ExportAggregate)
    , ("transactions", ExportAggregate)
    ]


{- | "aggregates" に出す欄（欄の名前から末尾の @State@ を除く）と、出さなかった欄の欠落。
値は型の欄名・構成子名から取る（集約ごとに欄を手で並べない）が、どの欄を出すかは 'aggregateClassification' で決める。
-}
aggregateExport :: BookState -> ([(Text, ExportValue)], [ExportOmission])
aggregateExport state =
    ( [ (fromMaybe key (T.stripSuffix "State" key), value)
      | (name, (value, _)) <- exported
      , let
            key = T.pack name
      ]
    , nubOrd
        ( [ omission
          | (name, _) <- fields
          , Just (WithheldAggregate omission) <- [lookup name aggregateClassification]
          ]
            <> [OmissionUnclassifiedAggregates | any ((`notElem` map fst aggregateClassification) . fst) fields]
            -- 出した集約の中で伏せた欄
            <> Set.toList (foldMap (snd . snd) exported)
        )
    )
    where
        -- 値は使う欄だけ評価される（遅延）
        fields = zip (constrFields (toConstr state)) (gmapQ recordValue state)
        exported = [field | field@(name, _) <- fields, lookup name aggregateClassification == Just ExportAggregate]


{- | 集約の記録を 'Data' から構造化の値へ写し、伏せた欄の欠落も返す。集約ごとに欄を手で並べず、欄名と構成子名を型から取る。
金額（'Integer'）は桁あふれを避けて文字列、日付・時刻・UUID は ISO 形式の文字列にする。
どの記録の型のどの欄を出すかは 'recordClassification' で決め、表にない型・欄は出さずに未分類の欠落とする。
-}
recordValue :: Data a => a -> (ExportValue, Set ExportOmission)
recordValue x
    -- 封をした所在は、どの集約に現れても中身を出さない
    | Just (SealedLocator _) <- cast x = shown (ValueObject [("sealed", ValueBool True)])
    | Just t <- cast x = shown (ValueText t)
    | Just s <- cast x = shown (ValueText (T.pack (s :: String)))
    | Just n <- cast x = shown (ValueText (T.show (n :: Integer)))
    | Just n <- cast x = shown (ValueInteger (toInteger (n :: Int)))
    | Just b <- cast x = shown (ValueBool b)
    | Just d <- cast x = shown (ValueText (T.pack (iso8601Show (d :: Day))))
    | Just t <- cast x = shown (ValueText (T.pack (iso8601Show (t :: UTCTime))))
    | Just u <- cast x = shown (ValueText (UUID.toText (u :: UUID)))
    | Just c <- cast x = shown (ValueText (T.singleton (c :: Char)))
    -- 鍵・署名などのバイト列は 16 進の文字列
    | Just b <- cast x =
        shown
            ( ValueText
                (Utf8.decodeUtf8 (LBS.toStrict (Builder.toLazyByteString (Builder.byteStringHex (b :: ByteString)))))
            )
    -- 代数的でない型（浮動小数点など）は構成子の表示だけを示す（欄も構成子の一覧もない）
    | not (isAlgType (dataTypeOf x)) = shown (ValueText (T.pack (showConstr (toConstr x))))
    | otherwise = case (showConstr constr, values) of
        ("[]", _) -> shown (ValueList [])
        ("(:)", [h, ValueList rest]) -> (ValueList (h : rest), inner)
        ("Nothing", _) -> shown ValueNull
        ("Just", [v]) -> (v, inner)
        -- Map・Set は fromList の一つの欄（組の列）として現れる
        ("fromList", [v]) -> (v, inner)
        (name, _) | take 2 name == "(," -> (ValueList values, inner)
        (name, _) -> case Map.lookup (dataTypeName (dataTypeOf x)) recordClassification of
            Nothing -> (withheldValue, Set.singleton OmissionUnclassifiedFields)
            Just table
                | null labels -> case Map.lookup name table of
                    Just ExportField -> (positional name, inner)
                    other -> (withheldValue, withheldBy other)
                | otherwise ->
                    let
                        (shownFields, omitted) = foldr (decide table) ([], Set.empty) (zip labels children)
                    in
                        (ValueObject (tagged name shownFields), omitted)
    where
        shown v = (v, Set.empty)
        decide table (label, child) (kept, rest) = case Map.lookup label table of
            Just ExportField -> case collect child ([], rest) of
                (vs, omitted) -> (map (T.pack label,) vs <> kept, omitted)
            other -> (kept, withheldBy other <> rest)
        constr = toConstr x
        children = gmapQ recordValue x
        -- 値の列と欠落を一度に作る（別々に取り出すと、読み終えるまで子の組がすべて残る）
        (values, inner) = foldr collect ([], Set.empty) children
        collect (v, omitted) (vs, rest) =
            let
                !both = if Set.null omitted then rest else omitted <> rest
            in
                v `seq` (v : vs, both)
        labels = constrFields constr
        single = length (dataTypeConstrs (dataTypeOf x)) == 1
        tagged name pairs
            | single = pairs
            | otherwise = ("kind", ValueText (T.pack name)) : pairs
        positional name = case values of
            [] -> ValueText (T.pack name)
            [v] | single -> v
            _ -> ValueObject (tagged name [("values", ValueList values)])
        withheldValue = ValueObject [("withheld", ValueBool True)]
        withheldBy = \case
            Just WithheldAuthentication -> Set.singleton OmissionAuthenticationMaterial
            _ -> Set.singleton OmissionUnclassifiedFields
