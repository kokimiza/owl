-- | Export のテストに共通の材料。
module Query.Export.Fixture
    ( field
    , textField
    , listField
    , texts
    , Unlisted (..)
    , reachableFields
    , withPosted
    , withEquity
    , year2027
    , advisorFiguresOf
    , codes
    , expectRight
    , projectionOf
    )
where

import Data.Data (Data, constrFields, gmapQ, toConstr)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState, applyEvent, bookChart)
import Domain.Book.Account (Side (..), accountId, findAccountByCode)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Query.Export
import Query.Traceability (TraceProjection, projectTrace)
import Support.AppFixtures (Scenario (..), scenario)
import Support.Fixtures (expectJust)
import Support.History (History (..))
import Support.TypeWalk


field :: Text -> ExportValue -> Maybe ExportValue
field key = \case
    ValueObject pairs -> lookup key pairs
    _ -> Nothing


textField :: Text -> ExportValue -> Maybe Text
textField key value = case field key value of
    Just (ValueText text) -> Just text
    _ -> Nothing


listField :: Text -> ExportValue -> [ExportValue]
listField key value = case field key value of
    Just (ValueList values) -> values
    _ -> []


-- | 値の中で、その欄名に付いた文字列をすべて集める（入れ子の深さによらない）。
texts :: Text -> ExportValue -> [Text]
texts key = \case
    ValueObject pairs -> concat [here k v <> texts key v | (k, v) <- pairs]
    ValueList values -> concatMap (texts key) values
    _ -> []
    where
        here k = \case
            ValueText t | k == key -> [t]
            _ -> []


-- | 分類表にない記録の型（表にない型は出さないことを確かめる）
newtype Unlisted = Unlisted Text
    deriving stock Data


{- | 出すと決めた集約から型を辿り、記録の型ごとに 'recordValue' が分類表で引く欄名（欄名のない構成子は構成子名）を集める。
辿れなかった型も返す。
-}
reachableFields :: BookState -> IO (Map String (Set String), [String])
reachableFields state = do
    (shapes, unwalked) <-
        reachableShapes
            [ sample
            | (name, sample) <- zip (constrFields (toConstr state)) (gmapQ Sample state)
            , lookup name aggregateClassification == Just ExportAggregate
            ]
    pure
        (Map.fromListWith Set.union [(shapeType s, Set.fromList (shapeKeys s)) | s <- shapes], unwalked)


-- | 確定仕訳を足した帳簿（会計日・摘要・明細（科目コード・貸借・金額・メモ））。
withPosted :: [(Day, Text, [(Text, Side, Integer, Maybe Text)])] -> BookState -> IO BookState
withPosted entries state = foldl' applyEvent state . concat <$> traverse posted (zip [100 ..] entries)
    where
        posted (n, (date, title, lines')) = do
            inputs <- traverse toLine lines'
            why <- expectRight (mkReason "テストの仕訳")
            let
                entry = Id (UUID.fromWords 0 0 0 n)
            draft <-
                expectRight
                    (createDraftEntry entry (DraftInput Regular date title inputs (Manual why) Nothing Nothing))
            pure [JournalEvent (JournalDrafted draft), JournalEvent (JournalPosted entry mempty)]
        toLine (accountCode, side, amount, memo) = do
            account <-
                expectJust ("account " <> T.unpack accountCode) (findAccountByCode accountCode (bookChart state))
            value <- expectRight (mkPositive (Money JPY amount))
            pure (LineInput (accountId account) Nothing side value Nothing Nothing memo Nothing emptyLineTags)


-- | 出資・前年の利益・当年の利益と費用のある帳簿。資産は 1,000,000＋300,000＋500,000−40,000。
withEquity :: IO BookState
withEquity = do
    sc <- scenario
    withPosted
        [
            ( fromGregorian 2026 5 1
            , "設立時の出資"
            , [("1012", Debit, 1000000, Nothing), ("3001", Credit, 1000000, Nothing)]
            )
        ,
            ( fromGregorian 2026 9 1
            , "前年の売上"
            , [("1012", Debit, 300000, Nothing), ("4001", Credit, 300000, Nothing)]
            )
        ,
            ( fromGregorian 2027 4 1
            , "当年の売上"
            , [("1021", Debit, 500000, Nothing), ("4001", Credit, 500000, Nothing)]
            )
        ,
            ( fromGregorian 2027 5 1
            , "当年の通信費"
            , [("5105", Debit, 40000, Nothing), ("1012", Credit, 40000, Nothing)]
            )
        ,
            ( fromGregorian 2027 6 1
            , "増資"
            , [("1012", Debit, 200000, Nothing), ("3001", Credit, 200000, Nothing)]
            )
        ]
        (scState sc)


year2027 :: ExportScope
year2027 =
    emptyExportScope {
        scopeFrom = Just (fromGregorian 2027 1 1)
        , scopeTo = Just (fromGregorian 2027 12 31)
        }


-- | その書類の数字を、項目キーから引けるようにして返す。
advisorFiguresOf
    :: AdvisorDocument -> ExportScope -> BookState -> IO (ExportDocument, Map Text ExportValue)
advisorFiguresOf kind scope state = do
    document <- expectRight (advisorExport ExportJson scope (Just kind) state)
    json <- maybe (fail "no json") pure (documentJson document)
    pure
        ( document
        , Map.fromList [(key, f) | f <- listField "figures" json, Just key <- [textField "figure_key" f]]
        )


codes :: ExportDocument -> [Text]
codes = map omissionCode . documentOmissions


expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure


projectionOf :: History -> IO TraceProjection
projectionOf history =
    expectRight (projectTrace [(header, toList events) | (header, events) <- historyTxs history])
