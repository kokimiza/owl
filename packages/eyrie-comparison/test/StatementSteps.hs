-- | 明細の取込と照合の、並べ方を変えて試す記録（FR-EYR-118）。
module StatementSteps
    ( statementBook
    , statementCommands
    , hasImport
    , hasHandled
    , hasConfirmedReconciliation
    , hasOverlap
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Domain.Book
import Domain.Book.Account (AccountCommand (..), NewAccount (..))
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Ingestion hiding (applyEvent, commandOf, decide)
import Domain.Reconciliation hiding (applyEvent, commandOf, decide)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Domain.Shared.Id (Id, LineId (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (mkReason)
import Eyrie (CommitId)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal

import LedgerSteps
import Steps


-- | 照合できる口座、二つの読み方、二つの事実、一つの取込と下書きの照合がある帳簿。
statementBook :: Either String (Judged CommitId)
statementBook = do
    base <- ledgerBook
    reason <- first show (mkReason "理由一")
    amount <- maybe (Left "amount") Right (positive 300)
    file <- maybe (Left "file") Right (fileOf (i' 80) 'a')
    range <- maybe (Left "range") Right november
    let
        run judged command = do
            events <- first show (decide command (judgedBook judged))
            pure judged {judgedBook = foldl' applyEvent (judgedBook judged) events}
    foldM
        run
        base
        ( [ WriteAccount
                (AddAccount (i' 10) (NewAccount "1901" "普通預金" (Just (i' 3)) Nothing True False False True))
          , WriteIngestion (DefineImportProfile "bank" (profileOf (Just (Numbered 3))))
          , WriteIngestion (DefineImportProfile "plain" (profileOf Nothing))
          ]
            <> [ WriteFact (Fact.RecordFact known (i' n) Fact.AsConfirmed (Fact.Manual reason) (factOf 300))
               | n <- [40, 41]
               ]
            <> [ WriteIngestion
                    ( ImportStatement
                        (i' 50)
                        (i' 51)
                        file
                        (ProfileRef "bank" 1)
                        (i' 10)
                        Nothing
                        []
                        [(i' 52, rowOf "支払" "1000" "-300"), (i' 53, rowOf "入金" "1300" "300")]
                    )
               ]
            <> posted (i' 24) (entry reason (fromGregorian 2026 11 7) 10 5 amount)
            <> posted (i' 25) (entry reason (fromGregorian 2026 11 8) 9 10 amount)
            <> [WriteReconciliation (StartReconciliation (i' 55) (i' 10) [i' 50] range Nothing Nothing)]
        )


november :: Maybe DateRange
november = mkDateRange (fromGregorian 2026 11 1) (fromGregorian 2026 11 30)


known :: Fact.KnowledgeInput
known = Fact.KnowledgeInput workday Nothing


workday :: Day
workday = fromGregorian 2026 11 10


factOf :: Integer -> Fact.FactContent
factOf n =
    Fact.FactContent
        Fact.Purchase
        (Fact.FactDates workday Nothing Nothing Nothing Nothing)
        "購入"
        Nothing
        (Money JPY n)
        []
        Nothing


profileOf :: Maybe Column -> ProfileInput
profileOf =
    ProfileInput
        Utf8
        ','
        1
        (Numbered 2, YmdSlash)
        (Signed (Numbered 4))
        (AmountFormat True Minus)
        [Numbered 1]
        Nothing
        Nothing


rowOf :: Text -> Text -> Text -> RawRow
rowOf text balance amount = RawRow [text, "2026/11/10", balance, amount]


fileOf :: Evidence.ArtifactId -> Char -> Maybe Evidence.EvidenceInput
fileOf artifact c = do
    hash <- either (const Nothing) Just (Evidence.mkContentHash (T.replicate 64 (T.singleton c)))
    pure
        ( Evidence.electronicOriginal
            artifact
            hash
            10
            "a.csv"
            (UTCTime workday 43200)
            (declaredUser "試験")
            Evidence.BankStatement
        )


-- | 同じ行・同じ組に当たりやすいよう、選択肢を少なくする。
statementCommands :: CommitId -> BookState -> Gen [BookCommand]
statementCommands name state =
    frequency
        [ (5, imported)
        ,
            ( 1
            , one'
                WriteIngestion
                (DefineImportProfile "bank" . profileOf <$> elements [Nothing, Just (Numbered 3)])
            )
        , (5, one' WriteIngestion (IdentifyObservation <$> row <*> fact <*> pure person <*> why))
        , (2, one' WriteIngestion (RejectCandidate <$> row <*> fact <*> why))
        , (2, one' WriteIngestion (MarkDuplicate <$> row <*> row <*> why))
        , (2, one' WriteIngestion (IgnoreObservation <$> row <*> why))
        , (3, one' WriteIngestion (UnresolveObservation <$> row <*> why))
        ,
            ( 3
            , do
                reason <- why
                amount <- elements (mapMaybe positive [300, 500])
                (debit, credit) <- elements [(10, 5), (9, 10)]
                pure (posted new (entry reason workday debit credit amount))
            )
        , (2, one' WriteJournal ((\i -> Journal.Reverse i new workday) <$> entryIn <*> why))
        , (1, one' WriteFact (Fact.RetractFact known <$> fact <*> why))
        , (1, one' WriteEvidence (Evidence.WithdrawEvidence <$> evidence <*> why))
        ,
            ( 3
            , do
                sources <- sublistOf imports
                range <- elements (catMaybes [november])
                replacing <- elements (Nothing : map Just reconciliations)
                balance <- ManualBalance workday (Money JPY 0) <$> evidence
                manual <- elements [Nothing, Just balance]
                pure [WriteReconciliation (StartReconciliation new (i' 10) sources range manual replacing)]
            )
        ,
            ( 6
            , one'
                WriteReconciliation
                ( (\r o e reason -> PairItems r o (LineId e 1) (ManualPair reason))
                    <$> reconciliation
                    <*> row
                    <*> entryIn
                    <*> why
                )
            )
        ,
            ( 6
            , one'
                WriteReconciliation
                ( (\r o e reason -> PairItems r o (LineId e 2) (ManualPair reason))
                    <$> reconciliation
                    <*> row
                    <*> entryIn
                    <*> why
                )
            )
        , (2, one' WriteReconciliation (UnpairItems <$> reconciliation <*> row <*> why))
        ,
            ( 2
            , one'
                WriteReconciliation
                ( JustifyDifference
                    <$> reconciliation
                    <*> oneof [Left <$> row, (\e -> Right (LineId e 1)) <$> entryIn]
                    <*> pure TimingDifference
                    <*> why
                )
            )
        , (4, one' WriteReconciliation ((`ConfirmReconciliation` person) <$> reconciliation))
        ]
    where
        one' wrap = fmap (pure . wrap)
        new :: Id k
        new = fresh name
        person = declaredUser "試験"
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        fact = elements [i' 40, i' 41]
        imports = map importId (allImports (bookIngestion state))
        row = elements (new : map observationId (allObservations (bookIngestion state)))
        entryIn = elements (new : Journal.findAllEntryIds (bookLedger state))
        evidence = elements (new : Evidence.findAllEvidenceIds (bookEvidence state))
        reconciliations = map reconciliationId (allReconciliations (bookReconciliation state))
        reconciliation = elements (new : reconciliations)
        imported = do
            profile <- frequency [(3, pure "bank"), (1, pure "plain")]
            -- 中身が違っても行が重なるファイルと、同じ中身のファイル
            letter <- elements "bcdef"
            rows <-
                sublistOf
                    [rowOf "支払" "1000" "-300", rowOf "引落し" "700" "-300", rowOf "引落し" "700" "-300", RawRow ["壊れた行"]]
            pure
                [ WriteIngestion
                    ( ImportStatement
                        new
                        (numbered 1 name)
                        file
                        (ProfileRef profile 1)
                        (i' 10)
                        Nothing
                        []
                        (zip [numbered k name | k <- [4 ..]] rows)
                    )
                | Just file <- [fileOf (numbered 2 name) letter]
                ]


hasImport, hasHandled, hasConfirmedReconciliation :: Map CommitId Written -> Bool
hasImport = wroteAny \case IngestionEvent (StatementImported _ _) -> True; _ -> False
hasHandled = wroteAny \case IngestionEvent (ObservationIdentified {}) -> True; _ -> False
hasConfirmedReconciliation = wroteAny \case ReconciliationEvent (ReconciliationConfirmed {}) -> True; _ -> False


-- | 同じ入出金の行を、重複と示されずに取り込んだ記録が二つ以上あるか。
hasOverlap :: Map CommitId Written -> Bool
hasOverlap made =
    any
        (> 1)
        ( Map.fromListWith
            (+)
            [ (observationFingerprint o, 1 :: Int)
            | commit <- Map.elems made
            , IngestionEvent (StatementImported _ rows) <- wrote commit
            , o <- rows
            , observationDuplicateCandidate o == Nothing
            ]
        )
