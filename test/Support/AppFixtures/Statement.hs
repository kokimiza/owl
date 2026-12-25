-- | 明細の取込と照合。
module Support.AppFixtures.Statement
    ( bankProfile
    , statementRequest
    , statementRows
    , profiled
    , imported
    , observationRefs
    , StatementScenario (..)
    , statementScenario
    )
where

import Data.Text (Text)

import Application.Command.Env
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Ingestion.DefineImportProfile
import Application.Port.Ingestion.ImportStatement
import Application.Port.Resolve.Reference
import Domain.Book (BookState, bookIngestion, bookLedger)
import Domain.Evidence (DocumentKind (..))
import Domain.Ingestion
    ( AmountColumns (..)
    , AmountFormat (..)
    , Column (..)
    , DateFormat (..)
    , Encoding (..)
    , NegativeFormat (..)
    , ObservationId
    , ProfileInput (..)
    , RawRow (..)
    )
import Support.AppFixtures.Book
import Support.AppFixtures.Env
import Support.AppFixtures.Transaction


-- | 銀行の明細（摘要・日付・残高・金額の順）の取込プロファイル。
bankProfile :: ProfileInput
bankProfile =
    ProfileInput {
        profileEncoding = Utf8
        , profileDelimiter = ','
        , profileHeaderRows = 1
        , profileDate = (Named "日付", YmdSlash)
        , profileAmount = Signed (Named "金額")
        , profileAmountFormat = AmountFormat True Minus
        , profileDescription = [Named "摘要"]
        , profileCounterparty = Nothing
        , profileReference = Nothing
        , profileBalance = Just (Named "残高")
        }


-- | 普通預金の明細の取込。行は購入代金の支払と利息の入金。
statementRequest :: [RawRow] -> ImportStatementRequest
statementRequest rows =
    ImportStatementRequest {
        isFile =
            (evidenceRequest 'c') {
                efKind = BankStatement
                , efMediaType = "text/csv"
                , efOriginalName = "bank.csv"
                }
        , isProfile = "bank"
        , isAccount = "1012"
        , isCoverage = Nothing
        , isHeaders = ["摘要", "日付", "残高", "金額"]
        , isRows = rows
        }


statementRows :: [RawRow]
statementRows =
    [ RawRow ["機材の代金", "2027/02/28", "940,000", "-60,000"]
    , RawRow ["利息", "2027/02/28", "940,001", "1"]
    ]


-- | 取込プロファイルを定義した帳簿。
profiled :: IO BookState
profiled = do
    s <- bookCreated
    committedState
        <$> expectCommitted (defineImportProfile (envOn 2) s (DefineImportProfileRequest "bank" bankProfile))


-- | 明細を取り込んだ帳簿と、観測情報の正式な ID（行の順）。
imported :: IO (BookState, [ObservationId])
imported = do
    s <- profiled
    c <- expectCommitted (importStatement (envOn 3) s (statementRequest statementRows))
    let
        after = committedState c
    observations <-
        traverse
            (expectResolved . resolveObservation (bookIngestion after))
            (responseObservations (committedResponse c))
    pure (after, observations)


-- | 観測情報の参照（最終状態での表示形式）。
observationRefs :: IO (BookState, [ObservationId], [Text])
observationRefs = do
    (s, observations) <- imported
    pure (s, observations, map (displayObservationIn (bookIngestion s)) observations)


-- | 購入と支払を記録した帳簿に、普通預金の明細を取り込む。参照は最終状態での表示形式。
data StatementScenario = StatementScenario {
    ssState :: BookState
    , ssImport :: Text
    , ssPaymentObservation :: Text
    , ssInterestObservation :: Text
    , ssPaymentLine :: Text
    -- ^ 支払の仕訳の普通預金の明細（貸方、2 行目）
    }


statementScenario :: IO StatementScenario
statementScenario = do
    sc <- scenario
    p <-
        expectCommitted
            (defineImportProfile (envOn 4) (scState sc) (DefineImportProfileRequest "bank" bankProfile))
    c <- expectCommitted (importStatement (envOn 5) (committedState p) (statementRequest statementRows))
    let
        after = committedState c
        ingestion = bookIngestion after
    batch <- expectResolved (resolveImport ingestion (responseImport (committedResponse c)))
    observations <-
        traverse
            (expectResolved . resolveObservation ingestion)
            (responseObservations (committedResponse c))
    payment' <- expectResolved (resolveEntry (bookLedger after) (scPayment sc))
    case observations of
        [paid, interest] ->
            pure
                StatementScenario {
                    ssState = after
                    , ssImport = displayImportIn ingestion batch
                    , ssPaymentObservation = displayObservationIn ingestion paid
                    , ssInterestObservation = displayObservationIn ingestion interest
                    , ssPaymentLine = displayEntryIn (bookLedger after) payment' <> "/2"
                    }
        _ -> fail "expected two observations"
