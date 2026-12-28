-- | 帳簿・補助科目・拠点・マスタ。
module Support.AppFixtures.Book
    ( createRequest
    , primaryOffice
    , withBankSubaccount
    , withBranchOffice
    , bookCreated
    , rulesAdopted
    , ruleSet
    , taxpayerRecorded
    , supplierRequest
    , withSupplier
    , templateRequest
    , withTemplate
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Env
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Command.Run (commitCommands)
import Application.Port.Book.CreateBook
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Application.Port.Master.RegisterCounterparty
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Master.RegisterOffice
    ( RegisterOfficeRequest (..)
    , RegisterOfficeResponse (..)
    )
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
import Domain.Book (BookCommand (WriteTaxpayer), BookState, bookOffices, emptyBookState)
import Domain.Book.Account (Side (..))
import Domain.Book.Settings (EntityKind (..))
import Domain.LegalRule
    ( EffectivePeriod (..)
    , EvaluatorVersion (..)
    , LegalRule (..)
    , ReviewStatus (..)
    , RuleSet
    , RuleValue (..)
    , Source (..)
    , anyone
    , mkRuleId
    , mkRuleSet
    , mkRuleSetVersion
    , mkRuleVersion
    )
import Domain.Master.Office (findPrimaryOffice, officeId)
import Support.AppFixtures.Env
import Support.Fixtures (mkId)
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.Master.Counterparty qualified as Counterparty
import Domain.Taxpayer qualified as Taxpayer


createRequest :: CreateBookRequest
createRequest =
    CreateBookRequest {
        cbName = "my-business"
        , cbEntityName = "山田商店"
        , cbEntityKind = Corporation
        , cbCurrency = "JPY"
        , cbTimeZone = "Asia/Tokyo"
        , cbYearStart = fromGregorian 2027 1 1
        , cbYearEnd = fromGregorian 2027 12 31
        , cbOffice = OfficeRequest "本店" (Just "100-0001") "東京都千代田区千代田1-1" (fromGregorian 2027 1 1)
        }


-- | 主たる拠点の表示形式。主たる拠点がなければ空（どの ID にも解決しない）。
primaryOffice :: BookState -> Text
primaryOffice s = maybe mempty (displayOfficeIn (bookOffices s) . officeId) (findPrimaryOffice (bookOffices s))


-- | 帳簿の作成に続けて、普通預金（1012）に補助科目「01 みずほ銀行」を足した状態。
withBankSubaccount :: IO BookState
withBankSubaccount = do
    s <- bookCreated
    committedState
        <$> expectCommitted (addSubaccount (envOn 2) s (AddSubaccountRequest "1012" "01" "みずほ銀行"))


-- | 帳簿の作成に続けて支店を登録した状態と、支店の表示形式。
withBranchOffice :: IO (BookState, Text)
withBranchOffice = do
    s <- bookCreated
    c <-
        expectCommitted
            ( registerOffice
                (envOn 2)
                s
                (RegisterOfficeRequest (OfficeRequest "大阪支店" Nothing "大阪府大阪市北区1-1" (fromGregorian 2027 4 1)))
            )
    pure (committedState c, responseOffice (committedResponse c))


-- | 帳簿を作成した直後の状態。作成に失敗したらテスト失敗。
bookCreated :: IO BookState
bookCreated = committedState <$> expectCommitted (createBook (envOn 1) emptyBookState createRequest)


{- | 規則の組の採用の検証に使う。版 @n@ の値が @rate@ の規則だけを持つ、版 @v@ の規則の組。
規則は検証のための架空のデータであり、実在の法令の値ではない。
-}
ruleSet :: Text -> Int -> Rational -> RuleSet
ruleSet v n rate =
    either (error . show) id $
        mkRuleSet
            (fromMaybe (error "fixture set version") (mkRuleSetVersion v))
            [ LegalRule {
                ruleId = fromMaybe (error "fixture rule id") (mkRuleId "test.rate")
                , ruleVersion = fromMaybe (error "fixture version") (mkRuleVersion n)
                , ruleName = Nothing
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) (fromGregorian 2026 10 1) Nothing
                , preconditions = []
                , value = Percentage rate
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "検証用の資料"
                        "https://www.nta.go.jp/example"
                        (fromGregorian 2025 4 1)
                        "第1条"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }
            ]


-- | 取引先の入力（仕入先、登録番号あり）。
supplierRequest :: CounterpartyRequest
supplierRequest =
    CounterpartyRequest
        "機材商事"
        (Just "キザイショウジ")
        (Just "T1234567890123")
        (Just "月末締め翌月末払い")
        Nothing
        (Counterparty.Supplier :| [])


-- | 取引先を 1 つ登録した帳簿と、その表示用の ID。
withSupplier :: IO (BookState, Text)
withSupplier = do
    s <- bookCreated
    c <-
        expectCommitted (registerCounterparty (envOn 2) s (RegisterCounterpartyRequest supplierRequest))
    pure (committedState c, responseCounterparty (committedResponse c))


-- | 仕訳辞書の入力（消耗品費／普通預金、金額は記帳時）。
templateRequest :: JournalTemplateRequest
templateRequest =
    JournalTemplateRequest
        "消耗品の購入"
        ["消耗品"]
        "消耗品の購入"
        ( TemplateLineRequest "5110" Nothing Nothing Debit Nothing
            :| [TemplateLineRequest "1012" Nothing Nothing Credit Nothing]
        )


-- | 仕訳辞書を 1 つ登録した帳簿と、その表示用の ID。
withTemplate :: IO (BookState, Text)
withTemplate = do
    s <- bookCreated
    c <-
        expectCommitted
            (registerJournalTemplate (envOn 2) s (RegisterJournalTemplateRequest templateRequest))
    pure (committedState c, responseJournalTemplate (committedResponse c))


-- | 帳簿を作り、同梱する法令の規則を採用した状態。
rulesAdopted :: IO BookState
rulesAdopted = do
    s <- bookCreated
    set <- bundledRules
    committedState <$> expectCommitted (adoptRuleSet (envOn 90) s (AdoptRuleSetRequest set))


-- | 規則を採用し、納税者と、2027 年の課税期間（@TP2027@。青色申告の個人事業者）を記録した帳簿。
taxpayerRecorded :: IO BookState
taxpayerRecorded = do
    s <- rulesAdopted
    profile <- individualProfile 2027
    committedState
        <$> expectCommitted
            ( commitCommands
                (envOn 91)
                s
                ( WriteTaxpayer
                    (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "架空 太郎" Nothing Taxpayer.JP))
                    :| [WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)]
                )
            )
