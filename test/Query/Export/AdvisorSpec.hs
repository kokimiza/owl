-- | 専門家に見せる資料（FR-RUL-007、設計書 6.19.6）のテスト。
module Query.Export.AdvisorSpec (spec) where

import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (applyEvent, bookCounterparties, emptyBookState)
import Domain.Event (DomainEvent (..))
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Taxpayer (Filing (..), PeriodProfile (..), TaxpayerEvent (..), TaxpayerInput (..))
import Query.Export
import Query.Export.Fixture
import Support.AppFixtures (Scenario (..), scenario)
import Support.Fixtures (mkId)
import Support.History (History (..), richHistory)
import Support.TaxpayerFixtures (individualProfile)


spec :: Spec
spec = do
    describe "FR-RUL-007 専門家に見せる資料" do
        it "parses the document codes and rejects unknown ones" do
            map
                parseAdvisorDocument
                [ "blue-return"
                , "income-expense"
                , "consumption-tax"
                , "corporate-statements"
                , "account-breakdown"
                , "business-overview"
                ]
                `shouldBe` map
                    Just
                    [ AdvisorBlueReturn
                    , AdvisorIncomeExpense
                    , AdvisorConsumptionTax
                    , AdvisorCorporateStatements
                    , AdvisorAccountBreakdown
                    , AdvisorBusinessOverview
                    ]
            parseAdvisorDocument "tax-return" `shouldBe` Nothing
            map advisorDocumentCode [minBound .. maxBound]
                `shouldBe` [ "blue-return"
                           , "income-expense"
                           , "consumption-tax"
                           , "corporate-statements"
                           , "account-breakdown"
                           , "business-overview"
                           ]
        it "puts needs-review first and gives every figure its basis and undecided mapping" do
            sc <- scenario
            document <-
                expectRight
                    (advisorExport ExportJson emptyExportScope (Just AdvisorBlueReturn) (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "advisor"
            -- 先頭の区画が要確認であること（キーの順序で確かめる）
            case json of
                ValueObject pairs ->
                    map fst pairs
                        `shouldSatisfy` \keys ->
                            case (lookup "needs_review" (zip keys [0 :: Int ..]), lookup "figures" (zip keys [0 :: Int ..])) of
                                (Just n, Just f) -> n < f
                                _ -> False
                _ -> expectationFailure "not an object"
            let
                figures = listField "figures" json
            figures `shouldSatisfy` (not . null)
            map (textField "mapping_status") figures
                `shouldBe` replicate (length figures) (Just "undecided")
            map (field "basis") figures `shouldSatisfy` all isJust
            map (textField "net_minor") figures `shouldSatisfy` all isJust
            -- 申告書そのもの・専門家の保証・当局の認定ではないこと
            listField "notices" json
                `shouldContain` [ValueText "not-a-filing-form", ValueText "not-an-expert-guarantee"]
            codes document `shouldContain` ["advisor-field-mapping"]
            isJust (field "sources" json) `shouldBe` True
        it "maps figures to the fields of the blue return form, and leaves the others undecided" do
            state <- withEquity
            (document, figures) <- advisorFiguresOf AdvisorBlueReturn year2027 state
            let
                mapped key =
                    Map.lookup key figures >>= \f -> (,) <$> textField "mapping_status" f <*> textField "form_field" f
            mapped "account:5105" `shouldBe` Just ("mapped", "損益計算書 ⑫ 通信費")
            mapped "account:4001" `shouldBe` Just ("mapped", "損益計算書 ① 売上（収入）金額（雑収入を含む）")
            mapped "account:1021" `shouldBe` Just ("mapped", "貸借対照表 売掛金（期首 G06・期末 G30）")
            -- 様式に同じ名前の欄がない科目は、推測せず未確定のまま
            mapped "account:1012" `shouldBe` Just ("undecided", "")
            codes document `shouldContain` ["advisor-field-mapping"]
        it "does not map figures to the form when the range is not one year the form covers" do
            state <- withEquity
            let
                statuses scope = do
                    (_, figures) <- advisorFiguresOf AdvisorBlueReturn scope state
                    pure (Set.fromList (concatMap (texts "mapping_status") (Map.elems figures)))
            statuses emptyExportScope `shouldReturn` Set.fromList ["undecided"]
            statuses year2027 {scopeFrom = Just (fromGregorian 2026 1 1)}
                `shouldReturn` Set.fromList ["undecided"]
        it
            "FR-RPT-004 balances the balance-sheet figures with the derived profit rows, and shows the opening balances"
            do
                state <- withEquity
                (_, figures) <- advisorFiguresOf AdvisorBlueReturn year2027 state
                let
                    amount key = Map.lookup key figures >>= textField "normal_balance_yen"
                    opening key = Map.lookup key figures >>= textField "opening_yen"
                    total column kind =
                        sum
                            [ read (T.unpack value) :: Integer
                            | f <- Map.elems figures
                            , textField "account_type" f == Just kind
                            , Just value <- [textField column f]
                            ]
                amount "derived:retained-earnings" `shouldBe` Just "300000"
                amount "derived:current-profit" `shouldBe` Just "460000"
                opening "derived:retained-earnings" `shouldBe` Just "300000"
                opening "account:3001" `shouldBe` Just "1000000"
                opening "account:1012" `shouldBe` Just "1300000"
                traverse_
                    (\column -> total column "asset" `shouldBe` total column "liability" + total column "equity")
                    ["normal_balance_yen", "opening_yen"]
                total "normal_balance_yen" "equity" `shouldBe` 1960000
        it "breaks the changes in equity down by account and by entry for a corporation" do
            state <- withEquity
            (_, figures) <- advisorFiguresOf AdvisorCorporateStatements year2027 state
            let
                change key =
                    [ textField column =<< Map.lookup ("equity-change:" <> key) figures
                    | column <- ["opening_yen", "increase_yen", "decrease_yen", "normal_balance_yen"]
                    ]
                details =
                    [ (textField "label" f, textField "increase_yen" f)
                    | (key, f) <- Map.toList figures
                    , "equity-change-detail:" `T.isPrefixOf` key
                    ]
            change "account:3001" `shouldBe` map Just ["1000000", "200000", "0", "1200000"]
            change "derived:retained-earnings" `shouldBe` map Just ["300000", "0", "0", "300000"]
            change "derived:current-profit" `shouldBe` map Just ["0", "460000", "0", "460000"]
            details `shouldBe` [(Just "純資産の変動の内訳：資本金 2027-06-01 増資", Just "200000")]
        it "FR-RUL-007 picks the document from the attributes of the exported period, not the latest one" do
            white <- (\p -> p {profileFiling = WhiteReturn}) <$> individualProfile 2026
            blue <- individualProfile 2027
            let
                state =
                    foldl'
                        applyEvent
                        emptyBookState
                        [ TaxpayerEvent (TaxpayerRegistered (mkId 9) (TaxpayerInput "山田太郎" (Just "山田商店") minBound))
                        , TaxpayerEvent (PeriodProfileRecorded white)
                        , TaxpayerEvent (PeriodProfileRecorded blue)
                        ]
                year y =
                    emptyExportScope {
                        scopeFrom = Just (fromGregorian y 1 1)
                        , scopeTo = Just (fromGregorian y 12 31)
                        }
                chosen scope = do
                    document <- expectRight (advisorExport ExportJson scope Nothing state)
                    pure (documentJson document >>= textField "document")
            chosen (year 2026) `shouldReturn` Just "income-expense"
            chosen (year 2027) `shouldReturn` Just "blue-return"
            chosen emptyExportScope {scopeTo = Just (fromGregorian 2026 6 30)}
                `shouldReturn` Just "income-expense"
            -- 範囲を指定しなければ、最も新しい課税期間
            chosen emptyExportScope `shouldReturn` Just "blue-return"
        it "derives consumption-tax figures from recorded assessments only" do
            history <- richHistory
            document <-
                expectRight
                    ( advisorExport
                        ExportJson
                        emptyExportScope
                        (Just AdvisorConsumptionTax)
                        (historyState history)
                    )
            json <- maybe (fail "no json") pure (documentJson document)
            isJust (field "tax_assessments" json) `shouldBe` True
            textField "document" json `shouldBe` Just "consumption-tax"
        it "renders text and csv, and refuses partial filters" do
            sc <- scenario
            text <-
                expectRight
                    (advisorExport ExportText emptyExportScope Nothing (scState sc))
            body <- maybe (fail "no text") pure (documentText text)
            body `shouldSatisfy` T.isInfixOf "青色申告決算書に対応する資料"
            csv <-
                expectRight (advisorExport ExportCsv emptyExportScope Nothing (scState sc))
            table <- maybe (fail "no table") pure (documentTable csv)
            traverse_
                (\column -> tableColumns table `shouldContain` [column])
                [ "net_minor"
                , "normal_balance_yen"
                , "taxable_base_yen"
                , "tax_amount_yen"
                , "deduction_yen"
                , "needs_review_label"
                , "basis"
                , "derivation"
                , "mapping_status"
                ]
            tableHeaders table
                `shouldSatisfy` \headers ->
                    all
                        (`elem` headers)
                        ["金額（円）", "課税標準額（円）", "消費税額（円）", "控除税額（円）", "要確認", "根拠", "導出方法"]
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    advisorExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        Nothing
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope
