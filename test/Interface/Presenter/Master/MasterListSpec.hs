-- | プレゼンター：マスタ画面（設計書 11.7、FR-MST-002、FR-MST-006、AC-097）。
module Interface.Presenter.Master.MasterListSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Management.AdoptHierarchy (adoptHierarchy)
import Application.Command.Management.RegisterDepartment (registerDepartment)
import Application.Port.Management.AdoptHierarchy (AdoptHierarchyRequest (..))
import Application.Port.Management.RegisterDepartment (RegisterDepartmentRequest (..))
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Management.Tags (emptyLineTags)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Master.MasterList
import Query.MasterView (ChartRow (..))
import Support.AppFixtures (bookCreated, envOn, expectCommitted)
import Support.Classification (openedOn, withDepartments)
import Support.Fixtures (mkId)
import Support.ManagementFixtures (accountEvents, postedEntryEvents, stateOf)


cellsOf :: MasterRow -> [Text]
cellsOf = \case
    ItemRow _ cells -> cells
    SectionRow _ -> []


spec :: Spec
spec = do
    describe "FR-MST-006 タブ" $ do
        it "shows the seven tabs and marks only the chosen one" $ do
            s <- bookCreated
            let
                screen = presentMaster English (fromGregorian 2026 12 20) AccountsTab s
            length (masterTabs screen) `shouldBe` 7
            [i | (i, (_, True)) <- zip [0 :: Int ..] (masterTabs screen)] `shouldBe` [2]
        it "names the tabs in Japanese" $ do
            s <- bookCreated
            map fst (masterTabs (presentMaster Japanese (fromGregorian 2026 12 20) OfficesTab s))
                `shouldBe` ["拠点", "部門", "科目", "取引先", "仕訳辞書", "契約台帳", "期限"]

    describe "FR-MGT-002 部門のタブ" $ do
        it "lists the departments under one another, and says which are not placed" $ do
            (s, _) <- withDepartments
            let
                day = fromGregorian 2027 5 1
                shownIn st =
                    [ map T.strip (take 3 cells)
                    | ItemRow _ cells <- masterRows (presentMaster English day DepartmentsTab st)
                    ]
                depths st =
                    [ T.length (T.takeWhile (== ' ') c)
                    | ItemRow _ (c : _) <- masterRows (presentMaster English day DepartmentsTab st)
                    ]
            map (take 2) (shownIn s) `shouldBe` [["D", "開発"], ["H", "本部"], ["S", "営業"]]
            c <-
                expectCommitted
                    (adoptHierarchy (envOn 95) s (AdoptHierarchyRequest openedOn [("営業", Just "本部")] "組織図"))
            d <-
                expectCommitted
                    (registerDepartment (envOn 96) (committedState c) (RegisterDepartmentRequest "A" "新規" openedOn))
            shownIn (committedState d)
                `shouldBe` [ ["D", "開発", "(top)"]
                           , ["H", "本部", "(top)"]
                           , ["S", "営業", "本部"]
                           , ["A", "新規", "not placed: not usable on a line"]
                           ]
            depths (committedState d) `shouldBe` [0, 0, 2, 0]

    describe "FR-MST-002 科目表：会計要素別・親子・コード順" $ do
        it "heads each element and lists its accounts with their kind" $ do
            s <- bookCreated
            let
                rows = masterRows (presentMaster Japanese (fromGregorian 2026 12 20) AccountsTab s)
            [t | SectionRow t <- rows] `shouldBe` ["資産", "負債", "純資産", "収益", "費用"]
            let
                current = [cells | ItemRow _ cells <- rows, any ((== "10") . T.strip) cells]
            case current of
                [cells] -> cells `shouldSatisfy` \cs -> "流動資産" `elem` cs && "集計" `elem` cs
                other -> expectationFailure ("expected one row for 10, got " <> show other)
        it "indents a child under its parent" $ do
            s <- bookCreated
            let
                codes =
                    [ c | ItemRow _ (c : _) <- masterRows (presentMaster English (fromGregorian 2026 12 20) AccountsTab s)
                    ]
                indent c = T.length (T.takeWhile (== ' ') c)
            case (filter ((== "1") . T.strip) codes, filter ((== "10") . T.strip) codes) of
                ([parent], [child]) -> indent child `shouldSatisfy` (> indent parent)
                other -> expectationFailure ("expected 1 and 10, got " <> show other)

    describe "科目残高の表示" $ do
        it "残高は桁区切りで示す" do
            let
                cash = mkId 725001
                sales = mkId 725002
                state =
                    stateOf $
                        accountEvents 725001 "1011" "現金" Asset False
                            <> accountEvents 725002 "4001" "売上高" Income False
                            <> postedEntryEvents
                                725101
                                (read "2026-01-05")
                                "売上"
                                [(cash, Debit, 1234567, emptyLineTags), (sales, Credit, 1234567, emptyLineTags)]
                cells =
                    [ cs
                    | ItemRow _ cs <- masterRows (presentMaster Japanese (fromGregorian 2026 12 20) AccountsTab state)
                    , any ((== "1011") . T.strip) cs
                    ]
            cells `shouldSatisfy` any (elem "1,234,567")
        it "FR-HIS-012 先の日付の仕訳は、一覧の科目表と同じくまだ残高に入れない" do
            let
                cash = mkId 725001
                sales = mkId 725002
                state =
                    stateOf $
                        accountEvents 725001 "1011" "現金" Asset False
                            <> accountEvents 725002 "4001" "売上高" Income False
                            <> postedEntryEvents
                                725101
                                (read "2026-12-21")
                                "売上"
                                [(cash, Debit, 1234567, emptyLineTags), (sales, Credit, 1234567, emptyLineTags)]
                balanceOn day =
                    [ chartBalance row
                    | ItemRow (AccountItem row) _ <- masterRows (presentMaster Japanese day AccountsTab state)
                    , T.strip (chartCode row) == "1011"
                    ]
            balanceOn (fromGregorian 2026 12 20) `shouldBe` [0]
            balanceOn (fromGregorian 2026 12 21) `shouldBe` [1234567]
    describe "拠点・取引先・仕訳辞書" $ do
        it "marks the primary office" $ do
            s <- bookCreated
            case masterRows (presentMaster English (fromGregorian 2026 12 20) OfficesTab s) of
                [row] -> cellsOf row `shouldSatisfy` elem "primary"
                other -> expectationFailure ("expected one office, got " <> show other)
        it
            "shows an empty state for counterparties and journal templates of a new book"
            $ do
                s <- bookCreated
                masterEmpty (presentMaster English (fromGregorian 2026 12 20) CounterpartiesTab s)
                    `shouldSatisfy` (/= Nothing)
                let
                    templates = presentMaster English (fromGregorian 2026 12 20) TemplatesTab s
                masterRows templates `shouldBe` []
                masterEmpty templates `shouldSatisfy` (/= Nothing)

    describe "11.7 下部の案内は受け付けるキーから作る" $
        it "shows the tab keys and the key back" $ do
            s <- bookCreated
            masterHelp (presentMaster English (fromGregorian 2026 12 20) AccountsTab s) `shouldSatisfy` \h -> all (\part -> any (part `T.isInfixOf`) h) ["Tab", "Esc/m"]
