-- | 帳簿の検査の表示と終了コード（@owl check@、21.3、設計書 11.6）。
module Interface.Presenter.Book.CheckSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Domain.Book (BookState, emptyBookState)
import Domain.Shared.Check
import Infrastructure.OpenBook (BookCheck (..), LoadReport (..), checkBook, data BehindControl)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Check (presentCheck)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.AppFixtures
import Support.Fixtures (checkedNow, expectRight)
import Support.History
import Support.Store
import Support.TempDir (withTempDir)

import Domain.Book qualified as Domain


-- | 正常に読めた帳簿の検査の結果。
soundWith :: BookState -> [CheckResult] -> BookCheck
soundWith state reviews =
    BookCheck {
        checkedTxs = 1
        , checkedTips = 1
        , checkedReport = LoadReport [] [] [] Nothing [] False False
        , checkedState = state
        , checkedReviews = reviews
        , checkedPending = []
        , checkedOrphans = Right []
        , checkedNotices = []
        }


-- | その状態になった検証。
reviewed :: CheckId -> CheckStatus -> CheckResult
reviewed key status = mkCheckResult key status [Finding []]


spec :: Spec
spec = describe "21.3 owl check" do
    it
        "FR-VER-006 21.3 shows every check with its status, so that one not run is not taken for one passed"
        do
            s <- bookCreated
            let
                Outcome notice _ =
                    presentCheck
                        Japanese
                        (Right (soundWith s [reviewed "CHK-INT-01" Passed, reviewed "CHK-REC-01" NotChecked]))
                row key = filter (T.isInfixOf key) (noticeLines notice)
            map (T.isInfixOf "合格") (row "CHK-INT-01") `shouldBe` [True]
            map (T.isInfixOf "未検証") (row "CHK-REC-01") `shouldBe` [True]
    it "11.6 ends with 1 for an error, 3 for a warning or a check not run, and 0 otherwise" do
        s <- bookCreated
        let
            exitOf statuses =
                outcomeExit
                    (presentCheck Japanese (Right (soundWith s [reviewed "CHK-JNL-01" x | x <- statuses])))
        map (\x -> exitOf [x]) [Passed, Info, NotApplicable, Warning, NotChecked, Error]
            `shouldBe` [0, 0, 0, 3, 3, 1]
        exitOf [Warning, Error, Passed] `shouldBe` 1
        noticeTone
            (outcomeNotice (presentCheck Japanese (Right (soundWith s [reviewed "CHK-JNL-01" Error]))))
            `shouldBe` Failed
    it "shows a rolled-back folder as a warning and ends with 3" do
        s <- bookCreated
        let
            checked = (soundWith s []) {checkedNotices = [BehindControl]}
            Outcome notice code = presentCheck Japanese (Right checked)
            Outcome sound _ = presentCheck Japanese (Right (soundWith s []))
        code `shouldBe` 3
        length (noticeLines notice) `shouldBe` length (noticeLines sound) + 1
    it "7.1 21.3 checks the stored book itself, and reports the inventory as checked" $
        withTempDir \root -> do
            h <- closingHistory
            saveHistory root h
            checked <-
                expectRight "the check of the stored book" =<< checkBook testKeys testPeer checkedNow root
            let
                statusOf key = [checkStatus c | c <- checkedReviews checked, checkId c == key]
                own = Domain.checkBook Domain.emptyCheckInputs {Domain.checkedAt = Just checkedNow} (historyState h)
            statusOf "CHK-INT-04" `shouldBe` [Passed]
            filter ((/= "CHK-INT-04") . checkId) (checkedReviews checked)
                `shouldMatchList` filter ((/= "CHK-INT-04") . checkId) own
            own `shouldNotBe` []
    it "21.3 shows no checks when there is no book yet" do
        let
            Outcome notice code = presentCheck Japanese (Right ((soundWith emptyBookState []) {checkedTxs = 0}))
        code `shouldBe` 0
        noticeLines notice `shouldSatisfy` all (not . T.isInfixOf "CHK-")
