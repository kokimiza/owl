{- | 確定した記録の変わり方を読むコマンド（設計書 6.17.6 K11・6.17.8・6.17.9）を、実際の帳簿で動かす：
報告版の系譜（FR-RPT-026）・後発事象の日付（FR-RPT-027）・当期訂正と再開訂正（FR-COR-013）。
-}
module Interface.Controller.Reporting.ChangesSpec (spec) where

import Data.Foldable (traverse_)
import Test.Hspec

import Data.Text qualified as T

import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


purchaseOn :: Run -> String -> IO Outcome
purchaseOn run date =
    must
        run
        [ "add"
        , "仕入"
        , "--date"
        , date
        , "--desc"
        , "機材の購入"
        , "--line"
        , "1111:dr:100000"
        , "--line"
        , "2012:cr:100000"
        , "--treatment"
        , "有形固定資産計上"
        , "--reason"
        , "事業用の機材"
        ]


-- | 警告をすべて承認して締め、締めの ID を返す。
closeMonth :: Run -> String -> IO String
closeMonth run month = do
    checked <- run ["close", month, "--dry-run"]
    let
        checks = [T.unpack w | w <- T.words (said checked), T.isPrefixOf "CHK-" w]
    closed <- must run (["close", month] <> concat [["--ack", c <> "=確かめた"] | c <- checks])
    firstWord "CLS-" closed


spec :: Spec
spec = do
    describe "FR-COR-013 owl journal show" $ do
        it "K11 FR-COR-013 tells a correction in a later period from one after reopening, with the reason" $
            withCommands \_ run -> do
                first' <- purchaseOn run "2027-02-10" >>= firstWord "JE-"
                second <- purchaseOn run "2027-02-12" >>= firstWord "JE-"
                third <- purchaseOn run "2027-02-14" >>= firstWord "JE-"
                let
                    reversedOn entry date =
                        must run ["reverse", entry, "--date", date, "--reason", "誤り"]
                            >>= \outcome -> pure (filter (/= entry) (wordsWith "JE-" outcome))
                inOpen <- reversedOn first' "2027-02-20"
                _ <- closeMonth run "2027-01"
                close <- closeMonth run "2027-02"
                inLater <- reversedOn second "2027-03-05"
                _ <- must run ["period", "reopen", close, "--reason", "支払の誤り"]
                inReopened <- reversedOn third "2027-02-28"
                let
                    shown ids = T.unlines <$> traverse (\i -> said <$> must run ["journal", "show", i]) ids
                -- 後で締めても、訂正を記録したときに開いていた期間の訂正のまま
                open <- shown inOpen
                open `shouldSatisfy` T.isInfixOf "original entry was open"
                later <- shown inLater
                traverse_ (\part -> later `shouldSatisfy` T.isInfixOf part) ["later period", "2027-02"]
                reopened <- shown inReopened
                traverse_ (\part -> reopened `shouldSatisfy` T.isInfixOf part) ["reopened", T.pack close, "支払の誤り"]
                plain <- shown [first']
                plain `shouldSatisfy` not . T.isInfixOf "Correction timing"
