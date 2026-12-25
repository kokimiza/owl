-- | 受け付けなかった引数の、直すところ（UX-001・UX-019、設計書 11.2）。
module Interface.Cli.DiagnosisSpec (spec) where

import Data.Foldable (for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Launch (launchErrorText)
import Interface.Cli (Command, LaunchError (..), Misuse (..), parseCommand)
import Interface.Cli.Diagnosis
import Interface.Cli.Usage (commandForms)


-- | 引数が受け付けられず、直すところと書き方が付くこと。
diagnose :: [String] -> IO (Misuse, [Text])
diagnose args = case explainMisuse args <$> either Just (const Nothing) (parseCommand args) of
    Just (Misused misuse forms) -> pure (misuse, forms)
    other -> fail ("expected a misused command, got " <> show other)


spec :: Spec
spec = describe "UX-001 UX-019 explainMisuse" $ do
    let
        misuse args = fst <$> diagnose args
    it "names an option that this form does not use, and shows only that form" $ do
        (found, forms) <- diagnose ["report", "pl", "--as-of", "2026-12-31"]
        found `shouldBe` NotUsedHere "--as-of"
        length forms `shouldBe` 1
        forms `shouldSatisfy` all ("owl report pl|journal " `T.isPrefixOf`)
        misuse ["items", "--bogus", "x"] `shouldReturn` NotUsedHere "--bogus"
    it "names a value that the option does not take" $ do
        misuse ["export", "journal", "--format", "text"] `shouldReturn` RefusesValue "--format" "text"
        misuse ["period", "add-year", "--from", "2026/01/01", "--to", "2026-12-31"]
            `shouldReturn` RefusesValue "--from" "2026/01/01"
        misuse ["report", "tb", "--period", "2026-01", "--as-of", "2026-12-31"]
            `shouldReturn` RefusesValue "--period" "2026-01"
    it "lists every required option that is missing" $ do
        misuse ["reverse", "JE-0123abcd"] `shouldReturn` NeedsOptions ("--date" :| ["--reason"])
        misuse ["opening", "--date", "2026-01-01", "--line", "1011:dr:1"]
            `shouldReturn` NeedsOptions ("--reason" :| [])
    it "does not call an option required when it is one of several ways to say the same thing" $ do
        let
            loan =
                [ "contract"
                , "terms"
                , "CTR-0123abcd"
                , "--lent"
                , "--principal"
                , "1"
                , "--date"
                , "2027-01-31"
                , "--rate"
                , "3"
                ]
            dues =
                ["--first", "2027-02-28", "--due", "month-end", "--every", "1", "--times", "2", "--holiday", "keep"]
        misuse (loan <> dues) `shouldReturn` NeedsOptions ("--repay" :| [])
        misuse (loan <> dues <> ["--repay", "maturity"]) `shouldReturn` NoSuchForm
    it "names an option without its value" $ do
        misuse ["reverse", "JE-0123abcd", "--date", "--reason", "r"] `shouldReturn` NeedsValue "--date"
        misuse ["reverse", "JE-0123abcd", "--date", "2026-01-01", "--reason"]
            `shouldReturn` NeedsValue "--reason"
    it "names a mistyped command instead of taking it for a book folder" $ do
        let
            explained args = either (explainMisuse args) (const ConflictingOptions) (parseCommand args)
        explained ["balance", "1021"] `shouldBe` UnknownCommand "balance"
        explained ["balance", "--as-of", "2027-12-31"] `shouldBe` UnknownCommand "balance"
        explained ["./books", "other"] `shouldBe` ExtraArgument "other"
        explained ["books", "--bogus"] `shouldBe` UnknownOption "--bogus"
    it "shows every form when the operation itself is unknown" $ do
        (found, forms) <- diagnose ["period", "frobnicate"]
        found `shouldBe` NoSuchForm
        length forms `shouldSatisfy` (> 2)
    it "every command shows its forms with --help" $
        for_ [minBound .. maxBound :: Command] \command ->
            for_ (take 1 (commandForms command)) \form -> do
                let
                    words' =
                        takeWhile
                            (\w -> not ("-" `T.isPrefixOf` w) && T.all (`notElem` ("|[(ABCDEFGHIJKLMNOPQRSTUVWXYZ" :: String)) w)
                            (drop 1 (T.words form))
                (found, forms) <- diagnose (map T.unpack (take 2 words') <> ["--help"])
                (command, found) `shouldBe` (command, HelpAsked)
                (command, filter (`notElem` commandForms command) (sort forms)) `shouldBe` (command, [])
    it "the message names the option and the forms, and explains shared parts" $ do
        let
            shown =
                launchErrorText
                    Japanese
                    ( explainMisuse
                        ["decide", "new"]
                        (either id (const ConflictingOptions) (parseCommand ["decide", "new"]))
                    )
        for_ ["owl decide new", "OUTLINE：--kind", "LINE：ACCOUNT"] \part -> T.isInfixOf part shown `shouldBe` True
        T.isInfixOf "owl report" shown `shouldBe` False
