-- | 利用者設定：言語・カラーテーマ・通信の表示の秒数（設計書 11.7.2, NFR-REL-005）。
module Interface.PreferencesSpec (spec) where

import Control.Exception (bracket)
import Data.Foldable (traverse_)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS

import Interface.Catalog.Language (Language (..))
import Interface.Preferences
import Support.TempDir (withTempDir)


-- | 設定のフォルダを一時フォルダに、環境の言語を英語にして動かす。
withSettings :: (FilePath -> IO a) -> IO a
withSettings body = withTempDir \dir ->
    withVariable "XDG_CONFIG_HOME" dir (withVariable "OWL_LANG" "en" (preferencesFile >>= body))
    where
        withVariable name value =
            bracket (lookupEnv name <* setEnv name value) (maybe (unsetEnv name) (setEnv name)) . const


spec :: Spec
spec = describe "Preferences" $ do
    it "DEC-040 starts in English with the business theme and six-second lines" $
        defaultPreferences `shouldBe` Preferences English Business 6 Nothing True 12 False
    it "offers the default duration among the choices, in ascending order" $ do
        prefPulseSeconds defaultPreferences `elem` pulseChoices `shouldBe` True
        and (zipWith (<) pulseChoices (drop 1 pulseChoices)) `shouldBe` True
    it "uses the defaults when nothing has been saved yet" $ withTempDir \dir ->
        loadPreferences (dir </> "settings.json") `shouldReturn` Right defaultPreferences
    it "reads back what it saved, creating the folder" $ withTempDir \dir -> do
        let
            file = dir </> "owl" </> "settings.json"
            chosen = Preferences Japanese Amber 15 (Just "actor-id") False 4 True
        savePreferences file chosen `shouldReturn` Right ()
        loadPreferences file `shouldReturn` Right chosen
    it "reads settings saved before the sign-in settings existed, with their defaults" $ withTempDir \dir -> do
        let
            file = dir </> "settings.json"
        BS.writeFile
            file
            "{\"version\":1,\"language\":\"en\",\"theme\":\"amber\",\"pulseSeconds\":4,\"defaultActor\":\"a\"}"
        loadPreferences file `shouldReturn` Right (Preferences English Amber 4 (Just "a") True 12 False)
    it "every language and theme survives a round trip" $ withTempDir \dir -> do
        let
            file = dir </> "settings.json"
            every =
                [ Preferences l t s Nothing True 8 False
                | l <- [minBound .. maxBound]
                , t <- [minBound .. maxBound]
                , s <- pulseChoices
                ]
        length every `shouldBe` 2 * 15 * 8
        traverse_
            ( \p -> do
                savePreferences file p `shouldReturn` Right ()
                loadPreferences file `shouldReturn` Right p
            )
            every
    it "NFR-REL-005 reports an unreadable file instead of silently using the defaults" $ withTempDir \dir -> do
        let
            file = dir </> "settings.json"
        traverse_
            ( \bytes -> do
                BS.writeFile file bytes
                loadPreferences file `shouldReturn` Left (PreferencesUnreadable file)
            )
            [ "not json"
            , "{\"version\":1,\"language\":\"fr\",\"theme\":\"phosphor\",\"pulseSeconds\":6}"
            , "{\"version\":1,\"language\":\"en\",\"theme\":\"neon\",\"pulseSeconds\":6}"
            , "{\"version\":1,\"language\":\"en\",\"theme\":\"phosphor\",\"pulseSeconds\":7}"
            , "{\"version\":1,\"language\":\"en\",\"theme\":\"phosphor\",\"pulseSeconds\":6,\"sessionHours\":13}"
            , "{\"version\":2,\"language\":\"en\",\"theme\":\"phosphor\",\"pulseSeconds\":6}"
            ]
    it "NFR-REL-005 reports a file it cannot write" $ withTempDir \dir -> do
        let
            blocker = dir </> "blocker"
        BS.writeFile blocker "a file where the folder should be"
        savePreferences (blocker </> "settings.json") defaultPreferences
            `shouldReturn` Left (PreferencesNotSaved (blocker </> "settings.json"))
    describe "saveDefaultActor" $ do
        it "DEC-020 keeps the language the environment chose when nothing was saved yet" $ withSettings \file -> do
            saveDefaultActor "a" `shouldReturn` Right ()
            loadPreferences file
                `shouldReturn` Right defaultPreferences {prefLanguage = English, prefDefaultActor = Just "a"}
        it "keeps the other saved settings" $ withSettings \file -> do
            let
                saved = Preferences Japanese Amber 15 Nothing False 4 True
            savePreferences file saved `shouldReturn` Right ()
            saveDefaultActor "a" `shouldReturn` Right ()
            loadPreferences file `shouldReturn` Right saved {prefDefaultActor = Just "a"}
        it "NFR-REL-005 reports an unreadable file and leaves it as it was" $ withSettings \file -> do
            savePreferences file defaultPreferences `shouldReturn` Right ()
            BS.writeFile file "not json"
            saveDefaultActor "a" `shouldReturn` Left (PreferencesUnreadable file)
            BS.readFile file `shouldReturn` "not json"
    describe "resolveLanguage (DEC-020)" $ do
        it "prefers the saved setting over the environment" $ do
            resolveLanguage (Just English) ["ja_JP.UTF-8"] `shouldBe` English
            resolveLanguage (Just Japanese) ["en_US.UTF-8"] `shouldBe` Japanese
        it "uses the environment when nothing is saved" $ do
            resolveLanguage Nothing ["ja"] `shouldBe` Japanese
            resolveLanguage Nothing ["ja_JP.UTF-8"] `shouldBe` Japanese
            resolveLanguage Nothing ["en", "ja"] `shouldBe` English
            resolveLanguage Nothing ["fr_FR.UTF-8", "ja"] `shouldBe` Japanese
        it "falls back to English for unknown or empty environments" $ do
            resolveLanguage Nothing [] `shouldBe` English
            resolveLanguage Nothing ["C", "POSIX"] `shouldBe` English
            resolveLanguage Nothing [""] `shouldBe` English
