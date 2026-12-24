-- | コントローラー：設定の画面のキー操作（UX-019）。
module Interface.Controller.Preferences.SettingsSpec (spec) where

import Test.Hspec

import Interface.Catalog.Language (Language (..))
import Interface.Controller.Preferences.Settings
import Interface.Preferences


spec :: Spec
spec = do
    describe "adjust" $ do
        it "UX-019 steps the language and wraps around at both ends" $ do
            map prefLanguage (take 3 (iterate (adjust [] LanguageRow Next) defaultPreferences))
                `shouldBe` [Japanese, English, Japanese]
            prefLanguage (adjust [] LanguageRow Previous defaultPreferences) `shouldBe` English
        it "steps the theme through every theme" $
            map prefTheme (take 16 (iterate (adjust [] ThemeRow Next) defaultPreferences))
                `shouldBe` [ Business
                           , Phosphor
                           , Amber
                           , Retro
                           , CobaltPaper
                           , IndigoCream
                           , VioletApricot
                           , PinkNoir
                           , LimeCircuit
                           , EmeraldIvory
                           , LemonIndigo
                           , RaspberrySky
                           , MintAbyss
                           , PalmSilver
                           , Monochrome
                           , Business
                           ]
        it "steps the pulse seconds through the choices in order and wraps around" $ do
            let
                from2 = defaultPreferences {prefPulseSeconds = 2}
            map prefPulseSeconds (take (length pulseChoices + 1) (iterate (adjust [] PulseRow Next) from2))
                `shouldBe` pulseChoices <> [2]
            prefPulseSeconds (adjust [] PulseRow Previous from2) `shouldBe` 30
        it "changes only the selected row" $ do
            let
                p = adjust [] PulseRow Next defaultPreferences
            (prefLanguage p, prefTheme p)
                `shouldBe` (prefLanguage defaultPreferences, prefTheme defaultPreferences)
            prefPulseSeconds (adjust [] LanguageRow Next defaultPreferences)
                `shouldBe` prefPulseSeconds defaultPreferences
        it "puts a duration that is not a choice back on the first choice" $
            prefPulseSeconds (adjust [] PulseRow Next defaultPreferences {prefPulseSeconds = 7}) `shouldBe` 2
        it "11.7.4 steps the user of this device through the users of the book, and no user" $
            map prefDefaultActor (take 4 (iterate (adjust ["a", "b"] ActorRow Next) defaultPreferences))
                `shouldBe` [Nothing, Just "a", Just "b", Nothing]
        it "FR-ACT-010 never offers a session longer than 12 hours" $ do
            map prefSessionHours (take 6 (iterate (adjust [] SessionRow Next) defaultPreferences))
                `shouldBe` [12, 1, 2, 4, 8, 12]
            maximum sessionChoices `shouldBe` 12
    describe "moveRow" $ do
        it "moves down and up through the rows" $ do
            map (moveRow Next) [LanguageRow, ThemeRow] `shouldBe` [ThemeRow, PulseRow]
            map (moveRow Previous) [ThemeRow, PulseRow] `shouldBe` [LanguageRow, ThemeRow]
        it "stops at the ends instead of wrapping" $ do
            moveRow Next SignOutRow `shouldBe` SignOutRow
            moveRow Previous LanguageRow `shouldBe` LanguageRow
