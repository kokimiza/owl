module Main (main) where

import System.IO (hSetEncoding, stdout, utf8)

import Data.Text.IO qualified as TIO

import Haraglide.Locale (LocalePreference (..), mkLocale, resolveLocale)

import Messages.Dispatch qualified as Dispatch
import Messages.En qualified as En
import Messages.Ja qualified as Ja


main :: IO ()
main = do
    hSetEncoding stdout utf8
    TIO.putStrLn En.appTitle
    TIO.putStrLn (En.greeting "yu")
    TIO.putStrLn (Ja.greeting "yu")
    TIO.putStrLn (En.inbox 1)
    TIO.putStrLn (En.inbox 5)
    TIO.putStrLn (Ja.inbox 5)
    let
        requireLocale = maybe (fail "Invalid example locale") pure . mkLocale
    en <- requireLocale "en"
    ja <- requireLocale "ja"
    region <- requireLocale "ja-JP"
    let
        locale =
            resolveLocale
                [en, ja]
                LocalePreference {
                    preferredExplicit = Nothing
                    , preferredEnvironment = [region]
                    , preferredFallback = en
                    }
    TIO.putStrLn (Dispatch.greeting locale "yu")
