-- | 仮想帳簿のコマンドの構文（設計書 11.2）。
module Interface.Cli.SandboxSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Interface.Cli


spec :: Spec
spec = describe "owl sandbox の構文" do
    for_
        [ (["new", "試算"], NewSandboxAction "試算" Nothing)
        , (["new", "試算", "--from", "TX-1"], NewSandboxAction "試算" (Just "TX-1"))
        , (["list"], ListSandboxesAction)
        , (["switch", "SBX-1"], SwitchSandboxAction "SBX-1")
        , (["leave"], LeaveSandboxAction)
        , (["diff"], DiffSandboxAction Nothing Nothing)
        ,
            ( ["diff", "SBX-1", "--as-of", "2027-03-31"]
            , DiffSandboxAction (Just "SBX-1") (Just (fromGregorian 2027 3 31))
            )
        , (["discard", "SBX-1"], DiscardSandboxAction "SBX-1")
        ]
        \(args, action) ->
            it ("FR-MGT-008 " <> unwords args) $
                snd <$> parseCommand ("sandbox" : args) `shouldBe` Right (Sandboxes "." action)
    for_
        [ []
        , ["new"]
        , ["new", "a", "b"]
        , ["new", "a", "--from"]
        , ["list", "x"]
        , ["switch"]
        , ["switch", "a", "b"]
        , ["leave", "x"]
        , ["diff", "a", "--as-of", "2027-02-30"]
        , ["discard"]
        , ["merge", "a"]
        ]
        \args ->
            it ("FR-MGT-008 使い方を示す：" <> show args) $
                parseCommand ("sandbox" : args) `shouldBe` Left (CommandUsage Sandbox)
