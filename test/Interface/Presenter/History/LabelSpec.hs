-- | プレゼンター：ラベル（owl label、設計書 6.14.1）。
module Interface.Presenter.History.LabelSpec (spec) where

import Test.Hspec

import Domain.Label (mkLabelName)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.History
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.History.Label
import Support.Fixtures (expectRight, mkId)


tx :: Int -> Id 'KTx
tx = mkId


spec :: Spec
spec = describe "FR-VER-001 6.14.1 presentLabels" $ do
    let
        known = map tx [1, 2, 3]
        short = displayIdAmong known . tx
    it "says when there are no labels" $
        presentLabels Japanese known [] `shouldBe` [historyText Japanese LabelNone]
    it "lists each label with its Tx" $ do
        v1 <- expectRight "a label" (mkLabelName "v1")
        presentLabels Japanese known [(v1, [tx 2])]
            `shouldBe` [historyText Japanese (LabelEntry "v1" (short 2))]
    it "warns that a label attached on two branches cannot be used as a reference" $ do
        v1 <- expectRight "a label" (mkLabelName "v1")
        presentLabels English known [(v1, [tx 2, tx 3])]
            `shouldBe` [ historyText English (LabelEntry "v1" (short 2 <> historyText English Separator <> short 3))
                       , historyText English (LabelAmbiguous "v1")
                       ]
