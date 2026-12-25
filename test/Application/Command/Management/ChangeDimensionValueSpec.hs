-- | 分析軸の値の変更（FR-MGT-001）。
module Application.Command.Management.ChangeDimensionValueSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Management.ChangeDimensionValue
import Application.Port.Management.ChangeDimensionValue
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "changeDimensionValue" do
    it "FR-MGT-001 changes only what is given" do
        s <- withDimension
        c <- expectCommitted (changeDimensionValue (envOn 2) s (change (Just "新製品 A") Nothing))
        contents c `shouldBe` [("A", "新製品 A", openedOn, Just (fromGregorian 2027 6 30))]
    it "MG3 removes the last day only when asked to" do
        s <- withDimension
        c <- expectCommitted (changeDimensionValue (envOn 2) s (change Nothing (Just Nothing)))
        contents c `shouldBe` [("A", "製品 A", openedOn, Nothing)]
    it "refuses a value that is not in the axis, and a blank reason, at once" do
        s <- withDimension
        requestErrors
            (changeDimensionValue (envOn 2) s ((change (Just "x") Nothing) {cvValue = "Z", cvReason = ""}))
            `shouldBe` [UnknownReference "Z", EmptyReason "reason"]


change :: Maybe Text -> Maybe (Maybe Day) -> ChangeDimensionValueRequest
change name end = ChangeDimensionValueRequest "製品" "A" Nothing name Nothing end "名称変更"


contents :: Committed r -> [(Text, Text, Day, Maybe Day)]
contents c =
    [ (valueCode v, valueName v, validFrom v, validTo v)
    | d <- findAllDimensions (managementOf c)
    , v <- Map.elems (dimensionValues d)
    ]
