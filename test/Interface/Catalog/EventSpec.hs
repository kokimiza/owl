-- | 変更の種類の名前（6.14.2・6.25.5）。すべてのイベントに、構成子の名前ではない言葉がある。
module Interface.Catalog.EventSpec (spec) where

import Data.Data (Constr, dataTypeConstrs, dataTypeOf, fromConstr, gmapQ, showConstr)
import Data.List (sort)
import Data.Text (Text)
import Test.Hspec

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (JournalEvent (JournalPosted))
import Interface.Catalog.Event
import Interface.Catalog.Language (Language (..))
import Support.Fixtures (mkId)


-- | 記録しうるすべてのイベントの種類の名前。型の情報だけを読むので、構成子の中身は評価しない。
everyEventName :: [Text]
everyEventName = map (T.pack . showConstr) (concatMap kindsOf contexts)
    where
        contexts = dataTypeConstrs (dataTypeOf (JournalEvent (JournalPosted (mkId 1) mempty)))
        kindsOf :: Constr -> [Constr]
        kindsOf wrapper = concat (gmapQ (dataTypeConstrs . dataTypeOf) (fromConstr wrapper :: DomainEvent))


spec :: Spec
spec = describe "6.14.2 eventNameText" do
    it "has words for every kind of event in both languages" do
        length everyEventName `shouldSatisfy` (> 150)
        [n | n <- everyEventName, lang <- [English, Japanese], eventNameText lang n == n] `shouldBe` []
    it "never gives two kinds the same words" do
        let
            japanese = map (eventNameText Japanese) (Set.toList (Set.fromList everyEventName))
        sort japanese `shouldBe` Set.toList (Set.fromList japanese)
    it "shows a name it does not know as it is" $
        eventNameText Japanese "Unheard" `shouldBe` "Unheard"
