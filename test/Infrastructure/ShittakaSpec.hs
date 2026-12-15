-- | shittaka を実際に起動する探索検索（FR-SRH-001・004・007・010、要件定義 8.31.5 の受入基準 1・2・7）。
module Infrastructure.ShittakaSpec (spec) where

import Data.Either (isLeft)
import Data.Text (Text)
import System.Directory (exeExtension)
import System.FilePath ((<.>), (</>))
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.Shittaka (exploreOnce)
import Query.ExploratorySearch
import Support.Platform (hushwayExecutable, shittakaExecutable, within)


doc :: Int -> Text -> SearchDocument
doc n = SearchDocument (JournalKey (Id (UUID.fromWords 0 0 0 (fromIntegral n))))


query :: Text -> IO ExploreQuery
query t = either (fail . show) pure (mkExploreQuery t 10)


spec :: Spec
spec = within 120 $ describe "exploreOnce" do
    let
        docs = [doc 1 "コピー用紙 文具店", doc 2 "電気料金 事務所", doc 3 "取引先との打合せの飲食代"]
    it "FR-SRH-001 returns the identifier of the document that matches the query" do
        exe <- shittakaExecutable
        q <- query "電気料金"
        result <- exploreOnce exe docs q
        fmap (map fst) result `shouldBe` Right [documentId (doc 2 "")]
    it "FR-SRH-001 answers an empty list when nothing matches or nothing is indexed" do
        exe <- shittakaExecutable
        q <- query "zebra"
        exploreOnce exe docs q `shouldReturn` Right []
        q' <- query "電気料金"
        exploreOnce exe [] q' `shouldReturn` Right []
    it "FR-SRH-004 reports a duplicate identifier in the projection as a rejection" do
        exe <- shittakaExecutable
        q <- query "電気料金"
        exploreOnce exe [doc 1 "電気料金", doc 1 "コピー用紙"] q
            `shouldReturn` Left (SearchRejected RejectedDuplicate)
    it "FR-SRH-007 reports a missing executable without failing" do
        q <- query "電気料金"
        exploreOnce ("crates" </> "target" </> "no-such-shittaka" <.> exeExtension) docs q
            `shouldReturn` Left SearchMissing
    it "FR-SRH-010 does not take another program's answers as search results" do
        -- hushway は同じ形の Hello を送るが、探索検索の要求を理解せずに終わる
        exe <- hushwayExecutable
        q <- query "電気料金"
        result <- exploreOnce exe docs q
        result `shouldSatisfy` isLeft
