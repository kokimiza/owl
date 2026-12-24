-- | 変更履歴（owl log、設計書 6.14.2）。
module Query.LogSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.Label (LabelEvent (..), mkLabelName)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..), displayId)
import Domain.Shared.Reason (reasonToText)
import Query.Log
import Support.Fixtures (expectRight, lastOf, mkId)
import Support.History (History (..), closingHistory)


txs :: History -> [(TxHeader, [DomainEvent])]
txs h = [(recorded, toList events) | (recorded, events) <- historyTxs h]


header :: Int -> TxLink -> TxHeader
header n link =
    TxHeader
        (mkId 900)
        (mkId n)
        link
        (declaredUser "test")
        (UTCTime (fromGregorian 2027 1 1) (fromIntegral n))


spec :: Spec
spec = describe "FR-HIS-001 FR-HIS-002 6.14.2 owl log" do
    it "lists every Tx in topological order, however the history is given" $ do
        h <- closingHistory
        entries <- expectRight "the log" (transactionLog Map.empty Nothing (reverse (txs h)))
        map logTx entries `shouldBe` map (txId . fst) (txs h)
    it "shows the kinds of events, the reasons and the device of each Tx" $ do
        h <- closingHistory
        let
            peer = UUID.fromWords64 1 2
            authors = Map.fromList [(txId t, peer) | (t, _) <- txs h]
        entries <- expectRight "the log" (transactionLog authors Nothing (txs h))
        reopened <- lastOf "the reopening" entries
        logEvents reopened `shouldBe` ["FiscalYearReopened"]
        map reasonToText (logReasons reopened) `shouldBe` ["決算の修正"]
        logPeer reopened `shouldBe` Just peer
        logActor reopened `shouldBe` declaredUser "owner"
    it "FR-DIF-010 names the records each Tx touched, not the Tx itself" $ do
        h <- closingHistory
        entries <- expectRight "the log" (transactionLog Map.empty Nothing (txs h))
        reopened <- lastOf "the reopening" entries
        logRecords reopened `shouldNotBe` []
        map (Id . snd) (logRecords reopened) `shouldNotContain` [logTx reopened]
        [ e
          | e <- entries
          , Just (_, u) <- [listToMaybe (logRecords e)]
          , Right [] <- [transactionLog Map.empty (Just (UUID.toText u)) (txs h)]
          ]
            `shouldBe` []
    it "FR-DIF-010 names each record with the prefix of its kind" $ do
        h <- closingHistory
        entries <- expectRight "the log" (transactionLog Map.empty Nothing (txs h))
        let
            records = concatMap logRecords entries
        records `shouldSatisfy` (not . null)
        -- 種類の分かる記録（帳簿の作成で触れる勘定科目以外の記録）は、すべて接頭辞を持つ
        [u | (Nothing, u) <- records] `shouldBe` []
    it "shows only the Txs that touch the given record" $ do
        h <- closingHistory
        (target, _) <- lastOf "the last Tx" (txs h)
        entries <- expectRight "the log" (transactionLog Map.empty (Just (displayId (txId target))) (txs h))
        map logTx entries `shouldBe` [txId target]
    it
        "FR-DST-006 always shows a merge with its parents, and a resolution with the Txs it excluded and why"
        $ do
            let
                branches = [(header 1 Genesis, []), (header 2 (Follows (mkId 1)), []), (header 3 (Follows (mkId 1)), [])]
            merged <-
                expectRight
                    "the log"
                    ( transactionLog
                        Map.empty
                        Nothing
                        (branches <> [(header 4 (Merges (mkId 2 :| [mkId 3]) [mkId 3]), [])])
                    )
            map logKind merged `shouldBe` [OrdinaryTx, OrdinaryTx, OrdinaryTx, MergeTx]
            map logParents merged `shouldBe` [[], [mkId 1], [mkId 1], [mkId 2, mkId 3]]
            resolved <-
                expectRight
                    "the log"
                    ( transactionLog
                        Map.empty
                        Nothing
                        (branches <> [(header 4 (Resolves (mkId 2 :| [mkId 3]) [] [mkId 3] "keep A"), [])])
                    )
            lastOf "the resolution" (map logKind resolved) `shouldReturn` ResolutionTx [mkId 3] "keep A"
    it "shows the labels attached to each Tx" $ do
        name <- expectRight "a label name" (mkLabelName "filed-2027")
        let
            history =
                [(header 1 Genesis, []), (header 2 (Follows (mkId 1)), [LabelEvent (LabelAttached name (mkId 1))])]
        entries <- expectRight "the log" (transactionLog Map.empty Nothing history)
        map logLabels entries `shouldBe` [[name], []]
    it "refuses a target that matches nothing, several records, or is malformed" $ do
        h <- closingHistory
        transactionLog Map.empty (Just "JE-ffffffff") (txs h) `shouldBe` Left (UnknownTarget "JE-ffffffff")
        transactionLog Map.empty (Just "not an id") (txs h) `shouldBe` Left (MalformedTarget "not an id")
        transactionLog Map.empty (Just "abc") (txs h) `shouldBe` Left (MalformedTarget "abc")
        let
            -- 末尾の 6 桁が同じで、上の桁だけが違う 2 つの Tx
            twin n link =
                TxHeader
                    (mkId 900)
                    (Id (UUID.fromWords64 n 0xabcdef))
                    link
                    (declaredUser "test")
                    (UTCTime (fromGregorian 2027 1 1) 0)
        transactionLog
            Map.empty
            (Just "abcdef")
            [(twin 1 Genesis, []), (twin 2 (Follows (Id (UUID.fromWords64 1 0xabcdef))), [])]
            `shouldBe` Left (AmbiguousTarget "abcdef")
