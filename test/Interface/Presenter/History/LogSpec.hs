-- | プレゼンター：変更履歴（owl log、設計書 6.14.2）。
module Interface.Presenter.History.LogSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (TimeZone, hoursToTimeZone, utc)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Label (mkLabelName)
import Domain.Shared.Actor (actorNameText, declaredUser)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong, displaySuffixAmong)
import Domain.Shared.Reason (mkReason)
import Interface.Catalog.Cli.History
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.History.Log
import Query.Log (LogEntry (..), LogError (..), TxKind (..))
import Query.Reference (ReferenceError (..))
import Support.Fixtures (expectRight, mkId)


tx :: Int -> Id 'KTx
tx = mkId


entry :: Int -> TxKind -> [Int] -> LogEntry
entry n kind parents =
    LogEntry
        (tx n)
        (map tx parents)
        kind
        (UTCTime (fromGregorian 2027 1 1) 0)
        (declaredUser "owner")
        Nothing
        ["JournalPosted"]
        []
        []
        []


known :: [Int]
known = [1 .. 4]


present :: LogEntry -> [T.Text]
present = presentEntry Japanese (logFormat utc (map tx known) [] actorNameText)


presentIn :: TimeZone -> [UUID.UUID] -> LogEntry -> [T.Text]
presentIn zone mentioned = presentEntry Japanese (logFormat zone (map tx known) mentioned actorNameText)


short :: Int -> T.Text
short = displayIdAmong (map tx known) . tx


spec :: Spec
spec = describe "FR-HIS-001 FR-HIS-002 6.14.2 presentLog" $ do
    it "shows the Tx, when, who and from which device" $ do
        let
            peer = UUID.fromWords64 1 2
        take 1 (present (entry 2 OrdinaryTx [1]) {logPeer = Just peer})
            `shouldBe` [historyText Japanese (LogHeader (short 2) "2027-01-01T00:00:00+00:00" "owner" (UUID.toText peer))]
        take 1 (present (entry 2 OrdinaryTx [1]))
            `shouldBe` [ historyText
                            Japanese
                            (LogHeader (short 2) "2027-01-01T00:00:00+00:00" "owner" (historyText Japanese UnknownPeer))
                       ]
    it "names the parents, or says the Tx is the first one" $ do
        present (entry 1 OrdinaryTx []) `shouldContain` [historyText Japanese LogRoot]
        present (entry 4 MergeTx [2, 3])
            `shouldContain` [historyText Japanese (LogParents (short 2 <> historyText Japanese Separator <> short 3))]
    it "FR-DST-006 always marks a merge, and a resolution with the Txs it excluded and why" $ do
        present (entry 4 MergeTx [2, 3]) `shouldContain` [historyText Japanese LogMerge]
        present (entry 4 (ResolutionTx [tx 3] "重複") [2, 3])
            `shouldContain` [historyText Japanese (LogResolution (short 3) "重複")]
        present (entry 2 OrdinaryTx [1]) `shouldNotContain` [historyText Japanese LogMerge]
    it "shows the reasons, and the labels only when there are some" $ do
        reason <- expectRight "a reason" (mkReason "決算の修正")
        label <- expectRight "a label" (mkLabelName "v1")
        present (entry 2 OrdinaryTx [1]) {logReasons = [reason], logLabels = [label]}
            `shouldContain` [historyText Japanese (LogReason "決算の修正"), historyText Japanese (LogLabels "v1")]
        present (entry 2 OrdinaryTx [1]) `shouldNotContain` [historyText Japanese (LogLabels mempty)]
    it
        "FR-DIF-010 names the records the Tx touched by a suffix unique in the book, so they can be traced"
        $ do
            let
                record = UUID.fromWords64 7 0x100000008
                neighbour = UUID.fromWords64 9 0x200000008
                mentioned = [record, neighbour]
            presentIn utc mentioned (entry 2 OrdinaryTx [1]) {logRecords = [(Nothing, record)]}
                `shouldContain` [historyText Japanese (LogRecords "100000008")]
            presentIn utc mentioned (entry 2 OrdinaryTx [1]) {logRecords = [(Just "JE", record)]}
                `shouldContain` [historyText Japanese (LogRecords "JE-100000008")]
            displaySuffixAmong mentioned record `shouldBe` "100000008"
            presentIn utc [record] (entry 2 OrdinaryTx [1]) {logRecords = [(Nothing, record)]}
                `shouldContain` [historyText Japanese (LogRecords "00000008")]
            present (entry 2 OrdinaryTx [1]) `shouldNotContain` [historyText Japanese (LogRecords mempty)]
    it "6.14.2 shows when in this device's time zone, with the offset" $
        take 1 (presentIn (hoursToTimeZone 9) [] (entry 2 OrdinaryTx [1]))
            `shouldBe` [ historyText
                            Japanese
                            (LogHeader (short 2) "2027-01-01T09:00:00+09:00" "owner" (historyText Japanese UnknownPeer))
                       ]
    it
        "6.14.2 counts repeated kinds of change instead of repeating them, in the order they first appear"
        $ present
            (entry 1 OrdinaryTx []) {
                logEvents = ["BookCreated", "AccountAdded", "AccountAdded", "PolicyAdopted", "AccountAdded"]
                }
            `shouldContain` [ historyText
                                Japanese
                                ( LogEvents
                                    ( T.intercalate
                                        (historyText Japanese Separator)
                                        ["BookCreated", historyText Japanese (LogEventCount "AccountAdded" 3), "PolicyAdopted"]
                                    )
                                )
                            ]
    it "says when nothing matches, and that attestations are not shown" $ do
        presentLog English (logFormat utc [] [] actorNameText) [] `shouldBe` [historyText English LogEmpty]
        presentLog English (logFormat utc (map tx known) [] actorNameText) [entry 1 OrdinaryTx []]
            `shouldEndWith` [historyText English LogNote]
    it "lists the candidates of an ambiguous reference, and names the malformed one" $ do
        presentReferenceError English (map tx known) (AmbiguousReference "v1" [tx 2, tx 3])
            `shouldBe` historyText
                English
                (AmbiguousReferenceText "v1" (short 2 <> historyText English Separator <> short 3))
        presentLogError English [] (MalformedTarget "x!")
            `shouldBe` historyText English (MalformedReferenceText "x!")
        presentLogError English [] (LogLineage []) `shouldBe` historyText English LineageText
