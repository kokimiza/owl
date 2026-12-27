-- | 抹消の宣言の後で実体を消してよいか、並行した記録と合わせても宣言が成り立つか（設計書 9.15.4、6.5 の MG3）。
module Domain.Book.ErasureSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed (..), freshId)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Run (commitCommands)
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Application.Port.Resolve.Reference (displayCounterpartyIn)
import Domain.Book hiding (createBook)
import Domain.Book.Erasure
import Domain.Book.Merge
import Domain.Book.Merge.Fixture
import Domain.Fact (FactDates (..), InitialFactStatus (..))
import Domain.LegalRule (LegalRuleCommand (AdoptRuleSet))
import Domain.Master.Counterparty (CounterpartyCommand (RegisterCounterparty), CounterpartyId)
import Domain.Membership (PeerId)
import Domain.Preservation
    ( BooksRetention (..)
    , PreservationCommand (ClassifyEvidence)
    , PreservationProfile (..)
    )
import Domain.Redaction
import Domain.Shared.Id (Id, Kind (KTx))
import Support.AppFixtures (createRequest, dummyPeer, evidenceRequest, purchaseContent)
import Support.Fixtures (expectRight, lastOf, mkId, reason, supplierInput)
import Support.History
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.Taxpayer qualified as Taxpayer


-- | 保存期間を計算できる帳簿に取引先を登録したところ。登録した Tx と取引先。
registered :: IO (History, Id 'KTx, CounterpartyId)
registered = do
    rules <- bundledRules
    profile <- individualProfile 2027
    h <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        _ <- commit r "taxpayer" \e s ->
            commitCommands e s $
                WriteLegalRules (AdoptRuleSet rules)
                    :| [ WriteTaxpayer
                            (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                       , WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)
                       ]
        commit r "counterparty" \e s ->
            commitCommands e s (WriteCounterparty (RegisterCounterparty (freshId 1 e) supplierInput) :| [])
    tx <- lastOf "the counterparty" (baseTxs h)
    pure (h, txId (fst tx), freshId 1 (historyEnv 3))


-- | 取引先の名前の抹消。2027 年の帳簿の保存期間が過ぎた日で評価する。
redacting :: Word64 -> Id 'KTx -> Text -> BookState -> IO StoredTx
redacting seed tx field state =
    stored
        <$> fork
            seed
            ( \e s ->
                commitCommands
                    e
                    s
                    ( Redact
                        ( RedactValues
                            (RedactableValue tx 0 0 field (fromGregorian 2027 3 1) [] :| [])
                            (reason "本人の求め")
                            (fromGregorian 2060 1 1)
                        )
                        :| []
                    )
            )
            state


-- | 取引先を使う事実。
using :: Word64 -> Day -> CounterpartyId -> BookState -> IO StoredTx
using seed on = factOn seed on . Just


-- | 取引先を使わない事実。
unusedAt :: Word64 -> Day -> BookState -> IO StoredTx
unusedAt seed on = factOn seed on Nothing


factOn :: Word64 -> Day -> Maybe CounterpartyId -> BookState -> IO StoredTx
factOn seed on counterparty state =
    stored
        <$> fork
            seed
            ( \e s ->
                recordFact e s $
                    RecordFactRequest
                        Nothing
                        purchaseContent {
                            fcDates = (fcDates purchaseContent) {occurredOn = on}
                            , fcCounterparty = displayCounterpartyIn (bookCounterparties s) <$> counterparty
                            }
                        AsConfirmed
                        "手入力"
            )
            state


-- | 断られた理由（帳簿の全体は比べない）。
refusal :: Either MergeError Merged -> Maybe MergeError
refusal = either Just (const Nothing)


self :: PeerId
self = dummyPeer


spec :: Spec
spec = do
    describe "MG3 9.15.4 抹消の宣言と、並行した記録" $ do
        it "stops the merge when a parallel record uses the value in a period whose books must be kept" $ do
            (h, tx, counterparty) <- registered
            declared <- redacting 300 tx "counterpartyName" (historyState h)
            used <- using 301 (fromGregorian 2031 5 1) counterparty (historyState h)
            let
                txs = baseTxs h <> [declared, used]
                declaration = txId (fst declared) :| []
            refusal (mergeAt (fst declared) txs) `shouldBe` Just (ErasureRefused declaration)
            refusal (mergeAt (fst used) txs) `shouldBe` Just (ErasureRefused declaration)
            report <- expectRight "the conflict" (conflictReport txs)
            conflictKinds report `shouldBe` [ConflictErasure declaration]
            -- 記録の側を残せば宣言が外れ、宣言の側を残せば宣言だけが残る
            kept <- resolving 310 (fst used) txs
            declaredErasures (txs <> [(mergedTx kept, [])]) `shouldBe` []
            dropped <- resolving 311 (fst declared) txs
            map erasureTx (declaredErasures (txs <> [(mergedTx dropped, [])])) `shouldBe` [txId (fst declared)]
        it "merges when the parallel record leaves the retention passed, or does not use the value" $ do
            (h, tx, counterparty) <- registered
            declared <- redacting 300 tx "counterpartyName" (historyState h)
            used <- using 301 (fromGregorian 2027 5 1) counterparty (historyState h)
            unrelated <- unusedAt 302 (fromGregorian 2031 5 1) (historyState h)
            let
                merges t = refusal (mergeAt (fst declared) (baseTxs h <> [declared, t]))
            merges used `shouldBe` Nothing
            merges unrelated `shouldBe` Nothing
        it
            "does not stop the merge for an original that the declaring branch itself made statutory afterwards"
            $ do
                (h, _, _) <- registered
                received <- fork 290 (\e s -> registerEvidence e s (evidenceRequest 'b')) (historyState h)
                let
                    evidence = freshId 1 (historyEnv 290)
                    classifying seed profile =
                        fork seed \e s ->
                            commitCommands
                                e
                                s
                                (WritePreservation (ClassifyEvidence evidence (Just (profile, reason "区分"))) :| [])
                reference <- classifying 291 NonStatutoryReference (committedState received)
                declared <-
                    fork
                        300
                        ( \e s ->
                            commitCommands
                                e
                                s
                                (Redact (RedactOriginal evidence (reason "本人の求め") (fromGregorian 2060 1 1)) :| [])
                        )
                        (committedState reference)
                let
                    before' = baseTxs h <> [stored received, stored reference, stored declared]
                -- 宣言した系列で後から区分を変えたのは、統合が起こしたことではない
                changed <- classifying 301 ElectronicTransactionPreservation (committedState declared)
                unrelated <- unusedAt 302 (fromGregorian 2027 5 1) (committedState reference)
                refusal (mergeAt (fst unrelated) (before' <> [stored changed, unrelated])) `shouldBe` Nothing
    describe "FR-RET-004 9.15.4 実体を消せない理由" $ do
        it "names what is missing: a device, a merge, or the end of the retention" $ do
            (h, tx, counterparty) <- registered
            declared <- redacting 300 tx "counterpartyName" (historyState h)
            used <- using 301 (fromGregorian 2031 5 1) counterparty (historyState h)
            let
                history = baseTxs h <> [declared]
                holds branched txs state = map (erasureHolds self Map.empty txs branched state) (declaredErasures txs)
            map (erasureHolds (mkId 1) Map.empty history False (historyState h)) (declaredErasures history)
                `shouldBe` [[AwaitsDevices (self :| [])]]
            -- 一台だけの帳簿では、待つ相手がいない
            holds False history (historyState h) `shouldBe` [[]]
            holds True history (historyState h) `shouldBe` [[BranchesRemain]]
            -- 並行した記録の日が、保存期間を計算できない年にある
            holds False (history <> [used]) (historyState h)
                `shouldBe` [[MustBeKept (BooksStillRetained 0 (fromGregorian 2031 5 1) BooksRetentionUnknown :| [])]]
        it "never waits for a side note, which has no retention to protect" $ do
            (h, tx, _) <- registered
            note <- redacting 300 tx "storedNote" (historyState h)
            declaredErasures (baseTxs h <> [note]) `shouldBe` []
        it
            "does not count what the device recorded after the declaration, when the value was already unusable"
            $ do
                (h, tx, counterparty) <- registered
                declared <- redacting 300 tx "counterpartyName" (historyState h)
                hidden <- readAgain (baseTxs h <> [declared])
                later <- using 301 (fromGregorian 2031 5 1) counterparty hidden
                let
                    history = baseTxs h <> [declared, later]
                map (erasureHolds self Map.empty history False hidden) (declaredErasures history) `shouldBe` [[]]
        it
            "takes a device as informed only when everything it refers to has arrived, and follows the declaration"
            $ do
                (h, tx, _) <- registered
                declared <- redacting 300 tx "counterpartyName" (historyState h)
                let
                    history = baseTxs h <> [declared]
                    declaration = txId (fst declared)
                    -- この端末から見て、もう一方の端末が持つ目録
                    holdsWith tips =
                        map
                            (erasureHolds (mkId 1) (Map.singleton self (Set.fromList tips)) history False (historyState h))
                            (declaredErasures history)
                    waiting = [[AwaitsDevices (self :| [])]]
                holdsWith [declaration] `shouldBe` [[]]
                -- 宣言の子孫を持っていても、届いていない別の系列があれば、そこに宣言を知らない記録がありうる
                holdsWith [declaration, mkId 77] `shouldBe` waiting
                holdsWith [tx] `shouldBe` waiting
                holdsWith [] `shouldBe` waiting
