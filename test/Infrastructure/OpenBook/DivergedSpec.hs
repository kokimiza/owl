-- | 競合する分岐が残っている間の記録（設計書 9.5.2、FR-DST-009）。
module Infrastructure.OpenBook.DivergedSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env
    ( CommandEnv
    , Committed (..)
    , envIds
    , mkIdSupply
    )
import Application.Command.Error (AppError (..))
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.InvitePeer (InvitePeerRequest (..), InvitePeerResponse (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Account (Side (..))
import Domain.Book.TxHistory (ancestorsOf)
import Domain.Membership
    ( MemberRole (..)
    , hashInvitationSecret
    , membershipEpoch
    , mkInvitationSecret
    , mkMemberExchangeKey
    , mkMemberSigningKey
    )
import Domain.Policy.Rule (Treatment (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id
    ( Id (..)
    , Kind (KTx)
    )
import Infrastructure.Codec (TxBody (..))
import Infrastructure.OpenBook
import Infrastructure.Store.Tx
    ( StoredBook (..)
    , StoredTx (..)
    , loadBook
    , storedHistory
    , storedTips
    )
import Infrastructure.Sync.Store.Fixture
import Support.AppFixtures (purchase, simpleLine)
import Support.Fixtures
    ( expectJust
    , lastOf
    , mkId
    )
import Support.History
    ( History (..)
    , historyEnv
    )
import Support.Store
    ( otherPeer
    , storedTxCount
    , testKeys
    , testPeer
    )
import Support.TempDir (withTempDir)

import Domain.Ledger.Journal qualified as Journal


-- | 二つの端末がそれぞれ科目を足し、自動では統合できない帳簿。自端末の系列の末端と、相手の系列の末端。
withConflict :: (FilePath -> OpenBook -> Id 'KTx -> Id 'KTx -> IO ()) -> IO ()
withConflict = withConflictFrom (historyEnv 411)


-- | 相手の端末の実行文脈（識別子の供給）を決めて作る（照会のときの系列の並びは、末端の識別子の順になる）。
withConflictFrom :: CommandEnv -> (FilePath -> OpenBook -> Id 'KTx -> Id 'KTx -> IO ()) -> IO ()
withConflictFrom otherEnv run = withTempDir \root -> do
    h <- smallHistory
    let
        txs = recordedTxs h
    saveAll root txs
    tip <- lastOf "the saved Txs" txs
    own <- forkAccount 410 "5196" (historyState h)
    append root [txId (fst tip)] (recorded own)
    other <-
        either (fail . show) pure $
            addAccount otherEnv (historyState h) (AddAccountRequest "5195" "相手の科目" "51" True False False False)
    placeBranch root (recorded other)
    book <- reopened root
    openedDiverged book `shouldBe` True
    run root book (txId (committedTx own)) (txId (committedTx other))


-- | 時計の進んだ端末：識別子が、これから記録する Tx のものより大きい。
fastClock :: CommandEnv
fastClock =
    (historyEnv 411) {
        envIds = mkIdSupply \n -> UUID.fromWords64 0x0fff000000007000 (0x8000000000000000 + fromIntegral n)
        }


reopened :: FilePath -> IO OpenBook
reopened root = openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure


recording :: RecordTransactionRequest -> OpenBook -> IO (Either Failure OpenBook)
recording request book = fmap fst <$> runUseCase book (\env st -> recordTransaction env st request)


accepted :: Either Failure a -> IO a
accepted = either (fail . ("expected a saved record, got " <>) . show) pure


entriesIn :: OpenBook -> Int
entriesIn = length . Journal.findPostedEntries . bookLedger . openedState


spec :: Spec
spec = parallel $ describe "FR-DST-009 9.5.2 分岐中の記録" do
    it "keeps recording on this terminal's own branch, leaving the other branch as it is" $
        for_ [historyEnv 411, fastClock] \env -> withConflictFrom env \root book own other -> do
            once <- recording purchase book >>= accepted
            twice <- recording purchase once >>= accepted
            entriesIn twice `shouldBe` 2
            openedDiverged twice `shouldBe` True
            stored <- loaded root
            openedTips twice `shouldBe` storedTips stored
            openedState twice `shouldBe` storedState stored
            storedTips stored `shouldSatisfy` ((== 2) . length)
            storedTips stored `shouldSatisfy` elem other
            case filter (/= other) (storedTips stored) of
                [mine] -> do
                    let
                        line = ancestorsOf (storedHistory stored) mine
                    own `Set.member` line `shouldBe` True
                    other `Set.member` line `shouldBe` False
                tips -> expectationFailure ("expected one own tip, got " <> show tips)
            -- 競合はそのまま残る（記録が競合を解いたことにしない）
            syncConflicts testKeys root testPeer
                >>= (`shouldSatisfy` either (const False) (maybe False (const True)))
    it "FR-DST-011 keeps what was recorded meanwhile when this branch is the one kept" $
        withConflict \root book _ other -> do
            saved <- recording purchase book >>= accepted
            case filter (/= other) (openedTips saved) of
                [mine] ->
                    resolveConflict testKeys root testPeer (declaredUser "owner") Nothing mine "自端末の系列を残す"
                        `shouldReturn` Right ()
                tips -> expectationFailure ("expected one own tip, got " <> show tips)
            resolved <- reopened root
            openedDiverged resolved `shouldBe` False
            entriesIn resolved `shouldBe` 1
            Map.size (openedHistory resolved) `shouldBe` Map.size (openedHistory saved) + 1
    it "judges a record by this branch only, not by what only the other branch has" $
        withConflict \root book _ _ -> do
            count <- storedTxCount root
            let
                using code =
                    purchase {
                        rtLines = simpleLine Debit code 100000 NE.:| [simpleLine Credit "2012" 100000]
                        , rtTreatment = Expense
                        }
            refused <- recording (using "5195") book
            case refused of
                Left (Refused (InvalidRequest _)) -> pure ()
                other -> expectationFailure ("expected a refusal, got " <> show (() <$ other))
            storedTxCount root `shouldReturn` count
            saved <- recording (using "5196") book >>= accepted
            entriesIn saved `shouldBe` 1
    it "E-STO-004 refuses what changes the whole book until one branch is left, writing nothing" $
        withConflict \root book _ _ -> do
            count <- storedTxCount root
            let
                addYear env st = addFiscalYear env st (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31))
            planned <- planUseCase book addYear
            (() <$ planned) `shouldBe` Left Diverged
            result <- runUseCase book addYear
            (() <$ result) `shouldBe` Left Diverged
            storedTxCount root `shouldReturn` count
    it
        "9.5.2 writes the epoch of this branch, not the one the other branch reached by adding a terminal"
        $ withTempDir \root -> do
            h <- smallHistory
            let
                txs = recordedTxs h
                run = either (fail . show) pure
                seedBytes n = BS.replicate 32 n
                exchangePublic = case X25519.secretKey (seedBytes 5) of
                    CryptoPassed secret -> BA.convert (X25519.toPublic secret)
                    CryptoFailed _ -> BS.empty
                signingPublic = case Ed.secretKey (seedBytes 4) of
                    CryptoPassed secret -> BA.convert (Ed.toPublic secret)
                    CryptoFailed _ -> BS.empty
            saveAll root txs
            tip <- lastOf "the saved Txs" txs
            own <- forkAccount 410 "5196" (historyState h)
            secret <- expectJust "an invitation secret" (mkInvitationSecret (seedBytes 9))
            signing <- expectJust "a signing key" (mkMemberSigningKey signingPublic)
            exchange <- expectJust "an exchange key" (mkMemberExchangeKey exchangePublic)
            invited <-
                run . invitePeer (historyEnv 501) (historyState h) $
                    InvitePeerRequest (UTCTime (fromGregorian 2027 3 2) 0) (hashInvitationSecret secret)
            added <-
                run . addPeer (historyEnv 502) (committedState invited) $
                    AddPeerRequest
                        (responseInvite (committedResponse invited))
                        secret
                        (mkId 77)
                        signing
                        exchange
                        Bookkeeper
            -- 構成員を変えたのは組織を作った端末。こちらは、同じ祖先から科目を足したもう一台
            append root [txId (fst tip)] (recorded invited)
            append root [txId (committedTx invited)] (recorded added)
            placeBranch root (recorded own)
            book <- openBook testKeys otherPeer (declaredUser "owner") root >>= either (fail . show) pure
            openedDiverged book `shouldBe` True
            membershipEpoch (bookMembership (openedState book)) `shouldBe` Epoch 2
            saved <- recording purchase book >>= accepted
            stored <- loadBook testKeys root otherPeer >>= either (fail . show) pure
            [ bodyEpoch (stxBody tx)
              | (i, tx) <- Map.toList (storedTxs stored)
              , i `notElem` Map.keys (openedHistory book)
              ]
                `shouldBe` [Epoch 1]
            openedState saved `shouldBe` storedState stored
