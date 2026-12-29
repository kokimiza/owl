-- | 失効・停止の境界（設計書 6.22.2・6.25.6、DEC-043）。
module Domain.Book.RevocationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import Numeric.Natural (Natural)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry hiding (Actor, PeerId)
import Domain.Book.AuthoredTx
import Domain.Book.Merge.Identity (mergePeer)
import Domain.Book.Revocation
import Domain.Book.Transaction
import Domain.Event (DomainEvent (..))
import Domain.Membership
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Reason (mkReason)
import Support.Fixtures (assured, mkId)

import Domain.Membership qualified as Membership


spec :: Spec
spec = do
    describe "FR-MEM-003 DEC-043 失効の境界（6.22.2）" $ do
        let
            revoked = peerOf 0x0196000000007000 0x8000000000000a01
            owner = peerOf 0x0196000000007000 0x8000000000000a02
            other = peerOf 0x0196000000007000 0x8000000000000a03
            reason = assured (either (const Nothing) Just (mkReason "端末の紛失"))
            revoke = MembershipEvent (PeerRevoked revoked reason Nothing)
            -- 共通の祖先（帳簿の作成）
            genesis = revocationTx 1 owner 1 [] []
            -- 失効させた端末が知っていた、失効した端末の Tx
            known = revocationTx 2 revoked 1 [1] []
            revocation = revocationTx 4 owner 1 [2] [revoke]
            -- 失効を知らずに（あるいは知っていて）古い Epoch で書いた Tx
            afterwards = revocationTx 5 revoked 1 [2] []
            ids = Set.fromList . map (mkId @'KTx)
        it
            "refuses a revoked device's Tx that neither the revocation nor a valid device has seen, even if relayed"
            $ beyond [genesis, known, revocation] [afterwards] `shouldBe` ids [5]
        it "accepts a revoked device's Tx that the revocation has as an ancestor" $
            beyond [genesis] [known, revocation] `shouldBe` Set.empty
        it
            "accepts a revoked device's Tx that the revocation has as an ancestor, even after the revoking device is revoked itself"
            $ do
                let
                    -- 失効させた端末が Epoch 2 で失効を記録し、後に Epoch 1 の別の端末に失効させられた
                    laterRevocation = revocationTx 4 owner 2 [2] [revoke]
                    demotion = revocationTx 7 other 1 [1] [MembershipEvent (PeerRevoked owner reason Nothing)]
                -- 失効させた端末自身の Tx は、その端末の失効と並行し、誰も基にしていない
                beyond [genesis, demotion] [known, laterRevocation] `shouldBe` ids [4]
                beyond [genesis, demotion] [known, laterRevocation, revocationTx 8 other 2 [4] []]
                    `shouldBe` Set.empty
        it "accepts a revoked device's Tx that another valid device has built on" $
            beyond [genesis, known, revocation] [afterwards, revocationTx 6 other 1 [5] []]
                `shouldBe` Set.empty
        it "does not count a Tx by the revoked device itself as building on it" $
            beyond [genesis, known, revocation] [afterwards, revocationTx 6 revoked 1 [5] []]
                `shouldBe` ids [5, 6]
        it "does not count a merge as building on it: the revoked device can make one of its own Tx" $ do
            let
                -- 統合 Tx は誰が作っても同じ内容で、作った端末を示さない
                alongside = revocationTx 6 revoked 1 [2] []
                merge = revocationTx 7 mergePeer 1 [5, 6] []
            beyond [genesis, known, revocation] [afterwards, alongside, merge] `shouldBe` ids [5, 6]
        it "accepts what a merge brought in once another valid device has built on the merge" $ do
            let
                alongside = revocationTx 6 other 1 [2] []
                merge = revocationTx 7 mergePeer 1 [5, 6] []
            beyond
                [genesis, known, revocation]
                [afterwards, alongside, merge, revocationTx 8 other 1 [7] []]
                `shouldBe` Set.empty
        it "applies when the revocation arrives in the same batch" $
            beyond [genesis, known] [revocation, afterwards] `shouldBe` ids [5]
        it "leaves Tx of devices that were not revoked alone" $
            beyond [genesis, known, revocation] [revocationTx 6 other 1 [1] []] `shouldBe` Set.empty
        it "is not passed by naming the higher Epoch of a branch that has not seen the revocation" $ do
            let
                -- 失効と並行して、別の系列でも構成員が変わり、Epoch が一つ進んでいる
                elsewhere = revocationTx 5 other 1 [2] [MembershipEvent (PeerRoleChanged other Bookkeeper)]
                evading = revocationTx 6 revoked 2 [5] []
            beyond [genesis, known, revocation, elsewhere] [evading] `shouldBe` ids [6]
            beyond [genesis, known, revocation, elsewhere] [evading, revocationTx 7 other 2 [6] []]
                `shouldBe` Set.empty
        it "leaves Tx from after a re-registration (a later Epoch) to the Epoch check" $
            beyond [genesis, known, revocation] [revocationTx 6 revoked 3 [4] []] `shouldBe` Set.empty
        it
            "MB6 holds a device whose role was lowered to the same boundary, for what the lower role may not do"
            $ do
                let
                    lowering = revocationTx 4 owner 1 [2] [MembershipEvent (PeerRoleChanged revoked Viewer)]
                    kept = revocationTx 4 owner 1 [2] [MembershipEvent (PeerRoleChanged revoked Bookkeeper)]
                    inviting = revocationTx 5 revoked 1 [2] [MembershipEvent (PeerRoleChanged other Membership.Owner)]
                    booked = revocationTx 5 revoked 1 [2] [retiredSomeone]
                    retiredSomeone = ActorEvent (ActorSignedOut (mkId 950))
                beyond [genesis, known, lowering] [booked] `shouldBe` ids [5]
                beyond [genesis, known, lowering] [inviting] `shouldBe` ids [5]
                -- 記帳の権限が残る役割なら、記帳は受け入れ、構成員の変更だけを断る
                beyond [genesis, known, kept] [booked] `shouldBe` Set.empty
                beyond [genesis, known, kept] [inviting] `shouldBe` ids [5]
                -- 引き下げを記録した端末と、ほかの端末が知っていたものは受け入れる
                beyond [genesis] [known, lowering] `shouldBe` Set.empty
                beyond [genesis, known, lowering] [booked, revocationTx 6 other 1 [5] []]
                    `shouldBe` Set.empty
        it
            "judges a recovery as revoking every device but the new owner, the device that wrote it included"
            $ do
                let
                    recoveredBy author =
                        revocationTx
                            4
                            author
                            1
                            [2]
                            [ MembershipEvent
                                ( OwnerRecovered
                                    owner
                                    (assured (mkMemberSigningKey (BS.replicate 32 1)))
                                    (assured (mkMemberExchangeKey (BS.replicate 32 2)))
                                    (assured (mkOrganizationRootKey (BS.replicate 32 9)))
                                    BS.empty
                                )
                            ]
                -- 新しい Owner 自身が書いた復旧：Owner の続きの Tx は失効の対象外
                beyond [genesis, known, recoveredBy owner] [afterwards, revocationTx 6 owner 1 [1] []]
                    `shouldBe` ids [5]
                -- 復旧と一緒に届いた Tx にも効く（復旧の権限は Organization Root 鍵による）
                beyond [genesis, known] [recoveredBy owner, afterwards] `shouldBe` ids [5]
                -- 既存の端末が書いた復旧：その端末も失効する（6.22.2 の復旧）
                beyond [genesis, known, recoveredBy other] [afterwards, revocationTx 6 other 1 [1] []]
                    `shouldBe` ids [5, 6]
        it "refuses what a revoked device wrote unseen, even when two admissions cast doubt on each other" $ do
            let
                signing n = assured (mkMemberSigningKey (BS.replicate 32 n))
                exchange n = assured (mkMemberExchangeKey (BS.replicate 32 n))
                admitting n peer =
                    revocationTx
                        n
                        revoked
                        1
                        [1]
                        [MembershipEvent (PeerAdded (mkId 907) peer (signing 3) (exchange 4) Membership.Owner)]
                -- 失効した端末が登録した二つの端末。一方はその端末を失効させ、もう一方は並行して、その端末の役割を下げる
                leaving = revocationTx 4 owner 1 [2] [revoke]
                lowering = revocationTx 6 other 1 [3] [MembershipEvent (PeerRoleChanged revoked Bookkeeper)]
                unseen = revocationTx 7 revoked 1 [1] []
                bystander role =
                    revocationTx
                        8
                        owner
                        1
                        [4]
                        [ MembershipEvent
                            (PeerAdded (mkId 908) (peerOf 0x0196000000007000 0x8000000000000a06) (signing 5) (exchange 6) role)
                        ]
                received role = [admitting 2 owner, admitting 3 other, leaving, lowering, unseen, bystander role]
                -- 前の一つが登録した端末が、次の一つを登録していく列。疑いが晴れるまでの段の数を変える
                chainOf depth = zipWith3 following [9 ..] (peerAt 0 : map peerAt [1 ..]) [1 .. depth]
                peerAt n = peerOf 0x0196000000007000 (0x8000000000000a06 + n)
                following n writer step =
                    revocationTx
                        n
                        writer
                        1
                        [n - 1]
                        [ MembershipEvent
                            ( PeerAdded
                                (mkId (908 + n))
                                (peerAt step)
                                (signing (fromIntegral n))
                                (exchange (fromIntegral n))
                                Membership.Owner
                            )
                        ]
            -- どちらの登録も、もう一方を認めると境界の外になる。どちらとも決められないので、両方を断る。
            -- ほかに登録された端末の権限の数によって、答えが変わらない
            [(role, beyond [genesis] (received role)) | role <- [minBound ..]]
                `shouldBe` [(role, ids [2, 3, 7]) | role <- [minBound ..]]
            [(depth, beyond [genesis] (received Membership.Owner <> chainOf depth)) | depth <- [0 .. 5]]
                `shouldBe` [(depth, ids [2, 3, 7]) | depth <- [0 .. 5]]
        describe "9.8.5 復旧の後の記録" $ do
            let
                newcomer = peerOf 0x0196000000007000 0x8000000000000a04
                signing n = assured (mkMemberSigningKey (BS.replicate 32 n))
                exchange n = assured (mkMemberExchangeKey (BS.replicate 32 n))
                recovery =
                    revocationTx
                        4
                        owner
                        1
                        [2]
                        [ MembershipEvent
                            ( OwnerRecovered
                                owner
                                (signing 1)
                                (exchange 2)
                                (assured (mkOrganizationRootKey (BS.replicate 32 9)))
                                BS.empty
                            )
                        ]
                admitting peer =
                    revocationTx
                        6
                        owner
                        2
                        [4]
                        [MembershipEvent (PeerAdded (mkId 906) peer (signing 3) (exchange 4) Bookkeeper)]
            it "takes in a merge made after the recovery" $ do
                let
                    merge = revocationTx 8 mergePeer 1 [6, 7] []
                beyond
                    [genesis, known, recovery]
                    [revocationTx 6 owner 2 [4] [], revocationTx 7 owner 2 [4] [], merge]
                    `shouldBe` Set.empty
            it "counts what a device admitted after the recovery has built on" $ do
                let
                    book = [genesis, known, recovery, admitting newcomer]
                    leaving = revocationTx 9 owner 2 [6] [MembershipEvent (PeerRevoked other reason Nothing)]
                    unseen = revocationTx 10 other 2 [6] []
                beyond (leaving : book) [unseen] `shouldBe` ids [10]
                beyond (leaving : book) [unseen, revocationTx 11 newcomer 2 [10] []] `shouldBe` Set.empty
            it "still refuses a device from before the recovery that knows of it and names an older Epoch" $ do
                let
                    -- 復旧までに何も書いていない端末が、復旧を知った後に、古い Epoch を名乗って書いた
                    evading = revocationTx 7 other 1 [4] []
                beyond [genesis, known, recovery] [evading] `shouldBe` ids [7]
                -- 登録し直されていても、それを知らずに書いたものは同じ
                beyond [genesis, known, recovery, admitting other] [evading] `shouldBe` ids [7]
                -- その端末の裏書きも数えない
                beyond
                    [genesis, known, recovery]
                    [afterwards, revocationTx 8 mergePeer 1 [4, 5] [], revocationTx 7 other 1 [8] []]
                    `shouldBe` ids [5, 7]
            it "still refuses two devices from before the recovery that admit and vouch for each other" $ do
                let
                    third = peerOf 0x0196000000007000 0x8000000000000a05
                    colluding = (admitting third) {authoredBy = other, authoredEpoch = Epoch 1}
                beyond [genesis, known, recovery] [colluding, revocationTx 7 third 1 [6] []]
                    `shouldBe` ids [6, 7]
            it "counts a device that recovered the book once more, and those it admits" $ do
                let
                    again =
                        revocationTx
                            6
                            other
                            2
                            [4]
                            [ MembershipEvent
                                ( OwnerRecovered
                                    other
                                    (signing 5)
                                    (exchange 6)
                                    (assured (mkOrganizationRootKey (BS.replicate 32 9)))
                                    BS.empty
                                )
                            ]
                    joined = (admitting newcomer) {authoredBy = other}
                    book =
                        [genesis, known, recovery, again]
                            <> [ (revocationTx 7 other 3 [6] (authoredEvents joined))
                               , revocationTx 9 other 3 [7] [MembershipEvent (PeerRevoked owner reason Nothing)]
                               ]
                    unseen = revocationTx 10 owner 2 [4] []
                beyond book [unseen] `shouldBe` ids [10]
                beyond
                    book
                    [unseen, revocationTx 12 mergePeer 1 [7, 10] [], revocationTx 11 newcomer 3 [12] []]
                    `shouldBe` Set.empty
            it "still refuses what a device admitted again had written beside the recovery" $
                beyond
                    [genesis, known, recovery, admitting revoked]
                    [afterwards, revocationTx 12 mergePeer 1 [6, 5] [], revocationTx 11 revoked 2 [12] []]
                    `shouldBe` ids [5]
    describe "AU4 FR-ACT-002 FR-ACT-004 DEC-043 利用者・パスキーの停止の境界（6.25.6）" $ do
        let
            device = peerOf 0x0196000000007000 0x8000000000000b01
            owner = peerOf 0x0196000000007000 0x8000000000000b02
            witness = peerOf 0x0196000000007000 0x8000000000000b03
            retired = mkId 700
            colleague = mkId 701
            stolen = assured (mkCredentialId "stolen-passkey")
            kept = assured (mkCredentialId "kept-passkey")
            reason = assured (either (const Nothing) Just (mkReason "退職"))
            evidence credential = PasskeyEvidence credential "" "" ""
            as claim tx = tx {authoredHeader = (authoredHeader tx) {txActor = User claim}}
            genesis = revocationTx 1 owner 1 [] []
            -- 停止を記録した端末が受け取っていた、停止された利用者の Tx
            known = as (Registered retired) (revocationTx 2 device 1 [1] [])
            retirement = revocationTx 4 owner 1 [2] [ActorEvent (ActorRetired retired reason)]
            -- 有効な端末が、停止を知りながら古い Epoch で書いた Tx
            backdated claim = as claim (revocationTx 5 device 1 [2] [])
            ids = Set.fromList . map (mkId @'KTx)
        it "refuses a retired actor's Tx at an Epoch before the retirement that no one else has seen" $
            beyond [genesis, known, retirement] [backdated (Registered retired)] `shouldBe` ids [5]
        it "refuses a Tx approved by a retired actor in the same way" $
            beyond [genesis, known, retirement] [backdated (Approved retired (evidence kept))]
                `shouldBe` ids [5]
        it "accepts a retired actor's Tx that the retirement has as an ancestor" $
            beyond [genesis] [known, retirement] `shouldBe` Set.empty
        it "accepts a retired actor's Tx that another valid device has built on" $
            beyond
                [genesis, known, retirement]
                [backdated (Registered retired), revocationTx 6 witness 1 [5] []]
                `shouldBe` Set.empty
        it "does not count a later Tx of the same device as building on it" $
            beyond
                [genesis, known, retirement]
                [backdated (Registered retired), revocationTx 6 device 1 [5] []]
                `shouldBe` ids [5]
        it "accepts the retirement itself even when the retired actor records it" $
            beyond [genesis, known] [as (Registered retired) retirement] `shouldBe` Set.empty
        it "refuses a Tx approved with a revoked passkey while its actor stays active" $ do
            let
                revocation = revocationTx 4 owner 1 [2] [ActorEvent (CredentialRevoked colleague stolen reason)]
            beyond [genesis, known, revocation] [backdated (Approved colleague (evidence stolen))]
                `shouldBe` ids [5]
            beyond [genesis, known, revocation] [backdated (Approved colleague (evidence kept))]
                `shouldBe` Set.empty
        it "refuses a Tx of a session started with a revoked passkey" $ do
            let
                session = mkId 800
                terms =
                    SessionTerms
                        session
                        colleague
                        (mkId 900)
                        device
                        (UTCTime (fromGregorian 2027 1 1) 0)
                        (UTCTime (fromGregorian 2027 1 1) 3600)
                        (Epoch 1)
                signedIn = revocationTx 3 device 1 [2] [ActorEvent (ActorSignedIn (SessionStart terms (evidence stolen)))]
                revocation = revocationTx 4 owner 1 [3] [ActorEvent (CredentialRevoked colleague stolen reason)]
                inSession = as (SignedIn colleague session) (revocationTx 5 device 1 [3] [])
            beyond [genesis, known, signedIn, revocation] [inSession] `shouldBe` ids [5]
        it "treats a reset of the passkeys as revoking each of them" $ do
            let
                reset = revocationTx 4 owner 1 [2] [ActorEvent (ActorCredentialsReset colleague [stolen])]
            beyond [genesis, known, reset] [backdated (Approved colleague (evidence stolen))]
                `shouldBe` ids [5]
        it "leaves names that are only declared, other actors and later Epochs alone" $
            beyond
                [genesis, known, retirement]
                [ backdated (Declared "retired")
                , as (Registered colleague) (revocationTx 6 device 1 [2] [])
                , as (Registered retired) (revocationTx 7 device 2 [4] [])
                ]
                `shouldBe` Set.empty


peerOf :: Word64 -> Word64 -> PeerId
peerOf high low = Id (UUID.fromWords64 high low)


-- | 境界の外でも受け入れる失効の例外（MB7）を当てない判断。
beyond :: [AuthoredTx] -> [AuthoredTx] -> Set (Id 'KTx)
beyond = beyondRevocation Set.empty


-- | 失効の境界の判断に使う Tx（番号・書いた端末・Epoch・親・イベント）。
revocationTx :: Int -> PeerId -> Natural -> [Int] -> [DomainEvent] -> AuthoredTx
revocationTx n author epoch parents events =
    AuthoredTx {
        authoredHeader =
            TxHeader (mkId 900) (mkId n) link (declaredUser "test") (UTCTime (fromGregorian 2027 1 1) 0)
        , authoredParents = Set.fromList (map mkId parents)
        , authoredBy = author
        , authoredEpoch = Epoch epoch
        , authoredEvents = events
        }
    where
        link = case parents of
            [] -> Genesis
            [p] -> Follows (mkId p)
            p : ps -> Merges (mkId p :| map mkId ps) []
