-- | 並行する構成員の変更を受け取ったときの判断（設計書 6.22.2）。
module Domain.Book.Admission.MembershipSpec (spec) where

import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book hiding (createBook)
import Domain.Book.Admission
import Domain.Book.AuthoredTx (AuthorRefusal (..), AuthoredTx (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MemberRole (..)
    , MembershipEvent (..)
    , PeerId
    , mkMemberExchangeKey
    , mkMemberSigningKey
    )
import Domain.Shared.Epoch (Epoch (..))
import Support.Admission
import Support.AppFixtures (dummyPeer)
import Support.Fixtures (assured, mkId, why)


spec :: Spec
spec = describe "FR-MEM-003 並行する構成員の変更" $ do
    let
        second' = mkId 71 :: PeerId
        third' = mkId 72 :: PeerId
        joining = mkId 73 :: PeerId
        key make n = assured (make (BS.replicate 32 n))
        adding n peer =
            MembershipEvent
                ( PeerAdded
                    (mkId (9000 + fromIntegral n))
                    peer
                    (key mkMemberSigningKey n)
                    (key mkMemberExchangeKey n)
                    Owner
                )
        entry b n parent events = ((fst (second b)) {txId = mkId n, txLink = Follows parent}, events)
        by author epoch e =
            (received e) {
                receivedAuthored =
                    (receivedAuthored (received e)) {authoredBy = author, authoredEpoch = Epoch epoch}
                }
        revoking peer = [MembershipEvent (PeerRevoked peer why Nothing), MembershipEvent (DataKeyRotated 2)]
        -- 帳簿の作成の後に、Owner の端末を二台足す（Epoch 3）
        joined b = (entry b 501 (idOf (created b)) [adding 21 second'], entry b 502 (mkId 501) [adding 22 third'])
        -- 一件ずつ、届いた順に受け入れる
        arriving base = foldl' step base
        step held tx =
            case [t | (_, t, Right Admitted) <- admitReceived (\_ _ -> Right ()) held [((), tx)]] of
                [t] -> Map.insert (txId (authoredHeader (receivedAuthored t))) t held
                _ -> held
        idOfReceived = txId . authoredHeader . receivedAuthored
        baseOf b =
            Map.fromList
                [ (idOf e, tx)
                | (e, tx) <-
                    [ (created b, received (created b))
                    , (fst (joined b), received (fst (joined b)))
                    , (snd (joined b), by dummyPeer 2 (snd (joined b)))
                    ]
                ]
    it "MB3 takes both of two devices revoking each other at once, whichever arrives first" $ do
        b <- books
        let
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            theirs = by second' 3 (entry b 511 (mkId 502) (revoking dummyPeer))
            held order = Map.keysSet (arriving (baseOf b) order)
        held [mine, theirs] `shouldBe` Map.keysSet (baseOf b) <> Set.fromList [mkId 510, mkId 511]
        held [theirs, mine] `shouldBe` held [mine, theirs]
    it "does not take other records with a revocation that a revoked device wrote" $ do
        b <- books
        let
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            mixed = by second' 3 (entry b 511 (mkId 502) (revoking dummyPeer <> snd (second b)))
            hidden = by second' 3 (entry b 512 (mkId 502) (snd (second b)))
            over = by second' 3 (entry b 513 (mkId 512) (revoking dummyPeer))
            registering = by second' 3 (entry b 514 (mkId 502) [adding 23 joining])
            held = arriving (baseOf b) [mine, mixed, hidden, over, registering]
        Map.keysSet held `shouldBe` Map.keysSet (baseOf b) <> Set.fromList [mkId 510]
    it "CR4 advances the key one version at a time, whoever does it" $ do
        b <- books
        let
            advancing version =
                by dummyPeer 3 (entry b 510 (mkId 502) [MembershipEvent (DataKeyRotated version)])
            verdict version = [v | (_, _, v) <- admitReceived (\_ _ -> Right ()) (baseOf b) [((), advancing version)]]
        map verdict [1, 2, 3, maxBound]
            `shouldBe` [ [Left (AuthorRefused NotPermitted)]
                       , [Right Admitted]
                       , [Left (AuthorRefused NotPermitted)]
                       , [Left (AuthorRefused NotPermitted)]
                       ]
    it "CR4 does not let a revoked device advance the key past what its revocation issued" $ do
        b <- books
        let
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            skipping =
                by
                    second'
                    3
                    ( entry
                        b
                        511
                        (mkId 502)
                        [MembershipEvent (PeerRevoked dummyPeer why Nothing), MembershipEvent (DataKeyRotated 3)]
                    )
            rotating = by second' 3 (entry b 512 (mkId 502) [MembershipEvent (DataKeyRotated 2)])
            theirs = by second' 3 (entry b 513 (mkId 502) (revoking dummyPeer))
            again =
                by
                    second'
                    4
                    ( entry
                        b
                        514
                        (mkId 513)
                        [MembershipEvent (PeerRevoked third' why Nothing), MembershipEvent (DataKeyRotated 3)]
                    )
            held = Map.keysSet . arriving (baseOf b)
            added ids = Map.keysSet (baseOf b) <> Set.fromList (map mkId ids)
            -- 失効した二台が互いを失効させて、版の上限を上げようとする
            both =
                by
                    dummyPeer
                    3
                    (entry b 510 (mkId 502) (MembershipEvent (PeerRevoked third' why Nothing) : revoking second'))
            raising author target n =
                by
                    author
                    3
                    ( entry
                        b
                        n
                        (mkId 502)
                        [MembershipEvent (PeerRevoked target why Nothing), MembershipEvent (DataKeyRotated 9)]
                    )
        held [both, raising second' third' 520, raising third' second' 521] `shouldBe` added [510]
        -- 一度に届いても同じ
        [ idOfReceived tx
          | (_, tx, Right Admitted) <-
                admitReceived
                    (\_ _ -> Right ())
                    (baseOf b)
                    [((), t) | t <- [both, raising second' third' 520, raising third' second' 521]]
          ]
            `shouldBe` [mkId 510]
        held [mine, skipping] `shouldBe` added [510]
        held [mine, rotating] `shouldBe` added [510]
        held [mine, theirs, again] `shouldBe` added [510, 513]
    it "does not let a device vouch for the record that its own permission comes from" $ do
        b <- books
        let
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            fact n parent = entry b n (mkId parent) (snd (second b))
            together txs =
                [ idOfReceived tx
                | (_, tx, Right Admitted) <- admitReceived (\_ _ -> Right ()) (baseOf b) [((), tx) | tx <- mine : txs]
                ]
            -- 失効の前を装って、仲間の端末を登録する・役割を上げる
            registering = by second' 3 (entry b 511 (mkId 502) [adding 23 joining])
            chained = by joining 4 (entry b 512 (mkId 511) [adding 24 (mkId 74)])
            hidden = by second' 4 (fact 520 511)
        together [registering, by joining 4 (fact 513 511)] `shouldBe` [mkId 510]
        together [registering, chained, by (mkId 74) 5 (fact 513 512)] `shouldBe` [mkId 510]
        together [registering, hidden, by joining 4 (fact 513 520)] `shouldBe` [mkId 510]
        -- 装って登録した端末の失効は、ほかの端末の記録に効かない
        together
            [registering, by joining 4 (entry b 513 (mkId 511) (revoking third')), by third' 3 (fact 530 502)]
            `shouldMatchList` [mkId 510, mkId 530]
        -- 失効と無関係の端末が知っていた登録なら、登録した端末の記録とともに受け入れる
        together [registering, by joining 4 (fact 513 511), by third' 4 (fact 514 511)]
            `shouldMatchList` map mkId [510, 511, 513, 514]
    it "doubts a permission again when a device that joins in the same delivery revokes its origin" $ do
        b <- books
        let
            together held txs =
                [ idOfReceived tx
                | (_, tx, Right Admitted) <- admitReceived (\_ _ -> Right ()) held [((), tx) | tx <- txs]
                ]
            joiningThere = by dummyPeer 3 (entry b 510 (mkId 502) [adding 24 (mkId 74)])
            revokedThere = by (mkId 74) 4 (entry b 511 (mkId 510) (revoking second'))
            registering = by second' 3 (entry b 512 (mkId 502) [adding 23 joining])
        together
            (baseOf b)
            [joiningThere, revokedThere, registering, by joining 4 (entry b 513 (mkId 512) (snd (second b)))]
            `shouldMatchList` [mkId 510, mkId 511]
        -- 役割を下げられていた端末が、失効した端末の並行する記録で戻した権限も同じ
        let
            lowered = by dummyPeer 3 (entry b 503 (mkId 502) [MembershipEvent (PeerRoleChanged third' Viewer)])
            raising = by second' 4 (entry b 521 (mkId 503) [MembershipEvent (PeerRoleChanged third' Bookkeeper)])
            revoked' = by dummyPeer 4 (entry b 520 (mkId 503) (revoking second'))
        together
            (Map.insert (mkId 503) lowered (baseOf b))
            [revoked', raising, by third' 5 (entry b 522 (mkId 521) (snd (second b)))]
            `shouldBe` [mkId 520]
    it "judges the author by the ancestors, not by a branch that the author had not seen" $ do
        b <- books
        let
            -- 並行する系列で構成員が二度変わり、Epoch の番号が先に進んでいる
            elsewhere = by third' 3 (entry b 510 (mkId 502) [adding 23 joining])
            lowered = by second' 3 (entry b 511 (mkId 502) [MembershipEvent (PeerRoleChanged dummyPeer Bookkeeper)])
            revocation = by dummyPeer 4 (entry b 512 (mkId 510) (revoking second'))
            held order = Map.keysSet (arriving (baseOf b) order)
        held [elsewhere, lowered, revocation] `shouldBe` held [lowered, elsewhere, revocation]
    it "refuses an author that the ancestors do not know, or an Epoch they have not reached" $ do
        b <- books
        let
            verdicts tx = [v | (_, _, v) <- admitReceived (\_ _ -> Right ()) (baseOf b) [((), tx)]]
            fact = entry b 510 (mkId 502) (snd (second b))
        verdicts (by joining 3 fact) `shouldBe` [Left (AuthorRefused NotAMember)]
        verdicts (by second' 9 fact) `shouldBe` [Left (AuthorRefused EpochNotReached)]
        verdicts (by second' 3 fact) `shouldBe` [Right Admitted]
    it "MB7 bounds a device by a revocation taken in the same delivery, whatever the order" $ do
        b <- books
        let
            fact n parent = entry b n (mkId parent) (snd (second b))
            -- 二台が並行して互いを失効させる。second' の失効は、dummyPeer が裏書きした系列の上にある
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            beside = by dummyPeer 4 (fact 511 510)
            hidden = by second' 3 (fact 520 502)
            witness = by dummyPeer 3 (fact 521 520)
            theirs = by second' 3 (entry b 522 (mkId 521) (revoking dummyPeer))
            expected = Map.keysSet (baseOf b) <> Set.fromList (map mkId [510, 520, 521, 522])
            together held txs =
                Map.keysSet held
                    <> Set.fromList
                        [ idOfReceived tx
                        | (_, tx, Right Admitted) <- admitReceived (\_ _ -> Right ()) held [((), tx) | tx <- txs]
                        ]
        together (baseOf b) [mine, beside, hidden, witness, theirs] `shouldBe` expected
        -- 失効だけを先に受け取っていても同じ
        together (arriving (baseOf b) [mine]) [beside, hidden, witness, theirs] `shouldBe` expected
    it "DEC-043 judges a permission by the ancestors, not by a grant on another branch" $ do
        b <- books
        let
            fact n parent = entry b n (mkId parent) (snd (second b))
            revocation = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            hidden = by second' 3 (fact 511 502)
            -- 失効した second' が、並行する系列で、失効させた端末の役割を下げてから戻す
            lowering = by second' 3 (entry b 512 (mkId 502) [MembershipEvent (PeerRoleChanged dummyPeer Viewer)])
            raising = by second' 4 (entry b 513 (mkId 512) [MembershipEvent (PeerRoleChanged dummyPeer Owner)])
            taken held txs =
                [ idOfReceived tx
                | (_, tx, Right Admitted) <- admitReceived (\_ _ -> Right ()) held [((), tx) | tx <- txs]
                ]
        taken (baseOf b) [revocation, hidden, lowering, raising] `shouldMatchList` [mkId 510, mkId 512]
        taken (arriving (baseOf b) [lowering]) [revocation, hidden, raising] `shouldBe` [mkId 510]
    it
        "DEC-043 keeps the word of a device for a permission it already had, even over a grant by a revoked one"
        $ do
            b <- books
            let
                revocation = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
                -- 失効した second' が third' の役割を上げ、third' は、前から持つ記帳の権限で、その上に記録する
                raising = by second' 3 (entry b 511 (mkId 502) [MembershipEvent (PeerRoleChanged third' Owner)])
                witness = by third' 4 (entry b 512 (mkId 511) (snd (second b)))
            [ idOfReceived tx
              | (_, tx, Right Admitted) <-
                    admitReceived (\_ _ -> Right ()) (baseOf b) [((), t) | t <- [revocation, raising, witness]]
              ]
                `shouldMatchList` map mkId [510, 511, 512]
    it "DEC-043 does not hold back a device for a revocation that is itself refused" $ do
        b <- books
        let
            fact n parent = entry b n (mkId parent) (snd (second b))
            together txs =
                [ idOfReceived tx
                | (_, tx, Right Admitted) <-
                    admitReceived (\_ _ -> Right ()) (arriving (baseOf b) [mine]) [((), tx) | tx <- txs]
                ]
            -- 失効した second' が、失効を知らないふりをして書く
            mine = by dummyPeer 3 (entry b 510 (mkId 502) (revoking second'))
            mixed = by second' 3 (entry b 511 (mkId 502) (revoking third' <> snd (second b)))
            refused = by second' 3 (fact 512 502)
            over = by second' 3 (entry b 513 (mkId 512) (revoking third'))
            honest = by third' 3 (fact 530 502)
        together [mixed, honest] `shouldBe` [mkId 530]
        together [refused, over, honest] `shouldBe` [mkId 530]
    it
        "DEC-043 refuses an Epoch from before what the ancestors know, so that a stopped device cannot judge others"
        $ do
            b <- books
            let
                verdicts txs =
                    [ (idOfReceived tx, v)
                    | (_, tx, v) <- admitReceived (\_ _ -> Right ()) (baseOf b) [((), tx) | tx <- txs]
                    ]
                lowering = by second' 3 (entry b 510 (mkId 502) [MembershipEvent (PeerRoleChanged third' Bookkeeper)])
                -- 引き下げを知った後に、Owner だったころの Epoch を名乗って、ほかの端末を失効させる
                pretending = by third' 3 (entry b 511 (mkId 510) (revoking second'))
                fact = by second' 3 (entry b 512 (mkId 502) (snd (second b)))
            -- 断った失効は、ほかの端末の記録を止める理由にもならない
            verdicts [lowering, pretending, fact]
                `shouldMatchList` [ (mkId 510, Right Admitted)
                                  , (mkId 511, Left (AuthorRefused EpochOutdated))
                                  , (mkId 512, Right Admitted)
                                  ]
            -- 有効な端末の、害のない記録でも同じ
            verdicts [by second' 2 (entry b 513 (mkId 502) (snd (second b)))]
                `shouldBe` [(mkId 513, Left (AuthorRefused EpochOutdated))]
