-- | 受け取った Tx を正本に受け入れるかの判断（設計書 9.11.6）。
module Domain.Book.AdmissionSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Foldable (for_, toList)
import Data.List (permutations)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Word (Word64)
import Test.Hspec

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Actor.RecordedEvents (ActorRefusal (..))
import Domain.Book hiding (createBook)
import Domain.Book.Admission
import Domain.Book.AuthoredTx (AuthorRefusal (..), AuthoredTx (..))
import Domain.Book.Merge
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership
    ( MemberRole (..)
    , MembershipEvent (..)
    , PeerId
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , ownerRecoveryMessage
    )
import Domain.Redaction (RedactedValue (..), RedactionBasis (..), RedactionEvent (..))
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id, Kind (KTx))
import Support.AppFixtures (createRequest, dummyPeer, purchaseContent)
import Support.Fixtures (assured, day, expectJust, mkId, why)
import Support.History


type Entry = (TxHeader, [DomainEvent])


digestOf :: Id 'KTx -> TxDigest
digestOf = sha256Text . T.show


received :: Entry -> ReceivedTx
received (header, events) =
    ReceivedTx {
        receivedAuthored = AuthoredTx header (Set.fromList parents) dummyPeer (Epoch 1) events
        , receivedDigest = digestOf (txId header)
        , receivedParents = Map.fromList [(p, digestOf p) | p <- parents]
        , receivedErased = Set.empty
        }
    where
        parents = txParents (txLink header)


-- | 本人確認はすべて通るものとして判断する。
admitted :: [Entry] -> [ReceivedTx] -> [(Id 'KTx, Either AdmissionRefusal Admission)]
admitted = admittedBy (\_ _ -> Right ())


admittedBy
    :: (BookState -> Id 'KTx -> Either ActorRefusal ())
    -> [Entry]
    -> [ReceivedTx]
    -> [(Id 'KTx, Either AdmissionRefusal Admission)]
admittedBy checkActor canonical txs =
    [ (i, verdict)
    | (i, _, verdict) <-
        admitReceived
            checkActor
            (Map.fromList [(txId h, received e) | e@(h, _) <- canonical])
            [(txId (authoredHeader (receivedAuthored tx)), tx) | tx <- txs]
    ]


factAfter :: Word64 -> Text -> BookState -> IO (Entry, BookState)
factAfter seed description state =
    either (fail . show) (pure . result) (recordFact (historyEnv seed) state request)
    where
        result c = ((committedTx c, toList (committedEvents c)), committedState c)
        request = RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力"


-- | 帳簿の作成と、その後に続く二つの Tx、作成の直後から分かれた Tx。
data Books = Books {
    created :: Entry
    , second :: Entry
    , third :: Entry
    , branch :: Entry
    }


books :: IO Books
books = do
    h <- recording \r -> () <$ commit r "create book" \e s -> createBook e s createRequest
    entry <- case map (fmap toList) (historyTxs h) of
        [one] -> pure one
        other -> fail ("expected one Tx, got " <> show (length other))
    (a, afterA) <- factAfter 301 "A" (historyState h)
    (b, _) <- factAfter 302 "B" afterA
    (c, _) <- factAfter 303 "C" (historyState h)
    pure (Books entry a b c)


idOf :: Entry -> Id 'KTx
idOf = txId . fst


spec :: Spec
spec = describe "FR-DST-004 9.11.6 受け取った Tx の受け入れ" $ do
    it "admits parents before children, whatever order they arrive in" $ do
        b <- books
        [admitted [] (map received order) | order <- permutations [created b, second b, third b]]
            `shouldBe` replicate 6 [(idOf e, Right Admitted) | e <- [created b, second b, third b]]
    it "keeps a Tx whose parent has not arrived waiting, together with everything after it" $ do
        b <- books
        admitted [created b] [received (third b)] `shouldBe` [(idOf (third b), Left ParentNotAdmitted)]
        map snd (admitted [] [received (second b), received (third b)])
            `shouldBe` [Left ParentNotAdmitted, Left ParentNotAdmitted]
    it "9.3.4 takes the same content once and refuses other content under the same ID" $ do
        b <- books
        let
            forged = (received (second b)) {receivedDigest = sha256Text "別の内容"}
        map snd (admitted [created b, second b] [received (second b)]) `shouldBe` [Right AlreadyHeld]
        map snd (admitted [created b] [received (second b), received (second b)])
            `shouldBe` [Right Admitted, Right AlreadyHeld]
        map snd (admitted [created b, second b] [forged]) `shouldBe` [Left ConflictingContent]
        map snd (admitted [created b] [received (second b), forged])
            `shouldBe` [Right Admitted, Left ConflictingContent]
    it "refuses a Tx that saw other content in its parent" $ do
        b <- books
        let
            misled = (received (second b)) {receivedParents = Map.singleton (idOf (created b)) (sha256Text "別の内容")}
        map snd (admitted [created b] [misled]) `shouldBe` [Left BrokenGraph]
    it "refuses what would leave the book unreadable, on one line and while branches are open" $ do
        b <- books
        let
            (header, events) = third b
            empty' = received (header, [])
            recreated = received (header, snd (created b))
            foreign' = received (header {txBook = mkId 999}, events)
        for_ [[created b, second b], [created b, second b, branch b]] \canonical ->
            map (map snd . admitted canonical . pure) [empty', recreated, foreign', received (third b)]
                `shouldBe` [[Left NotReplayable], [Left NotReplayable], [Left NotReplayable], [Right Admitted]]
    it
        "MB2 refuses a membership change mixed into other records by a device that does not manage membership"
        $ do
            b <- books
            let
                (header, events) = second b
                mixed author =
                    let
                        tx = received (header, events <> [MembershipEvent (PeerRevoked (mkId 72) why)])
                    in
                        tx {receivedAuthored = (receivedAuthored tx) {authoredBy = author}}
                verdict = map snd . admitted [created b] . pure . mixed
            verdict (mkId 71) `shouldBe` [Left (AuthorRefused NotAMember)]
            verdict dummyPeer `shouldBe` [Right Admitted]
    it
        "9.8.5 lets only the recovered device itself write a recovery, and nothing else in the same record"
        $ do
            b <- books
            root <- case Ed.secretKey (BS.replicate 32 3) of
                CryptoPassed secret -> pure secret
                CryptoFailed e -> fail (show e)
            organization <-
                expectJust
                    "the organization"
                    (listToMaybe [org | MembershipEvent (OrganizationCreated org _ _ _ _) <- snd (created b)])
            let
                (header, events) = second b
                newcomer = mkId 71
                signing = assured (mkMemberSigningKey (BS.replicate 32 41))
                exchange = assured (mkMemberExchangeKey (BS.replicate 32 42))
                signature epoch =
                    BA.convert
                        ( Ed.sign
                            root
                            (Ed.toPublic root)
                            (ownerRecoveryMessage organization epoch newcomer signing exchange)
                        )
                recovery = MembershipEvent (OwnerRecovered newcomer signing exchange (signature (Epoch 1)))
                forged = MembershipEvent (OwnerRecovered newcomer signing exchange (signature (Epoch 2)))
                verdict author epoch es =
                    map
                        snd
                        ( admitted
                            [created b]
                            [tx {receivedAuthored = (receivedAuthored tx) {authoredBy = author, authoredEpoch = epoch}}]
                        )
                    where
                        tx = received (header, es)
            verdict newcomer (Epoch 1) [recovery] `shouldBe` [Right Admitted]
            verdict newcomer (Epoch 2) [recovery] `shouldBe` [Left (AuthorRefused EpochNotReached)]
            verdict newcomer (Epoch 1) [forged] `shouldBe` [Left (AuthorRefused NotPermitted)]
            verdict newcomer (Epoch 1) (recovery : events) `shouldBe` [Left (AuthorRefused NotAMember)]
            verdict newcomer (Epoch 1) [recovery, recovery] `shouldBe` [Left (AuthorRefused NotAMember)]
            verdict (mkId 72) (Epoch 1) [recovery] `shouldBe` [Left (AuthorRefused NotAMember)]
    describe "FR-MEM-003 並行する構成員の変更" $ do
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
            revoking peer = [MembershipEvent (PeerRevoked peer why), MembershipEvent (DataKeyRotated 2)]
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
                            [MembershipEvent (PeerRevoked dummyPeer why), MembershipEvent (DataKeyRotated 3)]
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
                            [MembershipEvent (PeerRevoked third' why), MembershipEvent (DataKeyRotated 3)]
                        )
                held = Map.keysSet . arriving (baseOf b)
                added ids = Map.keysSet (baseOf b) <> Set.fromList (map mkId ids)
                -- 失効した二台が互いを失効させて、版の上限を上げようとする
                both =
                    by
                        dummyPeer
                        3
                        (entry b 510 (mkId 502) (MembershipEvent (PeerRevoked third' why) : revoking second'))
                raising author target n =
                    by
                        author
                        3
                        (entry b n (mkId 502) [MembershipEvent (PeerRevoked target why), MembershipEvent (DataKeyRotated 9)])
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
    it "AU5 refuses what the identity check refuses, and does not admit its children" $ do
        b <- books
        let
            refusing _ i = if i == idOf (second b) then Left MissingApproval else Right ()
        map snd (admittedBy refusing [created b] [received (second b), received (third b)])
            `shouldBe` [Left (ActorRefused MissingApproval), Left ParentNotAdmitted]
    it "checks identity against the ancestors only, not against another branch" $ do
        b <- books
        let
            -- 祖先は帳簿の作成だけ。分かれた系列の Tx を含んだ帳簿なら、最後の Tx が違う
            onlyCreation ancestor _
                | bookHead ancestor == Just (idOf (created b)) = Right ()
                | otherwise = Left InvalidSession
        map snd (admittedBy onlyCreation [created b, second b] [received (branch b)])
            `shouldBe` [Right Admitted]
        map snd (admittedBy onlyCreation [created b, second b] [received (third b)])
            `shouldBe` [Left (ActorRefused InvalidSession)]
    it "MG1 9.3.3 admits a merge only if it is exactly what its parents give" $ do
        b <- books
        let
            history = [created b, second b, branch b]
            digests = Map.fromList [(idOf e, digestOf (idOf e)) | e <- third b : history]
        merged <- either (fail . show) pure (mergeBranches (idOf (second b)) digests history)
        let
            written = received (mergedTx merged, [])
            genuine =
                written {
                    receivedAuthored = (receivedAuthored written) {authoredBy = mergePeer, authoredEpoch = mergeEpoch}
                    }
            changing f = genuine {receivedAuthored = f (receivedAuthored genuine)}
            header = mergedTx merged
            verdicts canonical tx = map snd (admitted canonical [tx])
        verdicts history genuine `shouldBe` [Right Admitted]
        -- この端末にだけある、親でない Tx は計算に混ぜない
        verdicts (third b : history) genuine `shouldBe` [Right Admitted]
        verdicts history written `shouldBe` [Left BrokenGraph]
        verdicts history (changing \tx -> tx {authoredEpoch = Epoch 2}) `shouldBe` [Left BrokenGraph]
        verdicts history (changing \tx -> tx {authoredEvents = snd (third b)}) `shouldBe` [Left BrokenGraph]
        verdicts
            history
            (changing \tx -> tx {authoredHeader = header {txActor = txActor (fst (created b))}})
            `shouldBe` [Left BrokenGraph]
    it "9.15.3 admits a Tx with a missing value only together with the declaration that erased it" $ do
        b <- books
        let
            emptied = (received (second b)) {receivedErased = Set.singleton 0}
            (header, events) = third b
            declaring slot =
                received
                    ( header
                    , RedactionEvent
                        (ValuesRedacted (RedactedValue (idOf (second b)) slot "memo" NotBookEntry :| []) why (day 2027 4 1))
                        : events
                    )
        map snd (admitted [created b] [emptied]) `shouldBe` [Left ErasureNotDeclared]
        map snd (admitted [created b] [emptied, declaring 0]) `shouldBe` [Right Admitted, Right Admitted]
        -- 別の値の宣言では足りない。宣言した子も、親を待つ
        admitted [created b] [emptied, declaring 1]
            `shouldMatchList` [(idOf (second b), Left ErasureNotDeclared), (idOf (third b), Left ParentNotAdmitted)]
