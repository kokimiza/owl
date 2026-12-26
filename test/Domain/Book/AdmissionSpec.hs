-- | 受け取った Tx を正本に受け入れるかの判断（設計書 9.11.6）。
module Domain.Book.AdmissionSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (permutations)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Word (Word64)
import Test.Hspec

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
import Domain.Book.AuthoredTx (AuthoredTx (..))
import Domain.Book.Merge
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership (MembershipEvent (PeerRevoked))
import Domain.Redaction (RedactedValue (..), RedactionBasis (..), RedactionEvent (..))
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id, Kind (KTx))
import Support.AppFixtures (createRequest, dummyPeer, purchaseContent)
import Support.Fixtures (day, mkId, why)
import Support.History


type Entry = (TxHeader, [DomainEvent])


digestOf :: Id 'KTx -> TxDigest
digestOf = sha256Text . T.show


received :: Entry -> ReceivedTx
received (header, events) =
    ReceivedTx {
        receivedAuthored = AuthoredTx header (Set.fromList parents) (mkId 71) (Epoch 1) events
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
            verdict (mkId 71) `shouldBe` [Left MembershipNotPermitted]
            verdict dummyPeer `shouldBe` [Right Admitted]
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
