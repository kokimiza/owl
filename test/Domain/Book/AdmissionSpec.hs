-- | 受け取った Tx を正本に受け入れるかの判断（設計書 9.11.6）。
module Domain.Book.AdmissionSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Foldable (for_)
import Data.List (permutations)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Steady.Ed25519 qualified as Ed

import Domain.Actor.RecordedEvents (ActorRefusal (..))
import Domain.Book hiding (createBook)
import Domain.Book.Admission
import Domain.Book.AuthoredTx (AuthorRefusal (..), AuthoredTx (..))
import Domain.Book.Merge
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    , ownerRecoveryMessage
    )
import Domain.Redaction (RedactedValue (..), RedactionBasis (..), RedactionEvent (..))
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Support.Admission
import Support.AppFixtures (dummyPeer)
import Support.Fixtures (assured, day, expectJust, mkId, why)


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
                        tx = received (header, events <> [MembershipEvent (PeerRevoked (mkId 72) why Nothing)])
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
                rootKey = assured (mkOrganizationRootKey (BA.convert (Ed.toPublic root)))
                signing = assured (mkMemberSigningKey (BS.replicate 32 41))
                exchange = assured (mkMemberExchangeKey (BS.replicate 32 42))
                signature epoch =
                    BA.convert
                        ( Ed.sign
                            root
                            (Ed.toPublic root)
                            (ownerRecoveryMessage organization epoch newcomer signing exchange)
                        )
                recovery = MembershipEvent (OwnerRecovered newcomer signing exchange rootKey (signature (Epoch 1)))
                forged = MembershipEvent (OwnerRecovered newcomer signing exchange rootKey (signature (Epoch 2)))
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
                        ( ValuesRedacted
                            (RedactedValue (idOf (second b)) slot 0 "memo" (day 2027 4 1) NotBookEntry :| [])
                            why
                            (day 2027 4 1)
                        )
                        : events
                    )
        map snd (admitted [created b] [emptied]) `shouldBe` [Left ErasureNotDeclared]
        map snd (admitted [created b] [emptied, declaring 0]) `shouldBe` [Right Admitted, Right Admitted]
        -- 別の値の宣言では足りない。宣言した子も、親を待つ
        admitted [created b] [emptied, declaring 1]
            `shouldMatchList` [(idOf (second b), Left ErasureNotDeclared), (idOf (third b), Left ParentNotAdmitted)]
