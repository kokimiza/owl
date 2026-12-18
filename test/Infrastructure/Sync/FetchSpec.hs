-- | 原本の区切りの組み立てと Quarantine の ID の解決（設計書 9.11.6・9.11.8）。
module Infrastructure.Sync.FetchSpec (spec) where

import Test.Hspec

import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (Quarantined (..))
import Infrastructure.Sync.Fetch
import Interface.Controller.Sync.Service (resolveQuarantineObject)
import Support.Store (otherPeer, testPeer)


spec :: Spec
spec = do
    describe "evidence assembly" $ do
        it "FR-EVD-011 joins chunks in order until the total is reached" $ do
            let
                assembled = do
                    first <- addEvidenceChunk emptyEvidenceAssembly 0 5 "ab"
                    addEvidenceChunk first 2 5 "cde"
            fmap assemblyBytes assembled `shouldBe` Just "abcde"
            fmap assemblyComplete assembled `shouldBe` Just True
            fmap assemblyNextOffset assembled `shouldBe` Just 5
        it "FR-EVD-011 accepts an empty original" $ do
            let
                assembled = addEvidenceChunk emptyEvidenceAssembly 0 0 BS.empty
            fmap assemblyBytes assembled `shouldBe` Just BS.empty
            fmap assemblyComplete assembled `shouldBe` Just True
        it "FR-EVD-011 refuses gaps, overlaps, changed totals and overruns" $ do
            addEvidenceChunk emptyEvidenceAssembly 1 5 "ab" `shouldBe` Nothing
            addEvidenceChunk emptyEvidenceAssembly 0 1 "ab" `shouldBe` Nothing
            addEvidenceChunk emptyEvidenceAssembly 0 5 BS.empty `shouldBe` Nothing
            let
                first = addEvidenceChunk emptyEvidenceAssembly 0 5 "ab"
            fmap (\a -> addEvidenceChunk a 2 6 "cde") first `shouldBe` Just Nothing
            fmap (\a -> addEvidenceChunk a 1 5 "cde") first `shouldBe` Just Nothing
    describe "resolveQuarantineObject" $ do
        let
            items =
                [ Quarantined testPeer Nothing Nothing Nothing
                , Quarantined otherPeer Nothing Nothing Nothing
                ]
        it "FR-SYN-005 resolves a full ID and a unique suffix" $ do
            fmap quarantinedObject (resolveQuarantineObject (UUID.toText testPeer) items)
                `shouldBe` Right testPeer
            fmap quarantinedObject (resolveQuarantineObject "4d5e6f" items)
                `shouldBe` Right testPeer
        it "FR-SYN-005 refuses ambiguous, short and unknown suffixes" $ do
            resolveQuarantineObject "c4d5e" items `shouldBe` Left False
            resolveQuarantineObject "zzzzzz" items `shouldBe` Left False
            resolveQuarantineObject "000000" items `shouldBe` Left False
            let
                sameSuffix =
                    [ Quarantined testPeer Nothing Nothing Nothing
                    , Quarantined
                        (UUID.fromWords64 0x0194d0aa5b1e7c3e 0x9e2f1a2b3c4d5e6f)
                        Nothing
                        Nothing
                        Nothing
                    ]
            resolveQuarantineObject "4d5e6f" sameSuffix `shouldBe` Left True
