{- | eyrie を通らずに置かれたファイル（要件定義書 4.4、設計書 4.6）。

記録の鍵を持つ者は、正しく封をしたものを置ける。封が開くことは、中身が正しいことを示さない。
-}
module ForeignSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Digest
import Eyrie.Format.Body
import Eyrie.Format.Commit hiding (Commit)
import Eyrie.Name
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, nameOf, nonceOf, saltOf)
import Passbooks


spec :: Spec
spec = describe "よそから置かれたファイル" do
    it "正しく署名したコミットなら、受け入れる" do
        (r, disk) <- began
        (opened, _) <- placing "founder" (following disk (rootOf r) 0 (banking (Deposit 0 0 5))) disk
        troubles opened `shouldBe` []
        Map.size (judgements (calculated opened)) `shouldBe` 3

    it "FR-EYR-027 鍵を持つ者でも、他人の署名は作れない。使わず、壊れたとも言わない" do
        (r, disk) <- began
        (opened, _) <- placing "deputy" (following disk (rootOf r) 0 (banking (Deposit 0 0 5))) disk
        [reason | Rejected _ reason <- troubles opened] `shouldBe` [BadSignature]
        length (troubles opened) `shouldBe` 1
        answers opened `shouldBe` answers r

    it "FR-EYR-027 登録されていない著者のコミットは、使わない" do
        (r, disk) <- began
        (opened, _) <- placing "founder" (following disk (rootOf r) 3 (banking (Deposit 0 0 5))) disk
        [defect | Misplaced _ defect <- troubles opened] `shouldBe` [UnknownAuthor]
        answers opened `shouldBe` answers r

    it "FR-EYR-046 親から作り直せる統合だけを受け入れる" do
        (r, disk) <- began
        (_, disk') <- placing "founder" (following disk (rootOf r) 0 (banking (Deposit 0 0 5))) disk
        (two, _) <- onDisk disk' opening
        Set.size (position two) `shouldBe` 2
        let
            commits = stored disk'
            secret' = expected "根の秘密" (firstOf [s | c <- commits, RootBody s _ _ _ <- [bodyContent (bodyOf c)]])
            parents =
                expected
                    "親"
                    ( several
                        ( Map.fromList
                            [(identityOf c, bodyName (bodyOf c)) | c <- commits, Set.member (identityOf c) (position two)]
                        )
                    )
            joined = mergeOf secret' bookName parents
        (merged, _) <- placing "" joined disk'
        troubles merged `shouldBe` []
        Set.size (position merged) `shouldBe` 1
        (other, _) <- placing "" joined {bodyName = nameOf 77} disk'
        [reason | Rejected _ reason <- troubles other] `shouldBe` [NotThatMerge]

    it "FR-EYR-101 親が欠けたコミットは、使わずに知らせる" do
        (r, disk) <- began
        h <- sole r
        let
            path = pathOf (nameFor disk h)
        (_, longer) <- onDisk disk \store -> opening store >>= deposits 1
        (result', _) <- onDisk (dropFile path longer) (openingWith custodian)
        opened <- either (fail . show) (pure . result) result'
        [missing | Orphaned _ missing <- troubles opened] `shouldBe` [Set.singleton h]

    it "FR-EYR-031 採用されない宣言が置かれても、値は消えない" do
        ((r, target), disk) <- onDisk emptyDisk \store -> founded store >>= note "守る"
        -- 値を知らない分岐からの宣言。署名は正しい
        (opened, later) <- placing "founder" (following disk (rootOf r) 0 (erasing target)) disk
        troubles opened `shouldBe` []
        length [() | Violates _ <- toList (judgements (calculated opened))] `shouldBe` 1
        withValues later `shouldBe` [Written "守る"]

    it "別の記録の封筒は、壊れたと言わず、別のものと言う" do
        (r, disk) <- began
        (_, foreign') <- onDisk emptyDisk \store -> do
            name <- newRecordName
            createRecord passbook (custodyOf name keys) store name 0 (signerFor "founder") (foundingFor name)
                >>= outcome
        let
            stray = Map.filterWithKey (\p _ -> p /= "book/record.json") (filesOf foreign')
        (result', _) <- onDisk (Map.foldrWithKey putFile disk stray) (openingWith custodian)
        opened <- either (fail . show) (pure . result) result'
        [reason | Unreadable _ reason <- troubles opened] `shouldBe` [OtherRecord]
        answers opened `shouldBe` answers r

    it "EI-2 根が二つあれば、どちらかを選ばず、開かない" do
        (_, one) <- onDisk emptyDisk founded
        (_, other) <- onDisk emptyDisk founded
        (result', _) <- onDisk (Map.foldrWithKey putFile one (filesOf other)) (openingWith custodian)
        case result' of
            Left (SeveralRoots roots) -> Set.size roots `shouldBe` 2
            Left failure -> expectationFailure (show failure)
            Right _ -> expectationFailure "開いてしまった"
    where
        began = onDisk emptyDisk \store -> founded store >>= deposits 1
        firstOf = foldr (\x _ -> Just x) Nothing
        keys = toList (sampleRecordKey 1)
        pathOf name = "book/commits/" <> T.unpack (toHex (nameBytes name))
        nameFor disk h = expected "名前" (firstOf [bodyName (bodyOf c) | c <- stored disk, identityOf c == h])

        -- 根か、その後のコミットに続く、一つのイベント
        following disk parent who act =
            Body
                bookName
                (nameOf 66)
                sha256Commit
                ( EventsBody
                    ((parent, nameFor disk parent), who)
                    (parent, nameFor disk parent)
                    (fmap (saltOf 1,) act :| [])
                    Null
                )

        -- この鍵で署名して（統合なら署名せずに）封をし、ファイルを置いて、開く
        placing by body disk = do
            unsigned <- either (fail . show) pure (prepare standardMethods body)
            signature <- case bodyContent body of
                MergeBody _ -> pure Nothing
                _ -> do
                    signed <- sign (signerFor by) (messageOf "sample/1" (preparedIdentity unsigned))
                    either (fail . show) (pure . Just . Signature "sample/1") signed
            commit <- maybe (fail "署名の有無が合わない") pure (close signature unsigned)
            bytes <-
                either (fail . show) pure (sealCommit (expected "鍵" (sampleRecordKey 1)) (nonceOf 1) commit)
            (opened, later) <- onDisk (putFile (pathOf (bodyName body)) bytes disk) (openingWith custodian)
            either (fail . show) (pure . (,later) . result) opened
