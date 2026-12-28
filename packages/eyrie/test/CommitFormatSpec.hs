-- | コミットの本文・署名・抹消できる値の往復（設計書 2.2〜2.6）。
module CommitFormatSpec (spec) where

import Data.Foldable (toList)
import Data.Functor (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie.Commit (DigestName, Principal (..), commitId, digestName)
import Eyrie.Digest
import Eyrie.Document
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Signature
import Eyrie.Name
import FormatSamples


spec :: Spec
spec = describe "コミットの形式" do
    it "四つの種類を、書いて読むと元に戻る" $ checkCoverage $ forAll anyBody \body ->
        cover 10 (kindOf body == Root) "根"
            $ cover 10 (kindOf body == Merge) "統合"
            $ cover 10 (kindOf body == Resolution) "解決"
            $ cover 30 (length (toList body) >= 2) "抹消できる値が二つ以上"
            $ fmap (fmap contents . bodyOf) (either (Left . Broken . const Misshapen) opened (sealedBytes body))
                === Right (Just <$> body)

    it "暗号化し直しても、識別子と本文と署名は変わらない（FR-EYR-012）" $ forAll anyBody \body ->
        ioProperty do
            commit <- openedCommit body
            resealed <- either (fail . show) pure (sealCommit (aKey 9) (nonceOf 5) commit)
            first' <- either (fail . show) pure (sealedBytes body)
            pure
                (resealed =/= first' .&&. openCommit standardMethods (aKey 9) theRecord resealed === Right commit)

    describe "署名（FR-EYR-027〜029）" do
        it "正しい署名を通し、違う鍵と違う本文の署名を断り、知らない方式は保留にする" do
            commit <- openedCommit twoEvents
            fmap identityOf (verify theSecret (const (checkedBy "author")) commit)
                `shouldBe` Right (identityOf commit)
            void (verify theSecret (const (checkedBy "someone")) commit) `shouldBe` Left BadSignature
            void (verify theSecret (\_ _ _ -> UnknownScheme) commit) `shouldBe` Left (CannotCheck "sample/1")
        it "署名の対象は、用途・署名の方式・ダイジェストの方式で変わる" do
            let
                messages =
                    [ messageFor purpose scheme method (BS.replicate 32 1)
                    | purpose <- ["a", "b"]
                    , scheme <- ["x", "y"]
                    , method <- ["m", "n"]
                    ]
            Set.size (Set.fromList [bytes | SignedMessage bytes <- messages]) `shouldBe` 8
        it "統合に署名は付けられず、統合のほかは署名なしでは封をできない" do
            merge <- prepared (mergeOf theSecret theRecord (severalOf [1, 2]))
            entry <- prepared twoEvents
            isJust (close [] merge) `shouldBe` True
            isJust (close [Signature "sample/1" "x"] merge) `shouldBe` False
            isJust (close [] entry) `shouldBe` False
        describe "連名（FR-EYR-142）" do
            let
                together others = (twoEvents) {bodyContent = shared others}
                shared others =
                    EventsBody
                        (Byline (referenceOf 1, 0) (Map.fromList others))
                        IntSet.empty
                        (referenceOf 2)
                        (event Null :| [])
                        Null
                at n i = (Principal (fst (referenceOf n)) i, nameOf n)
                pair = together [at 1 1, at 3 0]
                -- 著者と一人目は正しく、二人目だけを変える
                last' answer who message signature
                    | who == fst (at 3 0) = answer
                    | who == fst (at 1 1) = checkedBy "cosigner" message signature
                    | otherwise = checkedBy "author" message signature
            it "本文に書いた全員の署名を、それぞれの主体について確かめる" do
                commit <- openedCommit pair
                signersIn (identityOf commit) (bodyOf commit)
                    `shouldBe` [Principal (fst (referenceOf 1)) 0, fst (at 1 1), fst (at 3 0)]
                void (verify theSecret (last' Genuine) commit) `shouldBe` Right ()
                void (verify theSecret (last' Forged) commit) `shouldBe` Left BadSignature
                void (verify theSecret (last' UnknownScheme) commit) `shouldBe` Left (CannotCheck "sample/1")
            it "知らない方式があっても、一つでも偽りなら断る" do
                commit <- openedCommit pair
                let
                    answers who = if who == fst (at 1 1) then UnknownScheme else if who == fst (at 3 0) then Forged else Genuine
                void (verify theSecret (\who _ _ -> answers who) commit) `shouldBe` Left BadSignature
            it "人数の合わない署名では、封をできない" do
                made <- prepared pair
                let
                    one = Signature "sample/1" "x"
                [n | n <- [0 .. 5], isJust (close (replicate n one) made)] `shouldBe` [3]
            it "FR-EYR-143 このコミットで登録した主体の署名は、前からの主体の後に、イベントの順で並ぶ" do
                let
                    joining =
                        (twoEvents) {
                            bodyContent =
                                EventsBody
                                    (Byline (referenceOf 1, 0) (Map.fromList [at 3 0]))
                                    (IntSet.fromList [2, 0])
                                    (referenceOf 2)
                                    (event Null :| [])
                                    Null
                            }
                commit <- openedCommit joining
                signersIn (identityOf commit) (bodyOf commit)
                    `shouldBe` [ Principal (fst (referenceOf 1)) 0
                               , fst (at 3 0)
                               , Principal (identityOf commit) 0
                               , Principal (identityOf commit) 2
                               ]
            it "連名を外した本文は、別のコミットになる" do
                with <- openedCommit pair
                without <- openedCommit (together [at 1 1])
                identityOf with `shouldNotBe` identityOf without
            it "著者を連名にも書いたものを断る" $
                sealed (together [at 1 0]) `isLeftWith` WouldNotRead (Broken Misshapen)
        it "統合は、親から作り直した名前と一致しなければ断る（FR-EYR-046）" do
            let
                merge = mergeOf theSecret theRecord (severalOf [1, 2])
            honest <- openedCommit merge
            void (verify theSecret (\_ _ _ -> Forged) honest) `shouldBe` Right ()
            renamed <- openedCommit merge {bodyName = nameOf 3}
            void (verify theSecret (\_ _ _ -> Genuine) renamed) `shouldBe` Left NotThatMerge
        it "統合の名前は、親の集合と根の秘密だけで決まる" do
            let
                name secret = bodyName . mergeOf @Plain secret theRecord . severalOf
                otherSecret = expected "根の秘密" (rootSecret (BS.replicate 32 0x34))
            name theSecret [1, 2, 3] `shouldBe` name theSecret [3, 1, 2]
            name theSecret [1, 2] `shouldNotBe` name theSecret [1, 3]
            name theSecret [1, 2] `shouldNotBe` name theSecret [1, 2, 3]
            name theSecret [1, 2] `shouldNotBe` name otherSecret [1, 2]

    describe "抹消できる値（FR-EYR-021、030、031）" do
        it "番号で指した値だけがソルトごと消え、識別子・本文・署名は変わらない" do
            commit <- openedCommit twoEvents
            let
                erased = withoutValues (Set.singleton 1) commit
            resealed <-
                either
                    (fail . show)
                    pure
                    (sealCommit theKey (nonceOf 1) erased >>= either (Left . WouldNotRead) Right . opened)
            fmap contents (toList (bodyOf resealed))
                `shouldBe` [Just (saltOf 0, Written "A"), Nothing, Just (saltOf 2, Written "C")]
            (identityOf resealed, bodyBytes resealed, signaturesOf resealed)
                `shouldBe` (identityOf commit, bodyBytes commit, signaturesOf commit)
            fmap identityOf (verify theSecret (const (checkedBy "author")) resealed)
                `shouldBe` Right (identityOf commit)
        it "値の平文は、本文に現れない" do
            commit <- openedCommit (withValue (Redactable (saltOf 0, Written "秘密の値")))
            ("\xe7\xa7\x98" `BS.isInfixOf` bodyBytes commit) `shouldBe` False
        it "番号は、イベント、付随情報、理由の順に付く" do
            let
                marked text = Redactable (saltOf 0, Written text)
                body =
                    Body theRecord (nameOf 9) sha256Commit $
                        ResolutionBody
                            (Byline (referenceOf 1, 0) Map.empty)
                            (severalOf [1, 2])
                            Map.empty
                            (marked "付随")
                            (marked "理由")
            commit <- openedCommit body
            fmap (fmap snd . contents) (toList (bodyOf commit))
                `shouldBe` [Just (Written "付随"), Just (Written "理由")]
            entry <-
                openedCommit
                    ( twoEvents {
                        bodyContent =
                            EventsBody
                                (Byline (referenceOf 1, 0) Map.empty)
                                IntSet.empty
                                (referenceOf 2)
                                (event (marked "出来事") :| [])
                                (marked "付随")
                        }
                    )
            fmap (fmap snd . contents) (toList (bodyOf entry))
                `shouldBe` [Just (Written "出来事"), Just (Written "付随")]

    describe "書けないもの" do
        it "読み戻せない深さの値を、書かずに断る" do
            let
                deep n = foldr (const (List . pure)) Null [1 .. n :: Int]
            fmap identityOf (sealed (withValue (deep 61))) `shouldSatisfy` either (const False) (const True)
            sealed (withValue (deep 62)) `isLeftWith` WouldNotRead (Broken TooDeep)
            sealed (withValue (Redactable (saltOf 0, deepPlain 65))) `isLeftWith` WouldNotRead (Broken TooDeep)
        it "封をした大きさが運び手の上限を超えたら断る（FR-EYR-016）" do
            let
                body = withValue (Written (T.replicate (16 * 1024 * 1024) "a"))
            case sealedBytes body of
                Left (TooLarge actual limit) -> (actual > limit, limit) `shouldBe` (True, 16 * 1024 * 1024 - 1024)
                other -> expectationFailure (either show (const "書けてしまった") other)
        it "負の番号の著者を断る" $
            sealed
                twoEvents {
                    bodyContent =
                        EventsBody
                            (Byline (referenceOf 1, -1) Map.empty)
                            IntSet.empty
                            (referenceOf 2)
                            (event Null :| [])
                            Null
                    }
                `isLeftWith` WouldNotRead (Broken Misshapen)

    describe "ダイジェストの方式（FR-EYR-107、108）" do
        it "方式は本文に書いてあり、新しい方式のコミットが古い方式の親を指せる" do
            let
                body = twoEvents {bodyMethod = second}
            made <- either (fail . show) pure (prepare both body)
            digestName (preparedIdentity made) `shouldBe` second
            commit <- maybe (fail "封をできない") pure (close [Signature "sample/1" "x"] made)
            bytes <- either (fail . show) pure (sealCommit theKey (nonceOf 0) commit)
            fmap identityOf (openCommit both theKey theRecord bytes) `shouldBe` Right (preparedIdentity made)
            opened bytes `isLeftWith` Newer (DigestMethod second)
        it "知らない方式の親を指すコミットも「新しい」" do
            let
                parent = (expected "識別子" (commitId second (BS.replicate 32 1)), nameOf 1)
                body =
                    twoEvents {
                        bodyContent =
                            EventsBody (Byline (referenceOf 1, 0) Map.empty) IntSet.empty parent (event Null :| []) Null
                        }
            sealed body `isLeftWith` WouldNotRead (Newer (DigestMethod second))
        it "統合の方式は、規則の版が決める" $
            either
                Just
                (const Nothing)
                (prepare both (mergeOf theSecret theRecord (severalOf [1, 2])) {bodyMethod = second})
                `shouldBe` Just (WouldNotRead (Broken Misshapen))
        it "方式の名前、値の順に並ぶ" do
            let
                made method byte = expected "識別子" (commitId method (BS.replicate 32 byte))
            compare (made "a" 9) (made "b" 1) `shouldBe` LT
            compare (made "a" 1) (made "a" 9) `shouldBe` LT
    where
        second = "sample-digest/1" :: DigestName
        both = Map.insert second (hashFor "sample-digest" . pure) standardMethods
        prepared = either (fail . show) pure . prepare standardMethods
        event = Typed "sample" (Int53 1)
        withValue value = eventsBody (event value :| [])
        twoEvents =
            eventsBody
                ( event (Redactable (saltOf 0, Written "A"))
                    :| [event (List [Redactable (saltOf 1, Written "B"), Redactable (saltOf 2, Written "C")])]
                )
        deepPlain n = foldr (const (List . pure)) Null [1 .. n :: Int]


data Kind = Root | Events | Merge | Resolution
    deriving stock Eq


kindOf :: Body r -> Kind
kindOf body = case bodyContent body of
    RootBody {} -> Root
    EventsBody {} -> Events
    MergeBody {} -> Merge
    ResolutionBody {} -> Resolution
