-- | 記録を作る・開く・追記する（設計書 4.3、4.6、FR-EYR-039〜042、101）。
module RecordSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Open (openRecord)
import Eyrie.Record (CommitRef (..), heads)
import Eyrie.Store (Folder (..), Listing (..), Store (..), Writer (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, isLeftWith)
import Passbooks


spec :: Spec
spec = describe "記録" do
    describe "追記" appending
    describe "断るとき" refusing
    describe "壊れた記録" damaged
    describe "記録の識別" labels


refusedWith
    :: Either (AppendFailure Permission Problem) (Done Passbook)
    -> AppendFailure Permission Problem
    -> Expectation
refusedWith got wanted = fmap (const ()) got `isLeftWith` wanted


deposit :: Int -> NonEmpty (Typed Plain)
deposit n = banking (Deposit 0 0 n) :| []


appending :: Spec
appending = do
    it "FR-EYR-041 FR-EYR-048 書いたものは、開き直しても同じ答えになる" do
        ((made, written), disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            (r,) <$> deposits 3 r
        (again', _) <- onDisk disk opening
        answers again' `shouldBe` answers written
        Set.size (heads again') `shouldBe` 1
        Map.size (judgements (calculated again')) `shouldBe` 4
        answers again' `shouldNotBe` answers made
        rootOf again' `shouldBe` rootOf made

    it "FR-EYR-095 FR-EYR-039 古い値は変わらず、古い値で追記すると HeadsMoved になり、何も書かない" do
        (r, disk) <- onDisk emptyDisk founded
        ((), later) <- onDisk disk \store -> do
            old <- opening store
            let
                seen = answers old
            _ <- says old (deposit 10) >>= outcome
            answers old `shouldBe` seen
            (`refusedWith` HeadsMoved) =<< says old (deposit 20)
        Map.size (filesOf later) `shouldBe` Map.size (filesOf disk) + 1
        rootOf r `shouldSatisfy` (`Set.member` heads r)

    it "FR-EYR-051 分岐した先端の、どれにも追記できる" do
        (_, base) <- onDisk emptyDisk founded
        (_, left) <- onDisk base \store -> opening store >>= (`says` deposit 10) >>= outcome
        (_, right) <- onDisk base \store -> opening store >>= (`says` deposit 20) >>= outcome
        let
            both = foldl' (\d (path, bytes) -> putFile path bytes d) left (Map.toList (filesOf right))
        (r, after') <- onDisk both \store -> do
            opened <- opening store
            Set.size (heads opened) `shouldBe` 2
            case Set.toList (heads opened) of
                h : _ -> saysAs "deputy" (theDeputy opened) opened h (deposit 30) >>= outcome
                [] -> fail "先端がない"
        Set.size (heads r) `shouldBe` 2
        (reopened, _) <- onDisk after' opening
        answers reopened `shouldBe` answers r
        case reading (calculated reopened) of
            Agreed _ s -> Map.lookup 0 (balances s) `shouldBe` Just 160
            Conflicted c -> expectationFailure (show c)


refusing :: Spec
refusing = do
    it "FR-EYR-048 規則が採用しないものは、書かない" do
        untouched \r -> do
            says r (banking (Withdrawal 0 0 1000) :| []) >>= (`refusedWith` NotAdopted (Violates (Overdrawn 0)))

    it "FR-EYR-103 採用された先端でないコミットの上には、追記できない" do
        ((), _) <- onDisk emptyDisk \store -> do
            r <- founded store >>= deposits 1
            saysAs "founder" (theFounder r) r (rootOf r) (deposit 1) >>= (`refusedWith` NotAHead)
        pure ()

    it "FR-EYR-027 登録した鍵と違う署名は、書く前に断る" do
        untouched \r -> do
            h <- sole r
            saysAs "deputy" (theFounder r) r h (deposit 1) >>= (`refusedWith` WrongSigner BadSignature)

    it "登録されていない者の名では、書けない" do
        untouched \r -> do
            h <- sole r
            saysAs "founder" (Principal (rootOf r) 3) r h (deposit 1) >>= (`refusedWith` Unplaced UnknownAuthor)

    it "FR-EYR-131 使える鍵がなければ、書かない。新しい鍵を渡せば書ける" do
        ((), disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            revoked <- says r (handing 2 r <> (governing (Revoke (theDeputy r)) "" :| [])) >>= outcome
            r' <- says revoked (deposit 1) >>= outcome
            Set.size (heads r') `shouldBe` 1
        -- 新しい鍵だけを持たない者は、古い鍵で書かず、足りない鍵の名前を知る
        ((), _) <- onDisk disk \store -> do
            Done r _ <- openingWith (custodyOf bookName [theKey 1]) store >>= either (fail . show) pure
            [t | t@(NoKey _ _) <- troubles r] `shouldSatisfy` (not . null)
            h <- sole r
            saysAs "founder" (theFounder r) r h (deposit 1) >>= (`refusedWith` Unsound)
        untouched \r -> do
            says r (governing (Revoke (theDeputy r)) "" :| []) >>= (`refusedWith` NoSafeKey)

    it "NFR-EYR-012 鍵の置き場を読めないときは、破損と言わず、何も書かない" do
        (_, disk) <- onDisk emptyDisk founded
        ((), later) <- onDisk disk \store -> do
            result' <- openingWith custodian {findKey = const (pure (Left KeysUnreachable))} store
            fmap (const ()) result' `isLeftWith` KeysFailed KeysUnreachable
        filesOf later `shouldBe` filesOf disk

    it "署名を断られたら、何も書かない" do
        untouched \r -> do
            h <- sole r
            append
                r
                (CommitRef h)
                (theFounder r)
                (Signer "sample/1" (const (pure (Left Declined))))
                (draftOf (deposit 1))
                >>= (`refusedWith` NotSigned Declined)

    it "FR-EYR-019 自分で読めない型のイベントは、書かない" do
        untouched \r -> do
            result' <- says r (Typed "unheard" one Null :| [])
            result' `refusedWith` Unread (Unknown "unheard" one)

    it "FR-EYR-016 上限を超えるコミットは、書かない" do
        untouched \r -> do
            says r (noting (T.replicate (16 * 1024 * 1024) "a") :| []) >>= \case
                Left (Unwritten (TooLarge _ _)) -> pure ()
                other -> expectationFailure (show (fmap (const ()) other))

    -- 二つ目は、返した状態を使ったときに初めて例外になる
    for_ [("すぐに", errorWithoutStackTrace "利用側の誤り"), ("状態の中で", Right (errorWithoutStackTrace "利用側の誤り"))] \(which, thrown) -> do
        it ("FR-EYR-066 利用側の関数が" <> which <> "例外を投げても、何も書かない") do
            (_, disk) <- onDisk emptyDisk founded
            ((), later) <- onDisk disk \store -> do
                Done r _ <- openRecord (raising thrown) custodian store >>= either (fail . show) pure
                result' <- says r (banking (Rename 0 1) :| [])
                result' `refusedWith` CallbackRaised
            filesOf later `shouldBe` filesOf disk

        it ("FR-EYR-066 開くときに利用側の関数が" <> which <> "例外を投げたら、失敗を返す") do
            (_, disk) <- onDisk emptyDisk \store -> founded store >>= (`says` (banking (Rename 0 1) :| [])) >>= outcome
            (result', _) <- onDisk disk (openRecord (raising thrown) custodian)
            fmap (const ()) result' `isLeftWith` CallbackThrew

    for_
        [ ("型を読む関数", passbook {decodeEvent = const thrownHere})
        , ("支配を見分ける関数", passbook {controlOf = const thrownHere})
        , ("頼る権限を返す関数", passbook {reliesOn = const thrownHere})
        , ("宣言を見分ける関数", passbook {erases = const thrownHere})
        , ("署名を確かめる関数", passbook {checkSignature = \_ _ _ -> thrownHere})
        ]
        \(which, app) ->
            it ("FR-EYR-066 開くときに、" <> which <> "が例外を投げても、失敗を返す") do
                (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 1
                (result', _) <- onDisk disk (openRecord app custodian)
                fmap (const ()) result' `isLeftWith` CallbackThrew

    it "FR-EYR-066 分岐を合わせたときだけ例外になる関数でも、開くときに失敗を返す" do
        (_, base) <- onDisk emptyDisk founded
        (_, left) <- onDisk base \store -> opening store >>= (`says` (banking (Rename 0 1) :| [])) >>= outcome
        (_, right) <- onDisk base \store -> opening store >>= (`says` deposit 10) >>= outcome
        let
            together at entry s =
                step (rule (ruling passbook)) at entry s >>= \s' ->
                    if Map.size (names s') == 1 && Map.lookup 0 (balances s') == Just 110
                        then Right (errorWithoutStackTrace "利用側の誤り")
                        else Right s'
            app = passbook {ruling = (ruling passbook) {rule = Rule (start bankRule) together}}
        (alone, _) <- onDisk left (openRecord app custodian)
        fmap (const ()) alone `shouldBe` Right ()
        (result', _) <- onDisk (Map.foldrWithKey putFile left (filesOf right)) (openRecord app custodian)
        fmap (const ()) result' `isLeftWith` CallbackThrew

    it "すでに何かある場所には、記録を作らない" do
        (_, disk) <- onDisk emptyDisk founded
        (result', later) <- onDisk disk foundedOn
        result' `refusedWith` Occupied
        filesOf later `shouldBe` filesOf disk
    where
        one = expected "版" (int53 1)
        thrownHere :: a
        thrownHere = errorWithoutStackTrace "利用側の誤り"
        theKey = expected "鍵" . sampleRecordKey
        handing n r =
            governing
                (Entrust (expected "鍵の名前" (nameOfKey bookName (theKey n))) (Set.singleton (Enrolled (theFounder r))))
                ""
                :| []
        raising thrown = passbook {ruling = (ruling passbook) {rule = Rule (start bankRule) (explode thrown)}}
        explode thrown at entry s
            | Banking (Rename 0 1) `elem` spoken entry = thrown
            | otherwise = step (rule (ruling passbook)) at entry s


-- | 断った後、ディスクが元のままであること。
untouched :: (Passbook -> Expectation) -> Expectation
untouched act = do
    (_, disk) <- onDisk emptyDisk founded
    ((), later) <- onDisk disk (\store -> opening store >>= act)
    filesOf later `shouldBe` filesOf disk


damaged :: Spec
damaged = do
    it "FR-EYR-101 EI-1 どのコミットが壊れても、それと子孫を除いて読め、追記は断り、戻せば直る" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 3
        (whole, _) <- onDisk disk opening
        let
            paths = [p | p <- Map.keys (filesOf disk), p /= "book/record.json"]
            flipped = BS.map (+ 1) . BS.takeEnd 1
        length paths `shouldBe` 4
        for_ paths \path -> do
            let
                broken = damageFile path (\b -> BS.dropEnd 1 b <> flipped b) disk
            (result', later) <- onDisk broken (openingWith custodian)
            filesOf later `shouldBe` filesOf broken
            case result' of
                Left (RootMissing found') -> found' `shouldSatisfy` any isAuthentic
                Left other -> expectationFailure (show other)
                Right (Done r _) -> do
                    troubles r `shouldSatisfy` any isAuthentic
                    let
                        read' = Map.size (judgements (calculated r))
                    -- 壊れた一つと、その子孫の数が、理由の数と合う
                    read' + length (troubles r) `shouldBe` 4
                    read' `shouldSatisfy` (< 4)
                    ((), _) <- onDisk broken \store -> do
                        Done r' _ <- openingWith custodian store >>= either (fail . show) pure
                        h <- sole r'
                        saysAs "founder" (theFounder r') r' h (deposit 1) >>= (`refusedWith` Unsound)
                    pure ()
            let
                mended = maybe broken (\b -> putFile path b broken) (Map.lookup path (filesOf disk))
            (r, _) <- onDisk mended opening
            answers r `shouldBe` answers whole

    it "FR-EYR-101 開いた後にファイルが消えたら、気付いて追記を断る" do
        ((), _) <- onDisk emptyDisk \store -> do
            _ <- founded store
            first' <- either (fail . show) (pure . found) =<< list store Commits
            r <- opening store >>= deposits 1
            exclusively store (`remove` Set.toList first') `shouldReturn` Right (Right ())
            says r (deposit 1) >>= \case
                Left (FilesLost lost) -> Set.size lost `shouldBe` 1
                other -> expectationFailure (show (fmap (const ()) other))
        pure ()

    it "設計書 5.4 知らない型のイベントを含むコミットは、破損と区別し、その先に書かない" do
        (_, disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            says r (noting "x" :| []) >>= outcome
        ((), _) <- onDisk disk \store -> do
            Done r _ <- openRecord older custodian store >>= either (fail . show) pure
            [u | NotUnderstood _ u <- troubles r] `shouldBe` [Unknown "note" (expected "版" (int53 1))]
            says r (deposit 1) >>= (`refusedWith` Unsound)
        pure ()
    where
        isAuthentic = \case
            Unreadable _ NotAuthentic -> True
            _ -> False
        older = passbook {decodeEvent = \e -> if typeName e == "note" then Nothing else decodeEvent passbook e}


labels :: Spec
labels = do
    it "設計書 4.6 記録の識別を失っても、封筒から作り直す" do
        (r, disk) <- onDisk emptyDisk founded
        for_ [Nothing, Just "{", Just ""] \bytes -> do
            let
                lost = maybe (dropFile labelFile) (putFile labelFile) bytes disk
            (again', later) <- onDisk lost opening
            answers again' `shouldBe` answers r
            Map.lookup labelFile (filesOf later) `shouldBe` Map.lookup labelFile (filesOf disk)

    it "NFR-EYR-008 知らない版の記録は、壊れたと言わず、開かない。書き直しもしない" do
        (_, disk) <- onDisk emptyDisk founded
        let
            newer = putFile labelFile "{\"format\":\"eyrie/2\",\"record\":null}" disk
        (result', later) <- onDisk newer (openingWith custodian)
        fmap (const ()) result' `isLeftWith` TooNew (Newer (RecordFormat "eyrie/2"))
        filesOf later `shouldBe` filesOf newer

    it "記録がない場所を開いても、何も作らない" do
        (result', later) <- onDisk emptyDisk (openingWith custodian)
        fmap (const ()) result' `isLeftWith` NothingThere
        filesOf later `shouldBe` Map.empty

    it "設計書 4.2 知らないファイルは、消さずに知らせる" do
        (_, disk) <- onDisk emptyDisk founded
        (result', later) <- onDisk (putFile "book/memo.txt" "x" disk) (openingWith custodian)
        fmap warnings result' `shouldSatisfy` either (const False) (== [Strays ["memo.txt"]])
        Map.member "book/memo.txt" (filesOf later) `shouldBe` True
    where
        labelFile = "book/record.json"
