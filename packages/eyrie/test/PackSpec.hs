-- | 小さなファイルをまとめる（FR-EYR-043、設計書 4.4）。
module PackSpec (spec) where

import Data.Foldable (for_)
import Data.IORef
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Format.Pack
import Eyrie.Record (heads)
import Eyrie.Store (Folder (..), Listing (..), Store (..), Writer (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks


packing :: Passbook -> IO Passbook
packing r = pack r >>= outcome


filesIn :: FilePath -> Disk -> [FilePath]
filesIn folder disk = [p | p <- Map.keys (filesOf disk), folder `isPrefixOf` p]


spec :: Spec
spec = describe "まとめる" do
    it "FR-EYR-043 まとめても、答えは変わらず、元のファイルは消える" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 5
        (packed, later) <- onDisk disk \store -> opening store >>= packing
        filesIn "book/commits/" later `shouldBe` []
        length (filesIn "book/packs/" later) `shouldBe` 1
        answers packed `shouldBe` answers r
        (reopened, _) <- onDisk later opening
        answers reopened `shouldBe` answers r

    it "FR-EYR-043 まとめた後の値で、続けて追記できる。まとめる前の値では、開き直しを求める" do
        ((), disk) <- onDisk emptyDisk \store -> do
            r <- founded store >>= deposits 2
            packed <- packing r
            fmap (const ()) <$> says r (banking (Deposit 0 0 1) :| []) >>= (`shouldBe` Left HeadsMoved)
            _ <- deposits 2 packed
            pure ()
        (reopened, _) <- onDisk disk opening
        Map.size (judgements (calculated reopened)) `shouldBe` 5

    it "ED-8 まとめたものを、さらにまとめない" do
        (first', disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2 >>= packing >>= deposits 3
        (_, later) <- onDisk disk \_ -> packing first'
        filesIn "book/packs/" later `shouldBe` filesIn "book/packs/" disk
        (_, twice) <- onDisk disk \store -> opening store >>= packing
        length (filesIn "book/packs/" twice) `shouldBe` 2
        for_ (filesIn "book/packs/" disk) \p -> Map.lookup p (filesOf twice) `shouldBe` Map.lookup p (filesOf disk)

    it "FR-EYR-043 まとめる間も、前に開いた値から読める" do
        ((), _) <- onDisk emptyDisk \store -> do
            r <- founded store
            (r', ref) <- note "読む" r
            other <- opening store
            _ <- packing other
            readValue r' ref `shouldReturn` Right (Present (Written "読む"))
        pure ()

    it "設計書 4.4 大きなコミットは、まとめない" do
        (_, disk) <- onDisk emptyDisk \store -> do
            r <- founded store >>= deposits 2
            (r', _) <- note (T.replicate (1024 * 1024) "a") r
            packing r'
        length (filesIn "book/commits/" disk) `shouldBe` 1
        length (filesIn "book/packs/" disk) `shouldBe` 1

    it "設計書 4.4 まとめたファイルは、16 MiB を超えない" do
        (r, disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            foldl'
                (\earlier _ -> earlier >>= fmap fst . note (T.replicate 900_000 "a"))
                (pure r)
                [1 .. 20 :: Int]
                >>= packing
        let
            sizes = [BS.length b | p <- filesIn "book/packs/" disk, Just b <- [Map.lookup p (filesOf disk)]]
        length sizes `shouldBe` 2
        sizes `shouldSatisfy` all (<= 16 * 1024 * 1024)
        (reopened, _) <- onDisk disk opening
        answers reopened `shouldBe` answers r

    it "設計書 4.4 256 件で、まとめる目安に達する" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 254
        isPackDue r `shouldBe` False
        ((), _) <- onDisk disk \store -> do
            more <- opening store >>= deposits 1
            isPackDue more `shouldBe` True
            packed <- packing more
            isPackDue packed `shouldBe` False
            -- まとめたファイルは、数に入らない
            nearly <- deposits 255 packed
            isPackDue nearly `shouldBe` False
            isPackDue <$> deposits 1 nearly `shouldReturn` True
        pure ()

    it "FR-EYR-101 まとめたファイルが途中で切れても、読めた所までを使い、壊れたと知らせる" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 5 >>= packing
        for_ (filesIn "book/packs/" disk) \path -> do
            (result', _) <- onDisk (damageFile path (BS.dropEnd 10) disk) (openingWith custodian)
            case result' of
                Right (Done r _) -> do
                    [t | t@(Unreadable _ (Broken CutShort)) <- troubles r] `shouldSatisfy` (not . null)
                    Map.size (judgements (calculated r)) `shouldBe` 5
                Left other -> expectationFailure (show other)

    it "FR-EYR-101 コミットのちょうど境目で切れても、末尾の欠けに気付く" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 5 >>= packing
        for_ (filesIn "book/packs/" disk) \path -> do
            lastOne <-
                maybe
                    (fail "封筒がない")
                    pure
                    (foldl' (const Just) Nothing (foldMap (fst . readPack) (Map.lookup path (filesOf disk))))
            (result', _) <-
                onDisk (damageFile path (BS.dropEnd (BS.length lastOne + 4)) disk) (openingWith custodian)
            opened <- either (fail . show) (pure . result) result'
            [() | Unreadable _ (Broken CutShort) <- troubles opened] `shouldBe` [()]
            attempt <- says opened (banking (Deposit 0 0 1) :| [])
            fmap (const ()) attempt `shouldBe` Left Unsound

    it "設計書 4.4 一つだけなら、まとめない" do
        (r, disk) <- onDisk emptyDisk founded
        (_, later) <- onDisk disk \store -> opening store >>= packing
        filesOf later `shouldBe` filesOf disk
        Set.size (heads r) `shouldBe` 1

    it "FR-EYR-043 途中で止まって二か所にあるコミットは、次に開いたときに一つになる" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        (_, packed) <- onDisk disk \store -> opening store >>= packing
        let
            both = Map.foldrWithKey putFile packed (filesOf disk)
            -- 開いたときに作る写しは、記録に含めない
            inRecord = Map.filterWithKey (\p _ -> not ("book/local" `isPrefixOf` p)) . filesOf
        (reopened, later) <- onDisk both opening
        answers reopened `shouldBe` answers r
        inRecord later `shouldBe` inRecord packed

    it "FR-EYR-043 媒体が違う中身を残したら、元を消さず、失敗を返す" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        calm <- withDisk NoMishap disk \store -> opening store >>= pack
        ends <-
            traverse (\n -> withDisk (SpoilAt n) disk \store -> opening store >>= pack) [0 .. operations calm]
        let
            failed = [leaves e | e <- ends, Right (Left (Faulty _)) <- [answer e]]
        length failed `shouldBe` 1
        for_ failed \end -> do
            filesIn "book/packs/" end `shouldBe` []
            (reopened, _) <- onDisk end opening
            answers reopened `shouldBe` answers r

    it "FR-EYR-043 開いた後に壊れたファイルは、まとめず、そのまま残す" do
        (path, disk) <- onDisk emptyDisk \store -> do
            r <- founded store >>= deposits 3
            loose <- either (fail . show) (pure . Set.toList . found) =<< list store Commits
            case loose of
                first' : _ -> do
                    exclusively store (\w -> replace w first' "junk") `shouldReturn` Right (Right ())
                    _ <- pack r >>= outcome
                    fetch store first' `shouldReturn` Right (Just "junk")
                    pure first'
                [] -> fail "ファイルがない"
        filesIn "book/commits/" disk `shouldSatisfy` ((== 1) . length)
        show path `shouldNotBe` ""

    it "FR-EYR-043 二か所にあると見た後で、まとめた方がなくなったら、元を消さない" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        (_, packed) <- onDisk disk \store -> opening store >>= packing
        let
            both = Map.foldrWithKey putFile packed (filesOf disk)
        (_, later) <- onDisk both \store -> do
            packs <- either (fail . show) (pure . Set.toList . found) =<< list store Packs
            -- 排他を待つ間に、まとめていた書き手が、読み戻しに失敗して取り下げる
            opening store {exclusively = \act -> exclusively store (`remove` packs) *> exclusively store act}
        length (filesIn "book/commits/" later) `shouldBe` 3
        (reopened, _) <- onDisk later opening
        answers reopened `shouldBe` answers r

    it "FR-EYR-043 一覧を取った後にまとめられても、取り直して、漏れなく開く" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        ((reopened, tries), _) <- onDisk disk \store -> do
            before' <- opening store
            asked <- newIORef (0 :: Int)
            let
                racing =
                    store {
                        fetch = \path -> do
                            n <- atomicModifyIORef' asked \n -> (n + 1, n)
                            if n == 1 then () <$ (pack before' >>= outcome) else pure ()
                            fetch store path
                        }
            (,) <$> opening racing <*> readIORef asked
        answers reopened `shouldBe` answers r
        tries `shouldSatisfy` (> 4)
