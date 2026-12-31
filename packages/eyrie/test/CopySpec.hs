-- | 確かめ終えたコミットの写し（FR-EYR-129、設計書 6.2・6.3）。
module CopySpec (spec) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.IORef
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Void (Void)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Eyrie
import Eyrie.Digest
import Eyrie.Format.Envelope
import Eyrie.Format.Pack
import Eyrie.Name
import Eyrie.Open (openRecord, openRecordTo)
import Eyrie.Record (Done (..))
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing


spec :: Spec
spec = describe "写し" do
    it "NFR-EYR-003 写しがあれば、既存のコミットを復号せずに開き、答えは変わらない" do
        (whole, disk) <- copied
        (reopened, _) <- onDisk disk \store -> openingWith keyless store >>= outcome
        openedAt reopened `shouldBe` Compared
        answers reopened `shouldBe` answers whole
        everySaid reopened `shouldNotReturn` []
        told <- everySaid reopened
        everySaid whole `shouldReturn` told

    it "FR-EYR-129 写しがなければ、記録の鍵なしでは開けない" do
        (_, disk) <- copied
        (result', _) <- onDisk (without (const True) disk) (openingWith keyless)
        either (const True) (const False) result' `shouldBe` True

    it "FR-EYR-129 写しの一部がなくても、壊れていても、古くても、開いた結果は変わらない" $ checkCoverage $ ioProperty do
        (whole, disk) <- copied
        let
            names = localFiles disk
        length names `shouldSatisfy` (>= 4)
        pure $ forAllBlind (vectorOf (length names) (elements harms)) \chosen -> ioProperty do
            let
                harmed = foldl' (\d (name, (_, harm)) -> harm name d) disk (zip names chosen)
            (r, later) <- onDisk harmed \store -> opening store
            told <- everySaid whole
            told' <- everySaid r
            -- 本文だけが壊れた写しは、読んで気付いてから捨てるので、揃うのは、もう一度開いた後になる
            (_, settled) <- onDisk later opening
            (healed, _) <- onDisk settled \store -> openingWith keyless store >>= outcome
            pure
                ( cover 60 (any ((/= "なし") . fst) chosen) "損ねた"
                    $ counterexample (show (map fst chosen))
                    $ (answers r, told', answers healed) === (answers whole, told, answers whole)
                )

    it "FR-EYR-129 名前の違う場所に置いた写しは、使わない" do
        (whole, disk) <- copied
        let
            indexes = filter ((".index" `isSuffixOf`) . fileName) (localFiles disk)
            contentAt p = Map.findWithDefault "" p (filesOf disk)
            swapped =
                foldl'
                    (\d (p, q) -> putFile p (contentAt q) d)
                    disk
                    (zip indexes (drop 1 indexes <> take 1 indexes))
        length indexes `shouldSatisfy` (>= 2)
        (r, _) <- onDisk swapped opening
        answers r `shouldBe` answers whole
        (result', _) <- onDisk swapped (openingWith keyless)
        either (const True) (const False) result' `shouldBe` True

    it "FR-EYR-129 端末の鍵か、利用側の版が違えば、使わずに作り直す" do
        (whole, disk) <- copied
        let
            other = custodian {findDeviceKey = pure (Right (sampleDeviceKey 201))}
            newer = passbook {copying = (\c -> c {codecVersion = "passbook/next"}) <$> copying passbook}
        for_ [(passbook, other), (newer, custodian)] \(app, keys) -> do
            (result', _) <- onDisk disk (openRecord app keys {findKey = findKey keyless})
            either (const True) (const False) result' `shouldBe` True
            (r, later) <- onDisk disk \store -> openRecord app keys store >>= outcome
            answers r `shouldBe` answers whole
            (reopened, _) <- onDisk later \store -> openRecord app keys {findKey = findKey keyless} store >>= outcome
            answers reopened `shouldBe` answers whole

    it "FR-EYR-129 端末の鍵がなければ、写しを使わず、作らない。置き場を読めなければ、知らせる" do
        (whole, disk) <- copied
        let
            bare = without (const True) disk
        for_ [(Right Nothing, []), (Left KeysUnreachable, [CopiesUnused KeysUnreachable])] \(found', expected') -> do
            (Done r warned, later) <-
                onDisk bare \store -> openingWith custodian {findDeviceKey = pure found'} store >>= either (fail . show) pure
            warned `shouldBe` expected'
            openedAt r `shouldBe` Whole
            answers r `shouldBe` answers whole
            localFiles later `shouldBe` []

    it "FR-EYR-063 全検査は写しのフォルダを一覧も参照もしない" do
        (whole, disk) <- copied
        (opened, later) <- onDisk disk \store -> do
            let
                isolated =
                    store {
                        list = \folder -> if folder == Local then fail "listed local" else list store folder
                        , fetch = \path -> if fst (pathWithin path) == Local then fail "read local" else fetch store path
                        }
            openRecordTo Whole passbook custodian isolated >>= outcome
        answers opened `shouldBe` answers whole
        localFiles later `shouldBe` localFiles disk

    it "FR-EYR-063 元のファイルが変わっていれば、照合と全件は見つけ、一覧だけの深さは見つけない" do
        (_, disk) <- copied
        let
            packs = filesIn Packs disk
        length packs `shouldSatisfy` (>= 1)
        for_ packs \p -> do
            let
                harmed = damageFile p (BS.dropEnd 10) disk
                troublesAt depth =
                    fst <$> onDisk harmed \store ->
                        either (const True) (not . null . troubles . result) <$> openRecordTo depth passbook custodian store
            troublesAt Compared `shouldReturn` True
            troublesAt Whole `shouldReturn` True
            troublesAt Listed `shouldReturn` False

    it "FR-EYR-063 どの深さで開いても、答えは同じ" do
        (whole, disk) <- copied
        for_ [minBound .. maxBound] \depth -> do
            (r, _) <- onDisk disk \store -> openRecordTo depth passbook custodian store >>= outcome
            openedAt r `shouldBe` depth
            answers r `shouldBe` answers whole
            told <- everySaid whole
            everySaid r `shouldReturn` told

    it "EI-7 値を抹消する途中のどこで止まっても、古い写しは使われない" do
        (target, disk) <- onDisk emptyDisk \store -> do
            (r, target) <- founded store >>= note "消す"
            packed <- deposits 2 r >>= pack >>= outcome
            _ <- opening store
            _ <- opening store
            target <$ pure packed
        localFiles disk `shouldNotBe` []
        let
            erasingOn mishap =
                withDisk mishap disk \store -> opening store >>= (`says` (erasing target :| []))
        steps <- operations <$> erasingOn NoMishap
        steps `shouldSatisfy` (> 10)
        for_ [stop n | n <- [0 .. steps], stop <- [StopBefore, StopAfter]] \mishap -> do
            left <- leaves <$> erasingOn mishap
            for_ [Listed, Compared] \depth -> do
                (r, _) <- onDisk left \store -> openRecordTo depth passbook custodian store >>= outcome
                (exact, _) <- onDisk left \store -> openRecordTo Whole passbook custodian store >>= outcome
                answers r `shouldBe` answers exact
                erasures r `shouldBe` erasures exact
                shown <- everyValue r
                everyValue exact `shouldReturn` shown
                lookup target shown
                    `shouldSatisfy` if Set.member target (erasures r) then (== Nothing) else (/= Nothing)
                -- 開き終えて抹消が済めば、どの写しにも残らない
                (_, settled) <- onDisk left opening
                [ ()
                  | Set.member target (erasures r)
                  , place <- localFiles settled
                  , content <- contentsOfCopy settled place
                  , TE.encodeUtf8 "消す" `BS.isInfixOf` content
                  ]
                    `shouldBe` []
                (found', _) <- onDisk left \_ -> readValue r target
                (found'', _) <- onDisk left \_ -> readValue exact target
                found' `shouldBe` found''

    it "FR-EYR-129 規則が読む写しに、抹消できる値の中身は入らない。値の写しは、まとめたファイルの分だけにある" do
        ((), disk) <- onDisk emptyDisk \store -> do
            (r, _) <- founded store >>= note secretText
            packed <- pack r >>= outcome
            _ <- deposits 40 packed >>= note secretText
            () <$ opening store
        let
            holding place =
                [ fileName place
                | content <- contentsOfCopy disk place
                , TE.encodeUtf8 secretText `BS.isInfixOf` content
                ]
        length (localFiles disk) `shouldBe` 5
        length (concatMap (contentsOfCopy disk) (localFiles disk)) `shouldBe` 5
        concatMap holding (localFiles disk) `shouldSatisfy` ((== [True]) . map (".values" `isSuffixOf`))

    it "FR-EYR-129 写しの有無や傷によらず、値の中身も同じに読める。写しがそろえば、復号しない" do
        disk <-
            snd <$> onDisk emptyDisk \store -> do
                (r, _) <- founded store >>= note "まとめた"
                packed <- pack r >>= outcome
                (r', _) <- note "まとめていない" packed
                () <$ opening store <* pure r'
        (exact, _) <- onDisk (without (const True) disk) \store -> openRecordTo Whole passbook custodian store >>= outcome
        told <- everyValue exact
        map snd told `shouldBe` [Written "まとめた", Written "まとめていない"]
        for_ harms \(_, harm) -> do
            let
                values = filter ((".values" `isSuffixOf`) . fileName) (localFiles disk)
            length values `shouldBe` 1
            (r, _) <- onDisk (foldr harm disk values) opening
            everyValue r `shouldReturn` told
        (_, onlyPacked) <- onDisk disk \store -> opening store >>= deposits 1 >>= pack >>= outcome >> opening store
        (locked, _) <- onDisk onlyPacked \store -> openingWith keyless store >>= outcome
        everyValue locked `shouldReturn` told

    it "FR-EYR-129 同じコミットの、値のないファイルが先にあっても、残っている方から値を読む" do
        (target, full) <- onDisk emptyDisk \store -> do
            (r, target) <- founded store >>= note "残っている"
            target <$ (pack r >>= outcome)
        (_, erased) <- onDisk full \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        stripped <- case [bytes | place <- filesIn Packs erased, Just bytes <- [Map.lookup place (filesOf erased)]] of
            [bytes] -> pure bytes
            other -> fail (show (length other) <> " 個")
        -- 消した後のファイルだけが届き、消した宣言はまだ届いていない
        (_, copiedBoth) <- onDisk (putFile (placeIn Packs (replicate 32 '0')) stripped full) opening
        length (filter ((".values" `isSuffixOf`) . fileName) (localFiles copiedBoth)) `shouldBe` 2
        (r, _) <- onDisk copiedBoth opening
        everyValue r `shouldReturn` [(target, Written "残っている")]

    it "NFR-EYR-012 写しを書けなくても、開いた結果は返す" do
        (whole, disk) <- copied
        let
            bare = without (const True) disk
            openingUnder mishap = withDisk mishap bare (openingWith custodian)
        full <- openingUnder NoMishap
        warnedAt <- traverse (fmap answer . openingUnder . FullAt) [0 .. operations full]
        let
            opened = [o | Right (Right o) <- warnedAt]
            unwritten = [o | o <- opened, or [True | CopiesUnwritten _ <- warnings o]]
        length unwritten `shouldSatisfy` (>= 2)
        [() | o <- opened, answers (result o) /= answers whole] `shouldBe` []

    it "FR-EYR-129 利用側の読み方が例外を投げても、元のファイルから開く" do
        (whole, disk) <- copied
        let
            throwing =
                passbook {
                    copying = (\c -> c {unpackEvent = const (errorWithoutStackTrace "読めない")}) <$> copying passbook
                    }
        (r, _) <- onDisk disk \store -> openRecord throwing custodian store >>= either (fail . show) (pure . result)
        answers r `shouldBe` answers whole

    it "FR-EYR-129 途中の一件の本文だけが読めなくても、全件検証と同じ採否と履歴を返す" do
        (whole, disk) <- copied
        expected <- everySaid whole
        for_ [7, 15, 16, 17, 31, 32, 33] \amount -> do
            let
                decode bytes = case unpackEvent fastActs bytes of
                    Just (Banking (Deposit _ _ n)) | n == amount -> errorWithoutStackTrace "読めない"
                    other -> other
                broken = passbook {copying = Just fastActs {unpackEvent = decode}}
            (r, _) <- onDisk disk \store -> openRecordTo Compared broken custodian store >>= outcome
            answers r `shouldBe` answers whole
            everySaid r `shouldReturn` expected

    it "FR-EYR-129 知らない型を含むファイルは、写さない" do
        (_, disk) <- copied
        let
            older =
                passbook {
                    decodeEvent = \e -> if typeName e == "note" then Nothing else decodeEvent passbook e
                    , copying = (\c -> c {codecVersion = "passbook/0"}) <$> copying passbook
                    }
        (r, later) <- onDisk disk \store -> openRecord older custodian store >>= either (fail . show) (pure . result)
        (exact, _) <-
            onDisk disk \store -> openRecordTo Whole older custodian store >>= either (fail . show) (pure . result)
        answers r `shouldBe` answers exact
        (result', _) <- onDisk later (openRecord older custodian {findKey = findKey keyless})
        -- 写しのない二つ目だけが、鍵がなくて読めない
        either (const []) (\o -> [() | NoKey _ _ <- take 1 (troubles (result o))]) result' `shouldBe` [()]

    it "FR-EYR-129 EI-1 署名の合わないコミットを含むファイルは、写さない。開き直しても、偽りのまま断る" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2 >>= pack >>= outcome
        (root, h) <- fst <$> onDisk disk \store -> opening store >>= \r -> (rootOf r,) <$> sole r
        (forged, bytes) <- sealing "nobody" (following disk root h 0 (banking (Deposit 0 0 9)))
        let
            planted = putFile (placeIn Packs "0123456789abcdef0123456789abcdef") (renderPack [bytes]) disk
        (_, first') <- onDisk planted (openingWith custodian)
        localFiles first' `shouldNotBe` []
        (twice, _) <- onDisk first' \store -> openingWith custodian store >>= either (fail . show) (pure . result)
        [i | Rejected i BadSignature <- troubles twice] `shouldBe` [forged]
        Map.member forged (judgements (calculated twice)) `shouldBe` False

    it "FR-EYR-129 読んだ後に書き直されたファイルは、写さない" do
        (target, disk) <- onDisk emptyDisk \store -> do
            (r, target) <- founded store >>= note "消す"
            target <$ (deposits 2 r >>= pack >>= outcome)
        (_, later) <- onDisk disk \store -> do
            before' <- opening store
            -- ほかの書き手が抹消したので、いまは写しがない
            _ <- says before' (erasing target :| []) >>= outcome
            notYet <- newIORef True
            packs <- either (fail . show) (pure . Set.toList . found) =<< list store Packs
            openingWith custodian store {exclusively = rewritingFirst notYet store packs}
                >>= either (fail . show) (const (pure ()))
        localFiles later `shouldBe` []


secretText :: Text
secretText = "だれにも見せない"


-- | まとめたファイル二つと、まとめていないコミットを置き、写しを作り終えた記録。
copied :: IO (Passbook, Disk)
copied = do
    (_, disk) <- onDisk emptyDisk \store -> do
        first' <- founded store >>= deposits 3 >>= pack >>= outcome
        (noted, _) <- note "二つ目" first'
        second' <- pack noted >>= outcome
        _ <- deposits 40 second'
        opening store
    whole <- fst <$> onDisk disk \store -> openRecordTo Whole passbook custodian store >>= outcome
    pure (whole, disk)


-- | 端末の鍵だけがある置き場。一つでも復号しようとすれば、開けない。
keyless :: Custody
keyless = custodian {findKey = const (pure (Right Nothing))}


everySaid :: Passbook -> IO [Entry Act]
everySaid r =
    foldCommits r (wholeRange r) (\seen j -> maybe seen (: seen) (judgedEntry j)) []
        >>= either (fail . show) pure


everyValue :: Passbook -> IO [(ValueRef, Document Void)]
everyValue r =
    foldWithValues
        r
        (wholeRange r)
        ( \seen j held ->
            seen <> [(ValueRef (identity (judgedFootprint j)) n, value) | (n, value) <- IntMap.toList held]
        )
        []
        >>= either (fail . show) pure


localFiles :: Disk -> [Place]
localFiles = filesIn Local


without :: (Place -> Bool) -> Disk -> Disk
without chosen disk = foldl' (flip dropFile) disk (filter chosen (localFiles disk))


harms :: [(String, Place -> Disk -> Disk)]
harms =
    [ ("なし", const id)
    , ("なし", const id)
    , ("消す", dropFile)
    , ("変える", (`damageFile` \b -> BS.dropEnd 1 b <> BS.map (+ 1) (BS.takeEnd 1 b)))
    , ("切る", (`damageFile` \b -> BS.take (BS.length b `div` 2) b))
    , ("空", (`damageFile` const ""))
    ]


-- | 一つの写しを、端末の鍵で開いた中身。
contentsOfCopy :: Disk -> Place -> [ByteString]
contentsOfCopy disk path =
    [ content
    | Just bytes <- [Map.lookup path (filesOf disk)]
    , Just deskKey <- [sampleDeviceKey 200]
    , Just name <- [fromHex (T.takeWhile (/= '.') (T.pack (fileName path))) >>= mkName]
    , purpose <- [ForCopyIndex, ForCopyBodies, ForCopyValues]
    , Just content <- [openCopy purpose deskKey bookName name bytes]
    ]


-- | 初めて排他を取る直前に、ほかの書き手が、まとめたファイルを並べ替えて書き直す。
rewritingFirst :: IORef Bool -> Store -> [Path] -> (Writer -> IO a) -> IO (Either StoreFailure a)
rewritingFirst notYet store packs act = do
    first' <- readIORef notYet
    when first' do
        writeIORef notYet False
        for_ packs \path -> do
            held <- either (fail . show) (maybe (fail "ない") pure) =<< fetch store path
            let
                turned = renderPack (reverse (fst (readPack held)))
            exclusively store (\w -> replace w path turned) `shouldReturn` Right (Right ())
    exclusively store act
