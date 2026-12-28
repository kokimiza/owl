-- | 壊れた・細工したコミットを、すべて断る（FR-EYR-035、105）。
module TamperSpec (spec) where

import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8

import Eyrie.Document
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Format.Signature
import Eyrie.Name
import FormatSamples


spec :: Spec
spec = describe "壊れたコミット" do
    it "封筒のどのバイトの、どの改変も見つける" do
        whole <- either (fail . show) pure (sealedBytes sample)
        [ (at, change)
          | at <- [0 .. BS.length whole - 1]
          , change <- [1, 2, 4, 8, 16, 32, 64, 128, 255]
          , Right _ <- [opened (altered at change whole)]
          ]
            `shouldBe` []

    it "二つの封筒の中身を入れ替えても見つける" do
        one <- either (fail . show) pure (sealedBytes sample)
        two <- either (fail . show) pure (sealedBytes sample {bodyName = nameOf 10})
        BS.length one `shouldBe` BS.length two
        opened (BS.take 80 one <> BS.drop 80 two) `isLeftWith` NotAuthentic
        opened (BS.take 80 two <> BS.drop 80 one) `isLeftWith` NotAuthentic

    -- ここから先は、記録の鍵を持つ者が、中身を作り替えて正しく封をしたもの
    describe "鍵を持つ者が作った、決まりに合わない本文" do
        it "手を加えなければ開く（ほかの例が、別の理由で落ちていないことの確認）" do
            result <- forged id id
            either (Left . show) (Right . bodyName . bodyOf) result `shouldBe` Right (nameOf 9)

        for_ bodies \(why, old, new, reason) -> it why do
            result <- forged (replaced old new) id
            result `isLeftWith` reason

        for_ closings \(why, old, new, reason) -> it why do
            result <- forged id (replaced old new)
            result `isLeftWith` reason

        it "本文か封の長さが、中身と合わない" do
            for_ [BS.drop 1, (<> "\0"), BS.take 3, const "", ("\xff\xff\xff\xff" <>) . BS.drop 4] \change -> do
                result <- reopened . change =<< honest
                result `isLeftWith` Broken BadLength

    describe "種類ごとの決まり" do
        it "統合のイベント、付随情報、署名、親が一つ、知らない規則、順の違う親を断る" do
            let
                merge = mergeOf theSecret theRecord (severalOf [1, 2])
                withMerge = forgedFrom merge
            unharmed <- withMerge id id
            either (Left . show) (const (Right ())) unharmed `shouldBe` Right ()
            for_
                [ (replaced "\"kind\"" "\"events\":[],\"kind\"", id, Broken Misshapen)
                , (replaced "\"name\"" "\"meta\":null,\"name\"", id, Broken Misshapen)
                , (replaced "eyrie/merge/1" "eyrie/merge/2", id, Newer (MergeRule "eyrie/merge/2"))
                ,
                    ( id
                    , replaced "\"signatures\":[]" "\"signatures\":[{\"scheme\":\"x\",\"value\":\"00\"}]"
                    , Broken Misshapen
                    )
                , (swapped, id, Broken Misshapen)
                , (oneParent, id, Broken Misshapen)
                ]
                \(inBody, inClosing, reason) -> do
                    result <- withMerge inBody inClosing
                    result `isLeftWith` reason
        it "連名は、位置の順に並び、重複も著者もないものだけを読む（FR-EYR-142）" do
            let
                signed n = cutBetween "\"signatures\":[" "],\"values\"" (BS.intercalate "," (replicate n one))
                one = "{\"scheme\":\"x\",\"value\":\"00\"}"
                listing who = replaced "\"cosigners\":[]" ("\"cosigners\":[" <> BS.intercalate "," (map cosigner who) <> "]")
            kept <- forged (listing ["0", "1"]) (signed 3)
            either (Left . show) (const (Right ())) kept `shouldBe` Right ()
            for_ [["1", "0"], ["1", "1"]] \who -> do
                result <- forged (listing who) (signed 3)
                result `isLeftWith` Broken Misshapen
        it "FR-EYR-143 このコミットで登録した連名は、前からの主体の後に、番号の順で、重複なく並ぶ" do
            let
                signed n = cutBetween "\"signatures\":[" "],\"values\"" (BS.intercalate "," (replicate n one))
                one = "{\"scheme\":\"x\",\"value\":\"00\"}"
                listing who = replaced "\"cosigners\":[]" ("\"cosigners\":[" <> BS.intercalate "," who <> "]")
                here n = "{\"self\":" <> n <> "}"
            kept <- forged (listing [cosigner "0", here "0", here "1"]) (signed 4)
            either (Left . show) (const (Right ())) kept `shouldBe` Right ()
            for_
                [ [here "0", cosigner "0", here "1"]
                , [cosigner "0", here "1", here "0"]
                , [cosigner "0", here "1", here "1"]
                , [cosigner "0", here "0", here "-1"]
                ]
                \who -> do
                    result <- forged (listing who) (signed 4)
                    result `isLeftWith` Broken Misshapen
            -- 署名の数が合っていても、後に置いた前からの主体を、黙って落とさない
            dropped <- forged (listing [here "0", cosigner "0", here "1"]) (signed 3)
            dropped `isLeftWith` Broken Misshapen
        it "本文の著者が自分自身を指せるのは、根だけ" do
            result <-
                forged (cutBetween "\"author\":" ",\"digest\":\"sha256/commit/1\",\"events\"" "{\"self\":0}") id
            result `isLeftWith` Broken Misshapen
    where
        altered at change whole = BS.take at whole <> BS.singleton (BS.index whole at `xor` change) <> BS.drop (at + 1) whole
        forged = forgedFrom sample
        honest = do
            commit <- openedCommit sample
            pure
                ( contentOf
                    (bodyBytes commit)
                    "{\"signatures\":[{\"scheme\":\"x\",\"value\":\"00\"}],\"values\":[null,null]}"
                )
        reopened content =
            opened
                <$> maybe (fail "封をできない") pure (sealEnvelope ForCommit theKey theRecord (nameOf 9) (nonceOf 0) content)


cosigner :: ByteString -> ByteString
cosigner at =
    "{\"commit\":{\"digest\":{\"alg\":\"sha256/commit/1\",\"value\":\""
        <> BS.replicate 64 0x31
        <> "\"},\"name\":\""
        <> BS.replicate 32 0x31
        <> "\"},\"event\":"
        <> at
        <> "}"


bodies :: [(String, ByteString, ByteString, Unreadable)]
bodies =
    [ ("空白", "\"kind\":", "\"kind\": ", Broken NotCanonical)
    , ("知らない欄", "\"kind\"", "\"extra\":1,\"kind\"", Broken Misshapen)
    , ("足りない欄", "\"meta\":null,", "", Broken Misshapen)
    , ("イベントの知らない欄", "\"type\":\"sample\"", "\"note\":1,\"type\":\"sample\"", Broken Misshapen)
    , ("知らない種類", "\"kind\":\"events\"", "\"kind\":\"notes\"", Broken Misshapen)
    , ("違う種類", "\"kind\":\"events\"", "\"kind\":\"merge\"", Broken Misshapen)
    ,
        ( "見出しと違う名前"
        , "44444444444444444444444444444409"
        , "4444444444444444444444444444440a"
        , Broken NameDiffers
        )
    ,
        ( "見出しと違う記録"
        , "11111111111111111111111111111111"
        , "11111111111111111111111111111112"
        , Broken NameDiffers
        )
    ,
        ( "大文字の十六進"
        , "11111111111111111111111111111111"
        , "1111111111111111111111111111111A"
        , Broken Misshapen
        )
    , ("短い名前", "11111111111111111111111111111111", "1111", Broken Misshapen)
    ,
        ( "知らないダイジェストの方式"
        , "\"digest\":\"sha256/commit/1\",\"events\""
        , "\"digest\":\"sha256/commit/2\",\"events\""
        , Newer (DigestMethod "sha256/commit/2")
        )
    , ("連名の欄がない", "\"cosigners\":[],", "", Broken Misshapen)
    , ("署名の数より多い連名", "\"cosigners\":[]", "\"cosigners\":[" <> cosigner "0" <> "]", Broken Misshapen)
    , ("文字列の版", "\"version\":1", "\"version\":\"1\"", Broken Misshapen)
    , ("負の番号の著者", "\"event\":0", "\"event\":-1", Broken Misshapen)
    ,
        ( "値のハッシュの知らない方式"
        , "sha256/redactable/1"
        , "sha256/redactable/2"
        , Newer (ValueHash "sha256/redactable/2")
        )
    ]


closings :: [(String, ByteString, ByteString, Unreadable)]
closings =
    [ ("書き換えた値", "\"A\"", "\"Z\"", Broken ValuesDiffer)
    , ("末尾の余分な値", "\"B\"]]", "\"B\"],null]", Broken ValuesDiffer)
    ,
        ( "足りない値"
        , ",[\"5555555555555555555555555555555555555555555555555555555555555501\",\"B\"]"
        , ""
        , Broken ValuesDiffer
        )
    , ("多すぎる値", "\"values\":[", "\"values\":[null,", Broken ValuesDiffer)
    ,
        ( "ソルトの違う値"
        , "5555555555555555555555555555555555555555555555555555555555555500"
        , "5555555555555555555555555555555555555555555555555555555555555501"
        , Broken ValuesDiffer
        )
    ,
        ( "短いソルト"
        , "5555555555555555555555555555555555555555555555555555555555555500"
        , "55"
        , Broken Misshapen
        )
    , ("封の知らない欄", "\"values\"", "\"tag\":1,\"values\"", Broken Misshapen)
    , ("署名がない", "{\"scheme\"", "{\"extra\":1,\"scheme\"", Broken Misshapen)
    ]


sample :: Body (Salt, Plain)
sample =
    eventsBody
        ( Typed "sample" (Int53 1) (Redactable (saltOf 0, Written "A"))
            :| [Typed "other" (Int53 1) (Redactable (saltOf 1, Written "B"))]
        )


-- | 本文と封のバイト列を作り替えて、正しい鍵で封をし直す。
forgedFrom
    :: Body (Salt, Plain)
    -> (ByteString -> ByteString)
    -> (ByteString -> ByteString)
    -> IO (Either Unreadable (Commit Unverified))
forgedFrom body inBody inClosing = do
    whole <- either (fail . show) pure (sealedBytes body)
    (name, content) <- either (fail . show) pure (openEnvelope ForCommit theKey theRecord whole)
    (bytes, closing) <- either (fail . show) pure (readContent content)
    remade <-
        maybe (fail "封をできない") pure $
            sealEnvelope
                ForCommit
                theKey
                theRecord
                name
                (nonceOf 0)
                (contentOf (inBody bytes) (inClosing closing))
    pure (opened remade)


-- | 最初に現れた所だけを置き換える。なければ、見つからなかったことが分かる値にする。
replaced :: ByteString -> ByteString -> ByteString -> ByteString
replaced old new whole = case BS.breakSubstring old whole of
    (_, "") -> "置き換える所がない：" <> old
    (front, back) -> front <> new <> BS.drop (BS.length old) back


cutBetween :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString
cutBetween start end new whole = front <> start <> new <> snd (BS.breakSubstring end back)
    where
        (front, back) = BS.breakSubstring start whole


-- | 統合の本文の、二つの親を入れ替える。
swapped, oneParent :: ByteString -> ByteString
swapped = onParents \one two -> two <> "," <> one
oneParent = onParents const


onParents :: (ByteString -> ByteString -> ByteString) -> ByteString -> ByteString
onParents change whole = front <> start <> change one two <> rest
    where
        start = "\"parents\":["
        (front, found) = BS.breakSubstring start whole
        (inside, rest) = BS8.break (== ']') (BS.drop (BS.length start) found)
        (one, two) = BS.drop 1 <$> BS.splitAt (BS.length inside `div` 2) inside
