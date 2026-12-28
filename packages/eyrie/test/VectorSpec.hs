-- | 別の実装（@vectors/make.py@）が作ったバイト列と一致する。書き手と読み手を同時に変えても気付ける（設計書 9.3）。
module VectorSpec (spec) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Document
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Format.Fields (object)
import Eyrie.Format.Pack
import Eyrie.Format.Signature
import Eyrie.Format.Witness
import Eyrie.Name
import FormatSamples hiding (nameOf, nonceOf, saltOf, theKey, theRecord, theSecret)


spec :: Spec
spec = beforeAll sampleFile $ describe "形式の見本" do
    it "鍵の名前" \file -> (keyNameBytes <$> nameOfKey record key) `shouldBe` Map.lookup "key-name" file

    it "五つのコミットの本文・識別子・封筒が、バイト単位で一致する" \file -> do
        root <- written file "root" 1 Set.empty rootBody
        left <- written file "events" 2 (Set.singleton 1) (leftBody root)
        right <- written file "other" 3 Set.empty (rightBody root)
        let
            heads = Map.fromList [(left, nameOf 2), (right, nameOf 3)]
        parents <- maybe (fail "親が二つない") pure (several heads)
        _ <- written file "merge" 4 Set.empty (mergeOf secret record parents)
        _ <- written file "resolution" 5 Set.empty (resolutionBody root parents right)
        pure ()

    it "見本を読み、署名を確かめられる" \file -> do
        root' <- at file "root.identity" >>= identified
        pack <- at file "pack"
        let
            (envelopes, trouble) = readPack pack
        trouble `shouldBe` Nothing
        commits <- traverse (either (fail . show) pure . openCommit standardMethods key record) envelopes
        fmap (either (Left . show) (Right . identityOf) . verify secret (checking root')) commits
            `shouldBe` fmap (Right . identityOf) commits
        identities <-
            traverse (at file . (<> ".identity")) ["root", "events", "other", "merge", "resolution"]
        fmap (commitIdBytes . identityOf) commits `shouldBe` identities

    it "証言の封筒が、バイト単位で一致する" \file -> do
        [root, left, right] <-
            traverse ((identified =<<) . at file . (<> ".identity")) ["root", "events", "other"]
        envelope <- at file "witness.envelope"
        (witness, signature) <-
            either (fail . show) pure (openWitness standardMethods secret key record envelope)
        (witnessAuthor witness, witnessNumber witness, witnessCount witness)
            `shouldBe` (((root, nameOf 1), 0), 2, 3)
        witnessHeads witness `shouldBe` Map.fromList [(left, nameOf 2), (right, nameOf 3)]
        checkedBy "author" (witnessMessage "sample/1" witness) signature `shouldBe` Genuine
        sealWitness standardMethods secret key (nonceOf 6) witness signature `shouldBe` Right envelope
    where
        checking root' who =
            checkedBy
                ( if who == Principal root' 1
                    then "cosigner"
                    else if enrolledIn who == root' then "author" else "newcomer"
                )
        identified = maybe (fail "識別子の長さが違う") pure . commitId sha256Commit


type SampleFile = Map Text ByteString


sampleFile :: IO SampleFile
sampleFile = do
    text <- TE.decodeUtf8 <$> BS.readFile "vectors/format-1.txt"
    let
        entries =
            [ (name, T.drop 3 value) | line <- T.lines text, (name, value) <- [T.breakOn " = " line], value /= ""
            ]
    Map.fromList <$> traverse (traverse (maybe (fail "見本が十六進でない") pure . fromHex)) entries


at :: SampleFile -> Text -> IO ByteString
at file name = maybe (fail ("見本にない：" <> T.unpack name)) pure (Map.lookup name file)


-- | 本文、識別子、封筒を見本と比べ、識別子を返す。番号で指した値は、書いてから消す。
written :: SampleFile -> Text -> Int -> Set Int -> Body (Salt, Plain) -> IO CommitId
written file title nonce erased body = do
    prepared <- either (fail . show) pure (prepare standardMethods body)
    let
        identity = preparedIdentity prepared
        signatures =
            [ signatureBy who (messageOf "sample/1" identity)
            | (who, _) <- zip ["author", "cosigner", "newcomer"] (signersIn identity body)
            ]
    commit <- maybe (fail "封をできない") pure (close signatures prepared)
    at file (title <> ".body") >>= shouldBe (bodyBytes commit)
    at file (title <> ".identity") >>= shouldBe (commitIdBytes identity)
    at file (title <> ".envelope")
        >>= shouldBe (sealCommit key (nonceOf nonce) (withoutValues erased commit)) . Right
    pure identity


record :: RecordName
record = expected "記録の名前" (recordName (BS.pack [0 .. 15]))


key :: RecordKey
key = expected "鍵" (recordKey (BA.convert (BS.pack [32 .. 63])))


secret :: RootSecret
secret = expected "根の秘密" (rootSecret (BS.pack [64 .. 95]))


nameOf :: Int -> Name
nameOf n = expected "名前" (mkName (BS.replicate 15 0 <> BS.singleton (fromIntegral n)))


saltOf :: Int -> Salt
saltOf n = expected "ソルト" (mkSalt (BS.replicate 31 0 <> BS.singleton (fromIntegral n)))


nonceOf :: Int -> Nonce
nonceOf n = expected "使い捨ての値" (mkNonce (BS.pack [100 .. 122] <> BS.singleton (fromIntegral n)))


bodyWith :: Int -> Content r -> Body r
bodyWith n = Body record (nameOf n) sha256Commit


event :: Text -> Int -> Document r -> Typed r
event kind version = Typed kind (Int53 (fromIntegral version))


rootBody :: Body (Salt, Plain)
rootBody =
    bodyWith
        1
        (RootBody secret 0 (event "Opened" 1 value :| []) (object [("at", Written "2026-12-26")]))
    where
        value =
            object
                [ ("b", List [Null, Flag True, Flag False, Small (Int53 (-7))])
                , ("a", Written "引用符\" 逆斜線\\ 改行\n 制御\x01\x1f\x7f 絵文字😀")
                , ("B-1", object [])
                ]


leftBody, rightBody :: CommitId -> Body (Salt, Plain)
leftBody root =
    bodyWith 2 $
        EventsBody
            (Byline ((root, nameOf 1), 0) (Map.singleton (Principal root 1) (nameOf 1)))
            (IntSet.singleton 1)
            (root, nameOf 1)
            ( event "Named" 2 (Redactable (saltOf 1, customer))
                :| [event "Noted" 1 (List [Redactable (saltOf 2, Written "消した値")])]
            )
            (Redactable (saltOf 3, Null))
    where
        customer = object [("name", Written "取引先"), ("limit", Small (Int53 9007199254740991))]
rightBody root =
    bodyWith 3 $
        EventsBody
            (Byline ((root, nameOf 1), 0) Map.empty)
            IntSet.empty
            (root, nameOf 1)
            (event "Noted" 1 (Written (T.replicate 300 "x")) :| [])
            Null


resolutionBody :: CommitId -> Several -> CommitId -> Body (Salt, Plain)
resolutionBody root parents dropped =
    bodyWith 5 $
        ResolutionBody
            (Byline ((root, nameOf 1), 0) Map.empty)
            parents
            (Map.singleton dropped (nameOf 3))
            Null
            (Redactable (saltOf 4, Written "二重に入れた"))
