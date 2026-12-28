-- | コミットを、暗号化したバイト列にする。読んで確かめる（設計書 2.2〜2.6）。
module Eyrie.Format.Commit
    ( Commit
    , Standing (..)
    , Value (..)
    , bodyOf
    , identityOf
    , bodyBytes
    , signaturesOf
    , Prepared
    , prepare
    , preparedIdentity
    , preparedBody
    , messageOf
    , close
    , sealCommit
    , largest
    , openCommit
    , Rejection (..)
    , verify
    , Claim
    , claimOf
    , checkClaim
    , withoutValues
    , filledFrom
    )
where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (StateT (..), runState, state)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Short (ShortByteString)
import Data.Foldable (for_, toList, traverse_)
import Data.Set (Set)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit (CommitId, Principal, commitId, commitIdBytes, digestName)
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Document.Canonical
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.Format.Signature
import Eyrie.Name


-- | 復号しただけか、署名まで確かめたか。鍵を持つ者は他人の名でも書けるので、復号できたことは著者を示さない（要件定義書 4.4）。
data Standing
    = Unverified
    | Verified


-- | 抹消できる値。本文にはハッシュだけがあり、中身は消されているか、届いていないことがある。
data Value = Value {
    commitment :: Commitment
    , contents :: Maybe (Salt, Plain)
    }
    deriving stock (Eq, Show)


-- | 確かめていないものを確かめたことにする道は、'verify' だけにする。
type role Commit nominal


data Commit (standing :: Standing) = Commit {
    identityOf :: CommitId
    , bodyBytes :: ByteString
    -- ^ ダイジェストの対象。読んだまま持ち、書き直さない
    , bodyOf :: Body Value
    , signaturesOf :: [Signature]
    -- ^ 'signersIn' と同じ順で、同じ数
    }
    deriving stock (Eq, Show)


-- | 署名する直前のコミット。識別子は決まっている。
newtype Prepared = Prepared (Commit Unverified)


-- | 読み戻せることを確かめてから渡す。読めないものを履歴に残さない。
prepare :: Methods -> Body (Salt, Plain) -> Either Unwritable Prepared
prepare methods body = first WouldNotRead do
    let
        valued = (\(salt, value) -> Value (commitmentTo salt value) (Just (salt, value))) <$> body
        bytes = renderCommitted (bodyDocument (commitment <$> valued))
    (identity, _) <- readIdentified methods bytes
    traverse_ (readPlain . renderPlain . snd) body
    pure (Prepared (Commit identity bytes valued []))


readIdentified :: Methods -> ByteString -> Either Unreadable (CommitId, Body Commitment)
readIdentified methods bytes = do
    body <- readCommitted bytes >>= readBody methods
    identity <-
        maybe (Left (Newer (DigestMethod (bodyMethod body)))) Right do
            compute <- Map.lookup (bodyMethod body) methods
            commitId (bodyMethod body) (compute bytes)
    pure (identity, body)


preparedIdentity :: Prepared -> CommitId
preparedIdentity (Prepared commit) = identityOf commit


preparedBody :: Prepared -> Body Value
preparedBody (Prepared commit) = bodyOf commit


-- | この方式で署名するときの、署名の対象。
messageOf :: Text -> CommitId -> SignedMessage
messageOf scheme identity =
    messageFor "eyrie/commit-signature/1" scheme (digestName identity) (commitIdBytes identity)


-- | 本文に書いた全員の署名を、'signersIn' の順に付ける。統合だけは、署名を持たない（FR-EYR-029、134）。
close :: [Signature] -> Prepared -> Maybe (Commit Unverified)
close signatures (Prepared commit)
    | isSignedBy (identityOf commit) signatures (bodyOf commit) =
        Just commit {signaturesOf = signatures}
    | otherwise = Nothing


isSignedBy :: CommitId -> [Signature] -> Body r -> Bool
isSignedBy identity signatures body = length signatures == length (signersIn identity body)


-- | 封をしたコミットの、大きさの上限。運び手の上限（16 MiB）から、包む分を引いた大きさ。
largest :: Int
largest = 16 * 1024 * 1024 - 1024


sealCommit :: RecordKey -> Nonce -> Commit standing -> Either Unwritable ByteString
sealCommit key nonce commit = do
    let
        body = bodyOf commit
        closing =
            object
                [ ("signatures", List (signatureDocument <$> signaturesOf commit))
                , ("values", List (maybe Null kept . contents <$> toList body))
                ]
        kept (salt, value) = List [Written (toHex (saltBytes salt)), value]
        content = contentOf (bodyBytes commit) (renderPlain closing)
    sealed <-
        maybe
            (Left CipherRefused)
            Right
            (sealEnvelope ForCommit key (bodyRecord body) (bodyName body) nonce content)
    if BS.length sealed > largest then Left (TooLarge (BS.length sealed) largest) else Right sealed


openCommit
    :: Methods -> RecordKey -> RecordName -> ByteString -> Either Unreadable (Commit Unverified)
openCommit methods key inRecord envelope = do
    (name, content) <- openEnvelope ForCommit key inRecord envelope
    (bytes, closing) <- readContent content
    (identity, body) <- readIdentified methods bytes
    unless (bodyName body == name && bodyRecord body == inRecord) (Left (Broken NameDiffers))
    (signatures, values) <-
        readPlain closing
            >>= record ((,) <$> field "signatures" (aList aSignature) <*> field "values" (aList (orNull aValue)))
    unless (isSignedBy identity signatures body) misshapen
    valued <- match values body
    pure (Commit identity bytes valued signatures)
    where
        aValue = \case
            List [salt, value] -> (,value) <$> bytesOf mkSalt salt
            _ -> misshapen


-- | 本文に現れる順に、値を当てる。数が合い、中身があるものはハッシュが一致しなければならない。
match :: [Maybe (Salt, Plain)] -> Body Commitment -> Either Unreadable (Body Value)
match values body = do
    (valued, unused) <- runStateT (traverse next body) values
    if null unused then Right valued else differ
    where
        differ = Left (Broken ValuesDiffer)
        next expected = StateT \case
            [] -> differ
            value : rest
                | maybe True ((== expected) . uncurry commitmentTo) value -> Right (Value expected value, rest)
                | otherwise -> differ


data Rejection
    = BadSignature
    | -- | 署名の方式を知らない。拒否せず、検査できるようになるまで保留する
      CannotCheck Text
    | -- | 親から作り直した統合と違う
      NotThatMerge
    deriving stock (Eq, Show)


-- | 署名を、または統合なら親から決まる名前を、確かめる。
verify
    :: RootSecret
    -> (Principal -> SignedMessage -> Signature -> Checked)
    -> Commit Unverified
    -> Either Rejection (Commit Verified)
verify secret check commit =
    Commit (identityOf commit) (bodyBytes commit) (bodyOf commit) (signaturesOf commit)
        <$ checkClaim secret check (claimOf commit)


{- | 確かめるのに要る欄だけ。本文を手放した後でも、確かめられる。

署名は 'ShortByteString' で持つ。'ByteString' の中身は動かせない領域にあり、小さくても、周りの領域ごと引き留める。
-}
data Claim
    = MergeClaim !RecordName !Name !Several
    | SignedClaim !CommitId ![Signing]


data Signing = Signing !Principal !Text !ShortByteString


claimOf :: Commit standing -> Claim
claimOf commit = case bodyContent body of
    MergeBody parents -> MergeClaim (bodyRecord body) (bodyName body) parents
    _ -> SignedClaim here (held (zipWith signing (signersIn here body) (signaturesOf commit)))
    where
        here = identityOf commit
        body = bodyOf commit
        signing who signature = Signing who (signatureScheme signature) (SBS.toShort (signatureBytes signature))
        -- 先送りした要素が、封をつかまないようにする
        held signings = foldr seq signings signings


-- | 一つでも偽りなら断る。偽りがなく、方式を知らないものがあれば、待つ。
checkClaim
    :: RootSecret -> (Principal -> SignedMessage -> Signature -> Checked) -> Claim -> Either Rejection ()
checkClaim secret check = \case
    MergeClaim inRecord name parents ->
        unless (bodyName (mergeOf secret inRecord parents) == name) (Left NotThatMerge)
    SignedClaim identity signings -> do
        let
            results =
                [ (scheme, check who (messageOf scheme identity) (Signature scheme (SBS.fromShort bytes)))
                | Signing who scheme bytes <- signings
                ]
        unless (notElem Forged (snd <$> results) && not (null results)) (Left BadSignature)
        for_ results \(scheme, result) -> unless (result == Genuine) (Left (CannotCheck scheme))


-- | 番号で指した値を、ソルトごと除く。本文は変えないので、ダイジェストも署名も変わらない（FR-EYR-031）。
withoutValues :: Set Int -> Commit standing -> Commit standing
withoutValues erased commit = commit {bodyOf = fst (runState (traverse next (bodyOf commit)) 0)}
    where
        next value = state \n -> (if Set.member n erased then value {contents = Nothing} else value, n + 1)


-- | 中身の足りない値を、同じコミットの別の写しから補う。違うコミットなら、何もしない。
filledFrom :: Commit other -> Commit standing -> Commit standing
filledFrom other commit
    | identityOf other /= identityOf commit = commit
    | otherwise =
        commit {bodyOf = fst (runState (traverse next (bodyOf commit)) (toList (bodyOf other)))}
    where
        next value = state \case
            another : rest -> (value {contents = contents value <|> contents another}, rest)
            [] -> (value, [])
