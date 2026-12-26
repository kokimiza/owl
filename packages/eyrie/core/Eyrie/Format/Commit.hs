-- | コミットを、暗号化したバイト列にする。読んで確かめる（設計書 2.2〜2.6）。
module Eyrie.Format.Commit
    ( Commit
    , Standing (..)
    , Value (..)
    , bodyOf
    , identityOf
    , bodyBytes
    , signatureOf
    , Prepared
    , prepare
    , preparedIdentity
    , preparedBody
    , messageOf
    , close
    , sealCommit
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
import Data.Foldable (toList, traverse_)
import Data.Set (Set)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit (CommitId, commitId, commitIdBytes, digestName)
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
    , signatureOf :: Maybe Signature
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
    pure (Prepared (Commit identity bytes valued Nothing))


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


-- | 署名を付ける。統合だけは、署名を持たない（FR-EYR-029）。
close :: Maybe Signature -> Prepared -> Maybe (Commit Unverified)
close signature (Prepared commit)
    | isSignable (bodyOf commit) == (signature /= Nothing) = Just commit {signatureOf = signature}
    | otherwise = Nothing


isSignable :: Body r -> Bool
isSignable body = case bodyContent body of
    MergeBody _ -> False
    _ -> True


-- | 運び手の上限（16 MiB）から、包む分を引いた大きさ。
largest :: Int
largest = 16 * 1024 * 1024 - 1024


sealCommit :: RecordKey -> Nonce -> Commit standing -> Either Unwritable ByteString
sealCommit key nonce commit = do
    let
        body = bodyOf commit
        closing =
            object
                [ ("signature", maybe Null signatureDocument (signatureOf commit))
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
    (signature, values) <-
        readPlain closing
            >>= record ((,) <$> field "signature" (orNull aSignature) <*> field "values" (aList (orNull aValue)))
    unless (isSignable body == (signature /= Nothing)) misshapen
    valued <- match values body
    pure (Commit identity bytes valued signature)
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
    -> (SignedMessage -> Signature -> Checked)
    -> Commit Unverified
    -> Either Rejection (Commit Verified)
verify secret check commit =
    Commit (identityOf commit) (bodyBytes commit) (bodyOf commit) (signatureOf commit)
        <$ checkClaim secret check (claimOf commit)


{- | 確かめるのに要る欄だけ。本文を手放した後でも、確かめられる。

署名は 'ShortByteString' で持つ。'ByteString' の中身は動かせない領域にあり、小さくても、周りの領域ごと引き留める。
-}
data Claim
    = MergeClaim !RecordName !Name !Several
    | SignedClaim !CommitId !Text !ShortByteString
    | Unsigned


claimOf :: Commit standing -> Claim
claimOf commit = case (bodyContent body, signatureOf commit) of
    (MergeBody parents, _) -> MergeClaim (bodyRecord body) (bodyName body) parents
    (_, Just signature) ->
        SignedClaim (identityOf commit) (signatureScheme signature) (SBS.toShort (signatureBytes signature))
    (_, Nothing) -> Unsigned
    where
        body = bodyOf commit


checkClaim :: RootSecret -> (SignedMessage -> Signature -> Checked) -> Claim -> Either Rejection ()
checkClaim secret check = \case
    MergeClaim inRecord name parents ->
        unless (bodyName (mergeOf secret inRecord parents) == name) (Left NotThatMerge)
    Unsigned -> Left BadSignature
    SignedClaim identity scheme bytes -> case check (messageOf scheme identity) (Signature scheme (SBS.fromShort bytes)) of
        Genuine -> Right ()
        Forged -> Left BadSignature
        UnknownScheme -> Left (CannotCheck scheme)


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
