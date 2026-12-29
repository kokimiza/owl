{- | 位置の証言（設計書 5.6、FR-EYR-126、127）。

証言は確定の条件ではない。書けなくても、書く前に止まっても、履歴より遅れるだけである。
-}
module Eyrie.Testify
    ( attest
    , AttestFailure (..)
    , hear
    , heardSoFar
    , Finding (..)
    , WitnessFailure (..)
    , compareWith
    , Progressed (..)
    , sharedKey
    , everKept
    , testifiedBy
    , WitnessSummary (..)
    , heardWitnesses
    )
where

import Control.Monad (join, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList, traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Set (Set)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Aside (placeFor)
import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Envelopes
import Eyrie.Failure
import Eyrie.Format.Discards
import Eyrie.Format.Envelope
import Eyrie.Format.Signature
import Eyrie.Format.Witness
import Eyrie.History
import Eyrie.Name
import Eyrie.Offer
import Eyrie.Record
import Eyrie.Store

import Eyrie.Judge qualified as Judge


-- | 署名を確かめた証言。
data Heard = Heard {
    saidBy :: Principal
    , witness :: Witness
    , asSealed :: ByteString
    }


data Finding
    = -- | 自分が署名した証言の先端が、手元にない。手元の履歴が古い写しに戻っている。証言の番号
      RolledBack Int
    | -- | 同じ著者が、同じ番号で違う証言をした。鍵が複製されたか、巻き戻した後に使われた。両方を残す
      Contradicts Principal Int
    | -- | 前に受け入れたものより古い。受け入れない
      Outdated Principal Int
    deriving stock (Eq, Ord, Show)


data WitnessFailure
    = WitnessUnread StoreFailure
    | WitnessLocked KeyFailure
    deriving stock (Eq, Show)


type Testifying = ExceptT WitnessFailure IO


-- | 開けて、署名が正しいものだけ。著者の登録がまだ届いていなければ、使わない。もう一度受け取れる。
checked
    :: Record s permission event state violation -> KeyRing -> ByteString -> Testifying (Maybe Heard)
checked r ring bytes = case readHeader bytes of
    Left _ -> pure Nothing
    Right header -> do
        key <- withExceptT WitnessLocked (ExceptT (unlocking ring (label r) (headerKey header)))
        pure do
            opened <- key
            (one, signature) <-
                either (const Nothing) Just (openWitness (computable ring) (secret r) opened (label r) bytes)
            let
                ((enrolling, _), event) = witnessAuthor one
                who = Principal enrolling event
            enrolment <- Map.lookup who (enrolled r)
            case checkSignature (application r) enrolment (witnessMessage (signatureScheme signature) one) signature of
                Genuine -> Just (Heard who one bytes)
                _ -> Nothing


readStored :: Record s permission event state violation -> KeyRing -> Testifying [Heard]
readStored r ring = do
    paths <- found <$> withExceptT WitnessUnread (ExceptT (list (store r) Witnesses))
    files' <- traverse (withExceptT WitnessUnread . ExceptT . fetch (store r)) (Set.toList paths)
    catMaybes <$> traverse (checked r ring) (catMaybes files')


latest :: [Heard] -> Map Principal Heard
latest = foldl' (\m h -> Map.insertWith newer (saidBy h) h m) Map.empty
    where
        newer a b = if witnessNumber (witness a) > witnessNumber (witness b) then a else b


-- | 手元にある、著者ごとの証言。矛盾の証拠も含む。ほかの端末に渡す。
heardSoFar :: Record s permission event state violation -> IO (Either WitnessFailure [ByteString])
heardSoFar r = runExceptT do
    ring <- lift (ringOf r)
    map asSealed <$> readStored r ring


{- | 届いた証言を、確かめて受け入れる。自分の証言は、取り込む前に知っていたもの @before@ と比べる。取り込んだ後では、足りないものが
そろって、巻き戻ったことに気付けない。
-}
hear
    :: Record s permission event state violation
    -> Maybe Principal
    -> Set CommitId
    -> [ByteString]
    -> IO (Either WitnessFailure [Finding])
hear r me before arriving
    | null arriving = pure (Right [])
    | otherwise = runExceptT do
        ring <- lift (ringOf r)
        came <- catMaybes <$> traverse (checked r ring) arriving
        ExceptT . fmap (either (Left . WitnessUnread) id) . exclusively (store r) $ \w -> runExceptT do
            before' <- readStored r ring
            fst <$> foldl' (accepting w) (pure ([], before')) came
    where
        accepting w earlier h = do
            (findings, there) <- earlier
            let
                number = witnessNumber (witness h)
                same = [o | o <- there, saidBy o == saidBy h, witnessNumber (witness o) == number]
                newest = witnessNumber . witness <$> Map.lookup (saidBy h) (latest there)
                contradicted = Contradicts (saidBy h) number
                behind = [RolledBack number | Just (saidBy h) == me, not (isPast before (witness h))]
            (new, kept') <- case same of
                _ | any ((== witnessDigest (witness h)) . witnessDigest . witness) same -> pure ([], there)
                [other] | not (proven h there) -> do
                    -- 新しい証言に置き換わっても残るよう、前の方も証拠として置く。鍵を持つ者は矛盾をいくらでも
                    -- 作れるので、証拠は著者ごとに一組だけ残す
                    traverse_ (putEvidence w . asSealed) [other, h]
                    pure ([contradicted], h : there)
                _ : _ -> pure ([contradicted], there)
                []
                    | any (> number) newest -> pure ([Outdated (saidBy h) number], there)
                    | otherwise -> ([], h : there) <$ putLatest w (asSealed h)
            pure (findings <> behind <> new, kept')
        proven h there = Map.size numbers < length numbered
            where
                numbered = [witnessNumber (witness o) | o <- there, saidBy o == saidBy h]
                numbers = Map.fromList [(n, ()) | n <- numbered]
        putEvidence w bytes =
            for_ (placeFor WitnessFile bytes) \path -> withExceptT WitnessUnread (ExceptT (createNew w path bytes))


putLatest :: Writer -> ByteString -> Testifying ()
putLatest w bytes =
    for_ (readHeader bytes) \header ->
        withExceptT WitnessUnread (ExceptT (replace w (WitnessFile (headerName header)) bytes))


isPast :: Set CommitId -> Witness -> Bool
isPast seen one = Map.keysSet (witnessHeads one) `Set.isSubsetOf` seen


-- | 持っているものと、持っていたが上限を超えて捨てたもの。これにないものを自分が証言していれば、巻き戻っている。
everKept :: Record s permission event state violation -> Set CommitId
everKept r = Set.unions [Map.keysSet (everyKept r), Map.keysSet (listed (discards r)), testified (discards r)]


-- | 手元にある証言の要約。同期の様子を示すためのもので、証言そのものではない。
data WitnessSummary = WitnessSummary {
    testifiedHeads :: Set CommitId
    , testifiedCount :: Int
    , testifiedNumber :: Int
    }
    deriving stock (Eq, Show)


{- | 著者ごとに、手元にある最新の証言の要約。署名を確かめたものだけを返す。
古い証言は 'hear' が受け入れないので、ここにあるのは受け入れた最新のものである。
-}
heardWitnesses
    :: Record s permission event state violation
    -> IO (Either WitnessFailure (Map Principal WitnessSummary))
heardWitnesses r = runExceptT do
    ring <- lift (ringOf r)
    heard <- readStored r ring
    pure
        ( fmap
            ( \h ->
                WitnessSummary
                    (Map.keysSet (witnessHeads (witness h)))
                    (witnessCount (witness h))
                    (witnessNumber (witness h))
            )
            (latest heard)
        )


-- | その主体の、手元にある最新の証言が指す先端。
testifiedBy
    :: Record s permission event state violation -> KeyRing -> Principal -> Testifying (Set CommitId)
testifiedBy r ring who = foldMap (Map.keysSet . witnessHeads . witness) . Map.lookup who . latest <$> readStored r ring


data AttestFailure
    = -- | 自分の証言の先端が、手元にない。履歴が巻き戻っているので、受け取り直すまで証言しない
      Behind Int
    | -- | 登録された主体ではない
      NotEnrolled
    | -- | 使ってよい鍵を持っていない
      NoKeyToShare
    | AttestUnread WitnessFailure
    | AttestUnsigned KeyFailure
    | AttestUnsealed Unwritable
    deriving stock (Eq, Show)


{- | 自分の履歴がここまで進んだと証言する。番号は、手元の証言と、渡された控えの、どれよりも大きくする。前の証言から何も
進んでいなければ、前のものを返す。返したものは、記録の外に控えられる（FR-EYR-036）。
-}
attest
    :: Ord permission
    => Record s permission event state violation
    -> Principal
    -> Signer
    -> [ByteString]
    -> IO (Either AttestFailure ByteString)
attest r who signer outside = runExceptT do
    ring <- lift (ringOf r)
    stored' <- withExceptT AttestUnread (readStored r ring)
    controls <- withExceptT AttestUnread (catMaybes <$> traverse (checked r ring) outside)
    author' <-
        maybe
            (throwE NotEnrolled)
            (\k -> pure ((enrolledIn who, named k), enrolledAt who))
            (Map.lookup (enrolledIn who) (kept r))
    let
        previous = Map.lookup who (latest (stored' <> controls))
        now = Map.map named (Map.restrictKeys (everyKept r) (tipsOf r))
    case previous of
        Just h
            | not (isPast (everKept r) (witness h)) ->
                throwE (Behind (witnessNumber (witness h)))
            | witnessHeads (witness h) == now -> pure (asSealed h)
        _ -> do
            let
                one =
                    Witness {
                        witnessRecord = label r
                        , witnessAuthor = author'
                        , witnessNumber = maybe 1 ((+ 1) . witnessNumber . witness) previous
                        , witnessPrevious = witnessDigest . witness <$> previous
                        , witnessHeads = now
                        , witnessCount = Map.size (everyKept r)
                        }
            key <-
                withExceptT (AttestUnread . WitnessLocked) (sharedKey r ring who)
                    >>= maybe (throwE NoKeyToShare) pure
            signature <- withExceptT AttestUnsigned (ExceptT (sign signer (witnessMessage (scheme signer) one)))
            nonce <- lift (fresh 24 mkNonce)
            bytes <-
                except
                    ( first
                        AttestUnsealed
                        ( sealWitness
                            (methods (digests (application r)))
                            (secret r)
                            key
                            nonce
                            one
                            (Signature (scheme signer) signature)
                        )
                    )
            verified <- withExceptT AttestUnread (checked r ring bytes)
            when (null verified) (throwE NotEnrolled)
            withExceptT AttestUnread do
                ExceptT
                    (either (Left . WitnessUnread) id <$> exclusively (store r) (\w -> runExceptT (putLatest w bytes)))
            pure bytes


tipsOf :: Record s permission event state violation -> Set CommitId
tipsOf r = Set.fromList (foldMap (toList . idOf whole) (IntSet.toList (tips whole)))
    where
        whole = wholeHistory r


-- | 記録の外の控えと比べた結果（FR-EYR-036）。
data Progressed
    = SameAsControl
    | PastControl
    | -- | 巻き戻しの疑い
      BeforeControl
    | -- | 控えがないか、読めない。一致したことにはしない
      Unconfirmed
    deriving stock (Eq, Show)


compareWith
    :: Record s permission event state violation
    -> Principal
    -> Maybe ByteString
    -> IO (Either WitnessFailure Progressed)
compareWith r who control = runExceptT do
    ring <- lift (ringOf r)
    read' <- traverse (checked r ring) control
    pure case join read' of
        Just h | saidBy h == who -> progressed (witness h)
        _ -> Unconfirmed
    where
        progressed one
            | not (isPast (everKept r) one) = BeforeControl
            | Map.keysSet (witnessHeads one) == tipsOf r = SameAsControl
            | otherwise = PastControl


{- | 要約と証言に封をする鍵。どの先端から見ても使ってよいものを先に選ぶ。失効した端末が知る鍵を、使える鍵がほかにあるのに
使わないためである。
-}
sharedKey
    :: Ord permission
    => Record s permission event state violation
    -> KeyRing
    -> Principal
    -> ExceptT KeyFailure IO (Maybe RecordKey)
sharedKey r ring who = go (Set.toList everywhere <> Set.toList (Set.difference somewhere everywhere))
    where
        each = [Judge.safeKeys who h (calculated r) | h <- Set.toList (heads r)]
        somewhere = Set.unions each
        everywhere = Set.filter (\k -> all (Set.member k) each) somewhere
        go = \case
            [] -> pure Nothing
            name : rest -> ExceptT (unlocking ring (label r) name) >>= maybe (go rest) (pure . Just)
