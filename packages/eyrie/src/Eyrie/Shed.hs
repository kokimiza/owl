{- | 失効した端末などのコミットに、容量の上限を設ける（FR-EYR-123、設計書 5.8）。

捨てるのは、採用されておらず、ほかの採否にも使われないものだけなので、状態は変わらない。後で裏書きが届けば、受け取り直せる。
-}
module Eyrie.Shed
    ( shed
    , suggestedAllowance
    , ShedFailure (..)
    , discarded
    , Tally (..)
    , closedTo
    , unwantedBy
    )
where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Format.Discards
import Eyrie.History
import Eyrie.Name
import Eyrie.Offer
import Eyrie.Open
import Eyrie.Record
import Eyrie.Settle
import Eyrie.Store
import Eyrie.Sweep
import Eyrie.Testify

import Eyrie.Judge qualified as Judge


data ShedFailure
    = -- | 開いた後に、ほかの書き手が進めた。何も捨てていない
      ShedOvertaken
    | -- | 使えないコミットがある。直すまで捨てない
      ShedUnsound
    | -- | 一覧に封をする鍵がない。名前を残せないので、何も捨てない
      ShedNoKey
    | ShedLocked KeyFailure
    | -- | 開き直せば、途中からでも続きが済む
      ShedFailed StoreFailure
    | ShedNotReopened OpenFailure
    deriving stock (Eq, Show)


{- | 上限（バイト）を超えた分を捨てる。ほかの端末とのやり取りが終わった後に呼ぶ。途中で呼ぶと、裏書きと一緒に届くはずの長い履歴を、
裏書きが届く前に捨ててしまう。

上限を大きくして、前に捨てた分も収まるようになれば、一覧を空にして、もう一度受け取れるようにする。
-}
shed
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Principal
    -> Int
    -> IO (Either ShedFailure (Done (Record s permission event state violation)))
shed r me allowance
    | not (null (unusable r)) = pure (Left ShedUnsound)
    | Map.null (absent r) && upperBound <= allowance = pure (Right (Done r []))
    | otherwise = runExceptT do
        ring <- lift (ringOf r)
        sizes <- measured ring
        mine <- withExceptT unheard (testifiedBy r ring me)
        let
            sizeOf i = Map.findWithDefault 0 i sizes
            going = Set.difference (Judge.overflow sizeOf allowance (calculated r)) (relied r)
            used = sum (sizeOf <$> Set.toList loose)
            fits = used + sum (bodySize <$> absent r) <= allowance
            next
                | not (Set.null going) = Just (remembering sizeOf (Set.intersection mine going) going)
                | not (Map.null (absent r)) && fits = Just noDiscards {testified = testifiedAway}
                | otherwise = Nothing
        case next of
            Nothing -> pure (Done r [])
            Just remembered -> do
                key <- withExceptT ShedLocked (sharedKey r ring me) >>= maybe (throwE ShedNoKey) pure
                name <- lift (fresh 16 mkName)
                nonce <- lift (fresh 24 mkNonce)
                bytes <- maybe (throwE ShedNoKey) pure (sealDiscards key (label r) name nonce remembered)
                ExceptT . fmap (either (Left . ShedFailed) id) . exclusively (store r) $ \w -> runExceptT do
                    (others, lost) <- withExceptT ShedFailed (differences r)
                    unless (Set.null others && Set.null lost) (throwE ShedOvertaken)
                    withExceptT ShedFailed do
                        ExceptT (replace w DiscardsFile bytes)
                        _ <- sweepWith r ring w (whereabouts r going)
                        pure ()
                if Set.null going
                    then pure (Done r {discards = remembered} [])
                    else
                        ExceptT (first ShedNotReopened <$> openRecordTo (openedAt r) (application r) (custody r) (store r))
    where
        loose = Judge.spare (calculated r)
        holding = whereabouts r loose
        -- ファイルの大きさの合計で足りていれば、中を量らない
        upperBound = sum (Map.intersection (files r) holding)
        measured ring = Map.unionsWith max <$> traverse (sizesIn ring) (Map.toList holding)
        sizesIn ring (path, ids) =
            withExceptT ShedFailed (ExceptT (fetch (store r) path)) >>= \case
                Nothing -> throwE ShedOvertaken
                Just bytes -> Map.fromList . concat <$> traverse (sizeIn ring ids) (fst (envelopesIn path bytes))
        sizeIn ring ids e =
            withExceptT ShedLocked (ExceptT (openOne ring (label r) e)) >>= \case
                Opened _ commit | Set.member (identityOf commit) ids -> pure [(identityOf commit, BS.length e)]
                _ -> pure []
        -- 受け取り直したものは、もう残さなくてよい
        testifiedAway = Set.difference (testified (discards r)) (Map.keysSet (everyKept r))
        unheard = \case
            WitnessUnread failure -> ShedFailed failure
            WitnessLocked failure -> ShedLocked failure
        remembering sizeOf mine going =
            let
                came =
                    Map.fromList
                        [ (i, Discard (named k) who (sizeOf i))
                        | i <- Set.toList going
                        , Just k <- [Map.lookup i (kept r)]
                        , Just who <- [Judge.attributed (calculated r) i]
                        ]
                (names, over) = Map.splitAt mostListed (Map.union (absent r) came)
            in
                Discards names (unlisted (discards r) + Map.size over) (Set.union testifiedAway mine)


-- | 推奨する上限。64 MiB（設計書 5.8）。
suggestedAllowance :: Int
suggestedAllowance = 64 * 1024 * 1024


-- | 一覧に残す名前の数。量を制限するための一覧が、際限なく大きくならないようにする。
mostListed :: Int
mostListed = 10_000


whereabouts :: Record s permission event state violation -> Set CommitId -> Map Path (Set CommitId)
whereabouts r ids =
    Map.fromListWith
        Set.union
        [ (path, Set.singleton i)
        | (i, k) <- Map.toList (Map.restrictKeys (kept r) ids)
        , path <- Map.keys (copies k)
        ]


-- | 採否をまだ決められないものの祖先。捨てると、その子孫が親を失う。
relied :: Record s permission event state violation -> Set CommitId
relied r
    | null (unread r) = Set.empty
    | otherwise =
        Set.fromList
            [ i
            | n <-
                IntSet.toList (ancestors whole [n | (f, _) <- unread r, Just n <- [numberOf whole (identity f)]])
            , Just i <- [idOf whole n]
            ]
    where
        whole = wholeHistory r


-- | 捨てたもののうち、いま持っていないもの。
absent :: Record s permission event state violation -> Map CommitId Discard
absent r = Map.withoutKeys (listed (discards r)) (Map.keysSet (everyKept r))


-- | 捨てたものの数と量。必ず利用者に示す（FR-EYR-123）。著者ごとの件数とバイト数と、一覧がいっぱいで名前を残せなかった数。
data Tally = Tally {
    letGoBy :: Map Principal (Int, Int)
    , unnamed :: Int
    }
    deriving stock (Eq, Show)


discarded :: Record s permission event state violation -> Tally
discarded r =
    Tally
        (Map.fromListWith plus [(wroteIt d, (1, bodySize d)) | d <- Map.elems (absent r)])
        (unlisted (discards r))
    where
        plus (a, b) (c, d) = (a + c, b + d)


-- | もう受け取らない著者。相手に知らせる。
closedTo :: Record s permission event state violation -> Set Principal
closedTo = Map.keysSet . letGoBy . discarded


-- | 相手がもう受け取らない著者の分。自分の判定で捨ててよいものに限るので、裏書きされたものは、相手がまだ知らなくても送る。
unwantedBy
    :: Ord permission => Record s permission event state violation -> Set Principal -> Set CommitId
unwantedBy r authors
    | Set.null authors = Set.empty
    | otherwise = Set.difference (Judge.sparedFrom authors (calculated r)) (relied r)
