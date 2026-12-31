{- | どの先端の上に書くか（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

先端が一つなら、その上に書く。二つ以上でも合うなら、先に合わせる。合わないときや、合わせるための鍵がないときは、この端末の
系列の先に書く。
-}
module Infrastructure.Lineage.Line (Line (..), lineFor, ownLine) where

import Control.Monad.Except (ExceptT (..), throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified
import Eyrie.Access qualified as Access

import Domain.Authority (Subject (..), subjectOf)
import Domain.Book.Step (Judged (..))
import Domain.Book.Step.Claiming (Claim (..))
import Domain.Book.Step.Directory (Directory)
import Domain.Book.Step.Renewal (renewalFor)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)
import Infrastructure.Lineage.Application (Objection)
import Infrastructure.Lineage.Spoken
import Infrastructure.Lineage.Trouble


-- | 書く先端と、そこから見た名簿と権限。名簿には、その先端が知らない記録も入っていることがある。
data Line s = Line {
    onRecord :: BookRecord s
    , onto :: CommitRef s
    , listing :: Directory CommitId
    , holding :: Authority Grant
    , merging :: [Warning]
    -- ^ 先端を合わせたときの、保存の注意
    }


{- | 書く先端を決める。合わせるための鍵がないときは、鍵を作り直す記録だけを、合わせずに書かせる。

合わない先端を抱えたまま書いてよいのは、ふつうの記帳などに限る。それは、呼び出し側が判断する。
-}
lineFor
    :: PeerId
    -> NonEmpty DomainEvent
    -> (Authority Grant -> ExceptT Trouble IO (Claim Who))
    -> BookRecord s
    -> ExceptT Trouble IO (Line s)
lineFor peer events claiming r = case (reading (calculated r), Set.toList (position r)) of
    (Agreed _ state, [only]) -> lineOn r (judgedDirectory state) only
    (Agreed _ state, _) -> do
        lines' <- traverse (lineOn r (judgedDirectory state)) =<< ownFirst peer r
        first' <- maybe (throwError InConflict) pure (listToMaybe lines')
        self <- claiming (holding first')
        liftIO (mergeHeads r (principalOf (author self))) >>= \case
            Right merged -> completed merged \ws next -> do
                line <- lineFor peer events claiming next
                pure line {merging = ws <> merging line}
            Left NoSafeKey
                -- 復旧は全員を失効させて新しい鍵を作るので、合わせられなくても一方の先に書ける。
                -- 残す系列は、後で解決で選ぶ
                | any isRecovery events -> pure first'
                | otherwise -> case listToMaybe (mapMaybe (renewing lines') lines') of
                    Just (line, needed)
                        | needed == events -> pure line
                        | otherwise -> throwError (NeedsNewKey needed)
                    Nothing -> throwError (NotRecorded NoSafeKey)
            Left failure -> throwError (NotRecorded failure)
    (Conflicted conflict, _) -> do
        (top, state) <- ownLine peer r conflict
        lineOn r (judgedDirectory state) top


-- | 合わない先端のうち、この端末の系列の先と、そこまでの状態。
ownLine
    :: PeerId
    -> BookRecord s
    -> Conflict (Judged CommitId) Objection
    -> ExceptT Trouble IO (CommitRef s, Judged CommitId)
ownLine peer r conflict = do
    tops <- ownFirst peer r
    maybe (throwError InConflict) pure $
        listToMaybe
            [(top, state) | top <- tops, Just state <- [Map.lookup (refersTo top) (branches conflict)]]


lineOn :: BookRecord s -> Directory CommitId -> CommitRef s -> ExceptT Trouble IO (Line s)
lineOn r directory top =
    maybe
        (throwError InConflict)
        (\now -> pure (Line r top directory now []))
        (Access.authorityAt r top)


{- | 使える鍵を作り直す記録を、この先端に書けるなら、その中身。ほかの系列で使い終えた復旧の鍵は、止められないので、その系列の
側に書く。
-}
renewing :: [Line s] -> Line s -> Maybe (Line s, NonEmpty DomainEvent)
renewing everyLine line
    | or [True | Just RecoveryKey <- ended] = Nothing
    | otherwise =
        (line,)
            <$> renewalFor
                (precedes (onRecord line) (onto line))
                (listing line)
                (Set.fromList [d | Just (Device d _) <- ended])
    where
        ended =
            [ subjectOf (permitted granted)
            | (p, granted) <- Map.toList (activePrincipals (holding line))
            , any (hasEnded p . holding) everyLine
            ]
        hasEnded p there = Map.member p (everyEnrolment there) && Map.notMember p (activePrincipals there)


-- | 先端を、この端末の記録を多く含む順に。同じなら、名前の小さい順に。
ownFirst :: PeerId -> BookRecord s -> ExceptT Trouble IO [CommitRef s]
ownFirst peer r = map fst . sortOn (\(top, count) -> (Down count, refersTo top)) <$> traverse counted tops
    where
        tops = Set.toList (position r)
        counted top = (top,) <$> withExceptT NotRead (ExceptT (foldCommits r (apart top) (\n _ -> n + 1) (0 :: Int)))
        -- ほかの先端にもある記録は、どの先端でも同じ数なので、数えない
        apart top =
            matching (any ((`Set.member` own) . Eyrie.author) . signedBy . lineage) $
                excluding (Set.delete top (position r)) (rangeFrom (Set.singleton top))
        own =
            Set.fromList
                [ p
                | Just now <- map (Access.authorityAt r) tops
                , (p, enrolment) <- Map.toList (everyEnrolment now)
                , Just (Device d _) <- [subjectOf (permitted (grants enrolment))]
                , d == peer
                ]


isRecovery :: DomainEvent -> Bool
isRecovery = \case
    MembershipEvent OwnerRecovered {} -> True
    _ -> False
