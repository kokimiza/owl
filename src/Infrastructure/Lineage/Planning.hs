{- | 記録を書く前に、使う権限と、付ける操作と、要る署名を決める（packages/eyrie/docs/design/08-owl.md 8.11）。

受け取った記録を確かめる規則から求めるので、書いたものが、ほかの端末で断られることはない。
-}
module Infrastructure.Lineage.Planning
    ( Fresh (..)
    , noneFresh
    , Planned (..)
    , Unplanned (..)
    , plannedFounding
    , planned
    , draftOf
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Clock (UTCTime)
import Eyrie hiding (Judged, Refusal, Rule (..), Signed (..), Standpoint (..))

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified
import Eyrie.Definition qualified as Definition

import Domain.Authority (Change (..), Permission, Standing (..), permissionsOf)
import Domain.Authority.Carried (Basis (..), Carried (..), Demand (..))
import Domain.Authority.Key
import Domain.Authority.Recorded (requiredOf)
import Domain.Authority.Speaker (Speaker)
import Domain.Book.Step (Backing (..), Refusal (..), Standpoint (..))
import Domain.Book.Step.Claiming
import Domain.Book.Step.Directory (Directory)
import Domain.Event (DomainEvent)
import Domain.Membership (OrganizationRootKey)
import Infrastructure.Codec.Remark
import Infrastructure.Lineage.Application (standpointOf)
import Infrastructure.Lineage.Spoken

import Domain.Authority qualified as Owl


-- | この記録のために作っておいた鍵。要らなければ使わない。
data Fresh = Fresh {
    freshRecordKey :: Maybe KeyName
    , freshRecovery :: Maybe OrganizationRootKey
    }
    deriving stock (Eq, Show)


noneFresh :: Fresh
noneFresh = Fresh Nothing Nothing


-- | 書くと決めた中身。
data Planned = Planned {
    remarked :: Remark
    , operations :: [Carried Who]
    , events :: NonEmpty DomainEvent
    , cosigners :: Map Enrollee VerifyingKey
    -- ^ 著者のほかに署名する主体と、その公開鍵
    }
    deriving stock (Eq, Show)


data Unplanned
    = -- | 新しい記録の鍵が要るのに、作っていない
      NeedsRecordKey
    | -- | 次の復旧の鍵が要るのに、作っていない
      NeedsRecoveryKey
    | NotEntitled Refusal
    | -- | 署名の要る主体の鍵が、手元にない
      SignerMissing VerifyingKey
    | InvalidDraft Definition.DraftError
    | Unspeakable String
    deriving stock (Eq, Show)


{- | 最初の記録。著者は、この記録で登録する端末で、操作の先頭にある。

最初の記録より前に登録した主体はないので、使った権限は書かず、連名もない。
-}
plannedFounding :: Fresh -> Speaker -> UTCTime -> NonEmpty DomainEvent -> Either Unplanned Planned
plannedFounding fresh' who now said' = do
    demands <- first (NotEntitled . NotInForce) (requiredOf nobody (NE.toList said'))
    carrying <- traverse (fulfilled fresh') demands
    pure (Planned (Remark who now Map.empty) carrying said' Map.empty)
    where
        nobody =
            Basis {
                standing = Standing Map.empty Map.empty
                , lingering = Map.empty
                , used = Map.empty
                , writer = Nothing
                , verifiers = Map.empty
                , holders = Map.empty
                , issuers = Map.empty
                }


{- | 続けて書く記録。@at@ は、親の位置で見た権限の状態。

使う権限は、足りる組のうち最も少ないものを選ぶ。付ける操作は、使った権限によって変わるので、組ごとに求める。
-}
planned
    :: Eyrie.Standpoint Grant
    -> Directory CommitId
    -> Fresh
    -> Speaker
    -> UTCTime
    -> NonEmpty DomainEvent
    -> Claim Who
    -> Either Unplanned Planned
planned at directory fresh' who now said' claim = do
    -- 足りない鍵があると、どの組でも操作が揃わず、断られた理由が分からなくなる
    _ <- carriedWith (certain claim)
    chosen' <-
        first
            NotEntitled
            (leastUses (\some -> viewed some (either (const []) id (carriedWith some))) listed directory claim)
    carrying <- carriedWith chosen'
    pure (Planned (remark chosen') carrying said' (signing (author claim) chosen' carrying))
    where
        listed = NE.toList said'
        remark = Remark who now
        viewed some = standpointOf at (principalOf (author claim)) (remark some)
        basisWith some = basis (backing (viewed some []))
        carriedWith some =
            first (NotEntitled . NotInForce) (requiredOf (basisWith some) listed)
                >>= traverse (fulfilled fresh')
        signing self' some carrying =
            -- 権限を使わず、頼っていることだけを示す主体（サインインを始めたパスキーなど）は連名しない
            Map.mapKeys
                (Enrolled . principalOf)
                ( Map.restrictKeys
                    keys
                    (Set.delete self' (Map.keysSet (Map.filter (not . Set.null) some)))
                )
                <> Map.fromList
                    [ (EnrolledHere n, key)
                    | (n, Carried (Enrolling _ _ Owl.SignsFromEnrolment) (Just key)) <- zip [0 ..] carrying
                    ]
            where
                keys = verifiers (basisWith some)


fulfilled :: Fresh -> Demand Who -> Either Unplanned (Carried Who)
fulfilled fresh' = \case
    Exactly carried -> Right carried
    NewSuccessor -> case freshRecovery fresh' of
        Just key -> Right (Carried (EnrollingSuccessor recovering) (Just (RecoveryVerifier key)))
        Nothing -> Left NeedsRecoveryKey
    NewKeyTo everyone -> case freshRecordKey fresh' >>= mkRecordKeyName . keyNameBytes of
        Just name -> Right (Carried (HandingKey name everyone) Nothing)
        Nothing -> Left NeedsRecordKey
    where
        recovering :: Set Permission
        recovering = permissionsOf Owl.RecoveryKey


{- | 署名する者をそろえ、eyrie に渡す形にする。操作、イベント、抹消の宣言の順に並べる。

抹消の宣言は、帳簿のイベントが挙げた値と、ちょうど同じでなければならない。違えば、読んだ側が断る。
-}
draftOf :: (VerifyingKey -> Maybe Signer) -> [ValueRef] -> Planned -> Either Unplanned Draft
draftOf signerOf erased plan = do
    carrying <- spoken' (map Carrying (operations plan))
    stated <- spoken' (NE.toList (Stated <$> events plan))
    ending <- spoken' (foldMap (pure . Erasing) (NE.nonEmpty erased))
    aside' <- first Unspeakable (toRemark (remarked plan))
    besides' <-
        traverse (\key -> maybe (Left (SignerMissing key)) Right (signerOf key)) (cosigners plan)
    everything <-
        maybe (Left (Unspeakable "書くものがない")) Right (NE.nonEmpty (carrying <> stated <> ending))
    foldM addSigner (Definition.draft everything aside') (Map.toList besides')
    where
        addSigner proposed (who, signer) = first InvalidDraft (Definition.cosign who signer proposed)
        spoken' = first Unspeakable . traverse toSpoken
