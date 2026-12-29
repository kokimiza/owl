{- | 記録に要る本人確認（設計書 6.25.5）。

どの操作に承認が要るかは、確定する記録（イベントと親子関係）だけから決める。自分の端末で確定するときも、受け取った Tx を
確かめるときも同じ規則を使い、片方だけが通すことのないようにする。
-}
module Domain.Book.Authorization
    ( operationsIn
    , operationsOf
    , authorizeRecord
    , authorizeOwnRecord
    , isApprovalRequired
    )
where

import Control.Monad (unless, when)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, traverse_)

import Domain.Actor.Approval
import Domain.Actor.Registry hiding (Actor)
import Domain.Book.Transaction (TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..))
import Domain.Reporting (ReportEvent (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Epoch (Epoch)


-- | 記録に含まれる、承認を求める操作。
operationsIn :: Foldable f => TxLink -> f DomainEvent -> [Operation]
operationsIn link events =
    nubOrd
        ( resolution
            <> [ operation
               | operation <- foldMap operationsOf events
               , -- 復旧と同じ記録の鍵の更新は、復旧の鍵が認める。失ったパスキーの承認は求めない
               operation /= DataKeyRotation || not recovering
               ]
        )
    where
        resolution = case link of
            Resolves {} -> [BranchResolution]
            _ -> []
        recovering = any isRecovery events
        isRecovery = \case
            MembershipEvent OwnerRecovered {} -> True
            _ -> False


-- | 一つのイベントに要る、承認を求める操作。
operationsOf :: DomainEvent -> [Operation]
operationsOf = \case
    MembershipEvent event -> case event of
        PeerInvited {} -> [PeerAdministration]
        PeerAdded {} -> [PeerAdministration]
        PeerRoleChanged {} -> [PeerAdministration]
        PeerRevoked {} -> [PeerAdministration]
        DataKeyRotated _ -> [DataKeyRotation]
        _ -> []
    ClosingEvent _ -> [PeriodClosing]
    PolicyEvent _ -> [AccountingPolicyChange]
    ReportEvent event -> case event of
        ReportFinalized _ -> []
        ReportApproved _ _ -> [ReportDelivery]
        ReportIssued _ _ -> [ReportDelivery]
    TaxpayerEvent _ -> [TaxpayerProfiling]
    RedactionEvent _ -> [Redaction]
    _ -> []


-- | 記録に含まれる操作がすべて許されているか。
authorizeRecord
    :: Foldable f
    => ActorRegistry -> Epoch -> TxLink -> f DomainEvent -> Maybe ApprovedBy -> Either [ActorError] ()
authorizeRecord registry epoch link events approval =
    for_ (operationsIn link events) \operation -> authorizeOperation registry epoch operation approval


-- | 組織の方針が承認を必須とし、その記録に承認を求める操作が含まれるか。
isApprovalRequired :: Foldable f => ActorRegistry -> Epoch -> TxLink -> f DomainEvent -> Bool
isApprovalRequired registry epoch link events =
    policyAt epoch registry == ApprovalRequired && not (null (operationsIn link events))


{- | この端末で確定する記録の権限（6.25.5）。

@draft@ は、承認を求める前の確認。まだ承認がないことだけを見逃し、役割の足りない利用者は、確認を求める前に断る。
確定では検証済みの承認がなければ拒否する。本人確認ができないときに承認なしの確定へ切り替えない（AU5）。
-}
authorizeOwnRecord
    :: Foldable f
    => Bool
    -> ActorRegistry
    -> Epoch
    -> Actor
    -> TxLink
    -> f DomainEvent
    -> Maybe ApprovedBy
    -> Either [ActorError] ()
authorizeOwnRecord draft registry epoch actor link events approval
    | draft = for_ (operationsIn link events) \operation ->
        case authorizeOperation registry epoch operation approval of
            Left [ApprovalMissing] | not (null approval) -> Right ()
            result -> result
    | otherwise = do
        traverse_ isUsable approval
        authorizeRecord registry epoch link events approval
        when (isApprovalRequired registry epoch link events) $
            unless isApprover (Left [ApprovalMissing])
    where
        isUsable by
            | not (approvedIsVerified by) = Left [ApprovalMissing]
            | approvedEpoch by /= epoch = Left [ApprovalInvalid OtherEpoch]
            | otherwise = Right ()
        -- 主体は承認した利用者でなければならない（方針が求めるとき）
        isApprover = case (actor, approval) of
            (User (Approved claimed _), Just by) -> claimed == approvedActor by
            _ -> False
