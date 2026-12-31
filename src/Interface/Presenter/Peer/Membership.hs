{- | プレゼンター：端末の登録・失効・ペアリング（@owl peer@）の表示。
失効済みの端末を現役として見せない。招待コードは失敗の文面に混ぜない。
-}
module Interface.Presenter.Peer.Membership
    ( presentMembers
    , presentPeerError
    , recoveryPlan
    , presentJoined
    , presentInviteJoined
    , presentRoleChanged
    , presentRevoked
    , roleText
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Domain.Membership
    ( Member
    , MemberRole (..)
    , OrganizationId
    , PeerId
    , memberPeer
    , memberRevokedAt
    , memberRole
    )
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), displayId)
import Infrastructure.OpenBook (Failure (..), PeerError (..), RevocationReview (..))
import Interface.Catalog.Cli.Peer
import Interface.Catalog.Language (Language)
import Interface.Presenter.Actor.Manage (presentInvitations)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ActorView (InvitationProgress (AwaitingUse), InvitationView (..))


presentMembers
    :: Language -> UUID -> Maybe OrganizationId -> Epoch -> [Member] -> Outcome
presentMembers lang own _org (Epoch epoch) members =
    Outcome
        ( Notice
            Succeeded
            ( membersHeadingText lang (fromIntegral epoch)
                : map (memberLine lang own) members
            )
        )
        0


memberLine :: Language -> UUID -> Member -> Text
memberLine lang own member =
    memberLineText lang (displayId (memberPeer member)) (roleText lang (memberRole member)) state
    where
        state = case memberRevokedAt member of
            Just (Epoch epoch, _) -> memberRevokedText lang (fromIntegral epoch)
            Nothing
                | memberPeer member == Id own -> memberSelfText lang
                | otherwise -> memberActiveText lang


{- | 復旧（@owl peer recover@）を始める前に示すこと：どんなときの操作か・失効する端末・受け入れられなくなる記録・
この帳簿の最後の記録（古いバックアップから復元していないかを確かめられるように）。
-}
recoveryPlan :: Language -> UUID -> [Member] -> Maybe UTCTime -> [Text]
recoveryPlan lang own revoked newest =
    recoveryPurposeText lang
        : [recoveryNewestText lang (T.pack (iso8601Show at)) | Just at <- [newest]]
            <> ( if null revoked
                    then [recoveryRevokesNoneText lang]
                    else
                        recoveryRevokesText lang (length revoked)
                            : map (memberLine lang own) revoked <> [recoveryRefusesText lang]
               )


roleText :: Language -> MemberRole -> Text
roleText lang = \case
    Owner -> roleOwnerText lang
    Bookkeeper -> roleBookkeeperText lang
    Viewer -> roleViewerText lang


presentJoined :: Language -> Epoch -> Outcome
presentJoined lang (Epoch epoch) =
    Outcome (Notice Succeeded [joinDoneText lang (fromIntegral epoch)]) 0


presentInviteJoined :: Language -> PeerId -> Outcome
presentInviteJoined lang peer =
    Outcome (Notice Succeeded [inviteJoinedText lang (displayId peer)]) 0


presentRoleChanged :: Language -> PeerId -> Epoch -> Outcome
presentRoleChanged lang peer (Epoch epoch) =
    Outcome (Notice Succeeded [roleChangedText lang (fromIntegral epoch) (displayId peer)]) 0


presentRevoked :: Language -> PeerId -> Epoch -> [InvitationView] -> RevocationReview -> Outcome
presentRevoked lang peer (Epoch epoch) views review =
    Outcome
        ( Notice
            Succeeded
            ( revokedText lang (fromIntegral epoch) (displayId peer)
                : reviewHeadingText lang (length (reviewRecords review))
                : [ reviewRecordText lang (displayId tx) (T.pack (iso8601Show at))
                  | (tx, at) <- reviewRecords review
                  ]
                    <> [reviewDeviceText lang (T.pack (show device)) | device <- reviewDevices review]
                    <> [reviewUserText lang name | name <- reviewUsers review]
                    <> [ reviewUnadoptedText
                            lang
                            (displayId enrolled)
                            index
                            (map displayId uses)
                       | (enrolled, index, uses) <- reviewUnadopted review
                       ]
                    <> [ reviewTrustedText lang (displayId tx)
                       | Just tx <- [reviewTrusted review]
                       ]
                    <> case filter ((== AwaitingUse) . invitationViewProgress) views of
                        [] -> []
                        remaining -> reviewInvitationsText lang : noticeLines (outcomeNotice (presentInvitations lang remaining))
            )
        )
        0


presentPeerError :: Language -> PeerError -> Outcome
presentPeerError lang = \case
    PeerNoBook -> failed (noBookCopyText lang) 4
    PeerNoOrganization -> failed (noOrganizationText lang) 1
    PeerBookMismatch -> failed (bookMismatchText lang) 1
    PeerAlreadyJoined -> failed (alreadyMemberText lang) 1
    PeerFailure failure -> Outcome (presentFailure lang plainLabels failure) 1
    PeerStore store -> Outcome (presentFailure lang plainLabels (NotSaved store)) 4
    PeerPairingFailed -> failed (pairingFailedText lang) 4
    PeerInviteExpired -> failed (inviteExpiredText lang) 1
    PeerRecoveryCodeMismatch -> failed (recoveryCodeMismatchText lang) 1
    PeerKeyUnavailable -> failed (keyUnavailableText lang) 4
    PeerInviterNotMember -> failed (notMemberText lang) 1
    where
        failed message code = Outcome (Notice Failed [message]) code
