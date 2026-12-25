{- | この端末で、誰として記録し、誰が承認するか（設計書 6.25.3・6.25.5・10.3）。

端末に残るサインインの記録は手がかりにすぎない。有効かどうかは、帳簿の登録簿と照らして決める。
-}
module Domain.Actor.Subject
    ( LocalSession (..)
    , sessionEnd
    , chooseClaim
    , withoutSession
    , approvalCandidates
    , chooseApprover
    , chooseSigner
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)

import Data.List.NonEmpty qualified as NE

import Domain.Actor.Approval
import Domain.Actor.Registry
import Domain.Shared.Epoch (Epoch)


{- | この端末のサインインの記録。帳簿のローカル状態に置き、同期しない。

秘密は含まない。セッションの有効性は登録簿（祖先の 'ActorSignedIn'）で確かめるので、
この記録だけではサインインを主張できない（'chooseClaim'）。
-}
data LocalSession = LocalSession {
    localSessionActor :: ActorId
    , localSessionId :: SessionId
    , localSessionExpiresAt :: UTCTime
    }
    deriving stock (Eq, Show)


-- | 求めた長さで始めるセッションの期限。上限（'maxSessionLength'）を超えない（AU10）。
sessionEnd :: NominalDiffTime -> UTCTime -> UTCTime
sessionEnd wanted = addUTCTime (min maxSessionLength wanted)


{- | 現在の主体の段（10.3）。サインインが有効なら 'SignedIn'、選んだ・既定の利用者が登録簿にいて有効なら
'Registered'、どちらでもなければ 'Nothing'（名乗りのまま）。
利用者を明示的に選んだときは、別の利用者のサインインを使わない。
-}
chooseClaim
    :: UTCTime
    -> Epoch
    -> PeerId
    -- ^ この端末
    -> ActorRegistry
    -> Maybe LocalSession
    -> Maybe ActorId
    -- ^ 明示的に選んだ利用者
    -> Maybe ActorId
    -- ^ 既定の利用者（端末の設定）
    -> Maybe ActorClaim
chooseClaim now epoch peer registry local chosen usual = signedIn <|> registered
    where
        signedIn = do
            found <- local
            guard (all (== localSessionActor found) chosen)
            guard (localSessionExpiresAt found > now)
            accepted (SignedIn (localSessionActor found) (localSessionId found))
        registered = (chosen <|> usual) >>= accepted . Registered
        -- 記録するときと同じ規則で確かめる。記録できない主体を、使えるように見せない
        accepted claim =
            claim <$ guard (verifyClaim registry (ClaimContext epoch peer now) claim Nothing == Right ())


{- | サインインが終わった後の主体。サインインが続いているように見せず、本人確認のない登録した利用者に戻す（AU6）。
ほかの段は変えない。
-}
withoutSession :: ActorClaim -> ActorClaim
withoutSession = \case
    SignedIn actor _ -> Registered actor
    other -> other


-- | その Epoch で承認できる利用者とパスキー。
approvalCandidates :: ActorRegistry -> Epoch -> [(ActorId, ActorCredential)]
approvalCandidates registry epoch =
    [ (actorId actor, credential)
    | actor <- findAllActors registry
    , credential <- activeCredentialsAt epoch actor
    ]


-- | 承認できる利用者を一人ずつ（パスキーの数によらない）。
holders :: ActorRegistry -> Epoch -> [ActorId]
holders registry epoch = map NE.head (NE.group (map fst (approvalCandidates registry epoch)))


{- | 承認する利用者。希望の利用者が有効なパスキーを持てばその人、
なければ有効なパスキーを持つ Owner、いなければ有効なパスキーを持つ誰か。
-}
chooseApprover :: ActorRegistry -> Epoch -> Maybe ActorId -> Maybe ActorId
chooseApprover registry epoch preferred =
    listToMaybe (filter ((== preferred) . Just) able <> filter isOwner able <> able)
    where
        able = holders registry epoch
        isOwner actor = (findActor actor registry >>= roleAt epoch) == Just Owner


{- | 選ばずにサインインするときの利用者。端末の既定の利用者、決まっていなければ、パスキーを持つ利用者が
一人だけのときその人。二人以上いれば、誰のつもりか分からないので決めない。
-}
chooseSigner :: ActorRegistry -> Epoch -> Maybe ActorId -> Maybe ActorId
chooseSigner registry epoch usual = case filter (\actor -> all (== actor) usual) (holders registry epoch) of
    [only] -> Just only
    _ -> Nothing
