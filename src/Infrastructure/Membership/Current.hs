-- | 認証と受信の判定に使う、いまの構成員。
module Infrastructure.Membership.Current
    ( isCurrentPeer
    , currentMembership
    , membershipAuthenticator
    , signingEpoch
    )
where

import Data.Functor ((<&>))
import Data.Maybe (isJust)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist)

import Domain.Book (BookId, bookMembership)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.Engine (Authenticator (..))
import Infrastructure.Ipc.Message (exporterBytes)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Membership.Joined
import Infrastructure.Membership.Proof
import Infrastructure.OpenBook.Session.Lineage (lineageIn, recordFolder)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)


{- | Membership に基づく認証。証明のたびに帳簿を読み直す（失効をすぐ反映する）。
組織がなければ証明を出さず、相手も受け入れない。

参加したばかりの端末の複製は、組織の作成や自分の登録（PeerAdded）より前のことがある。
その間は参加のときに検証した構成員の一覧（'saveJoinedMembership'）で証明し、相手を確かめる。
認証できなければ同期できず、同期できなければ複製が追いつかないため。帳簿に自分の登録
（失効したものを含む）が現れたら帳簿だけに拠る。相手の失効は、相手側の帳簿で判定される。
-}

{- | 同期で受け取ったものを送ってきた端末（@from@）が、いまの帳簿で有効な構成員か（6.22.2）。
失効を知らないまま失効前の Epoch で作った記録は Epoch だけでは見分けられないので、
失効した端末からは受信の経路で受け取らない。
-}
isCurrentPeer :: KeyStore -> FilePath -> UUID -> UUID -> IO Bool
isCurrentPeer keys root peer from =
    currentMembership keys root peer <&> \case
        Just (_, _, membership) -> isJust (currentMember (Id from) membership)
        Nothing -> False


{- | 認証と受信の判定に使う帳簿・組織・Membership。
帳簿がまだ自端末を記録していなければ（参加の直後）、招待した端末から受け取った Membership を使う（9.10.3）。
-}
currentMembership
    :: KeyStore -> FilePath -> UUID -> IO (Maybe (BookId, OrganizationId, MembershipState))
currentMembership keys root peer = do
    identity <- loadIdentity root
    lineage <- lineageIn keys peer root False
    case (identity, lineage) of
        (Right (Just book), Right (Just (_, chronicle, _))) -> do
            let
                membership = bookMembership (chronicled chronicle)
                recordsSelf = any ((== Id peer) . memberPeer) (findAllMembers membership)
            if recordsSelf
                then do
                    discardJoinedMembership root
                    pure ((book,,membership) <$> membershipOrganization membership)
                else do
                    now <- getCurrentTime
                    fmap (\(org, joined) -> (book, org, joined)) <$> loadJoinedMembership keys root peer now book
        _ -> do
            -- 記録があるのに読めないときは、古い保存の構成員で認証しない。
            -- 失効が古い情報で判定されるため
            recorded <- doesDirectoryExist (recordFolder root)
            if recorded
                then pure Nothing
                else storedMembership keys root peer


storedMembership
    :: KeyStore -> FilePath -> UUID -> IO (Maybe (BookId, OrganizationId, MembershipState))
storedMembership keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just book <- storedBookId stored -> do
                let
                    membership = bookMembership (storedState stored)
                    recordsSelf = any ((== Id peer) . memberPeer) (findAllMembers membership)
                if recordsSelf
                    then do
                        -- 失効済みの自分の登録でも帳簿に拠り、一覧へは戻らない
                        discardJoinedMembership root
                        pure ((book,,membership) <$> membershipOrganization membership)
                    else do
                        now <- getCurrentTime
                        fmap (\(org, joined) -> (book, org, joined)) <$> loadJoinedMembership keys root peer now book
        _ -> pure Nothing


membershipAuthenticator :: KeyStore -> FilePath -> UUID -> Authenticator
membershipAuthenticator keys root peer =
    Authenticator prove verify (\_ -> pure Nothing) (\_ _ -> pure Nothing)
    where
        current = currentMembership keys root peer
        prove exporter role claimed =
            current >>= \case
                Just (book@(Id repository), org, membership)
                    | isJust (currentMember (Id peer) membership) -> do
                        seed <- readKey keys repository peer SigningKey
                        pure case seed of
                            Right (Just secret) ->
                                signPeerProof
                                    secret
                                    (exporterBytes exporter)
                                    peer
                                    claimed
                                    org
                                    book
                                    (membershipEpoch membership)
                                    role
                            _ -> Nothing
                _ -> pure Nothing
        verify exporter role claimed proof =
            current <&> \case
                Just (book, org, membership) ->
                    verifyPeerProof
                        membership
                        org
                        book
                        peer
                        role
                        claimed
                        (exporterBytes exporter)
                        proof
                Nothing -> False


{- | この端末が Manifest・Attestation に署名する Epoch。
帳簿がまだ自端末を記録していなければ（参加の直後に、複製が追いつくまで）、招待した端末から受け取った一覧にある
自分の登録の Epoch を使う。登録より前の Epoch の署名は、自分でも他の端末でも検証できない（9.10.3）。
-}
signingEpoch :: KeyStore -> FilePath -> UUID -> BookId -> MembershipState -> IO Epoch
signingEpoch keys root peer book membership
    | null (membershipOrganization membership) || recorded membership = pure current
    | otherwise = do
        now <- getCurrentTime
        joined <- loadJoinedMembership keys root peer now book
        pure (maybe current (max current . memberGrantedAt) (joined >>= currentMember (Id peer) . snd))
    where
        current = membershipEpoch membership
        recorded = any ((== Id peer) . memberPeer) . findAllMembers
