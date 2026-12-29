-- | 端末の招待・参加・役割・失効のコマンドの構文（@owl peer@、設計書 6.22）。
module Interface.Cli.Peer
    ( PeerAction (..)
    , peerCommand
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Membership (MemberRole (..))
import Interface.Cli.Args
import Interface.Cli.Secret (SecretText (..))


data PeerAction
    = -- | 待ち受けるアドレス・コードに書くアドレス・役割
      InvitePeerAction (Maybe Text) (Maybe Text) MemberRole
    | JoinPeerAction SecretText
    | ListPeersAction
    | ShowPeerAction (Maybe Text)
    | ChangePeerRoleAction Text MemberRole
    | -- | 端末・失効の理由・最後に信頼できる時点の記録（FR-EYR-133）
      RevokePeerAction Text Text (Maybe Text)
    deriving stock (Eq, Show)


peerCommand :: [String] -> Maybe (FilePath, PeerAction)
peerCommand args = do
    (book, a) <-
        parsedFilled [] [] ["--listen", "--address", "--role", "--reason", "--trusted-until"] args
    (book,) <$> case map T.pack (positional a) of
        ["invite"] -> do
            only ["--listen", "--address", "--role"] a
            role <- maybe (Just Bookkeeper) roleOf (text "--role" a)
            pure (InvitePeerAction (text "--listen" a) (text "--address" a) role)
        ["join", code] -> JoinPeerAction (SecretText code) <$ only [] a
        ["list"] -> ListPeersAction <$ only [] a
        ["show"] -> ShowPeerAction Nothing <$ only [] a
        ["show", peer] -> ShowPeerAction (Just peer) <$ only [] a
        ["role", peer, word] -> only [] a *> (ChangePeerRoleAction peer <$> roleOf word)
        ["revoke", peer] ->
            only ["--reason", "--trusted-until"] a
                *> (RevokePeerAction peer <$> required "--reason" a <*> pure (text "--trusted-until" a))
        _ -> Nothing
    where
        roleOf :: Text -> Maybe MemberRole
        roleOf word = lookup word [("owner", Owner), ("bookkeeper", Bookkeeper), ("viewer", Viewer)]
