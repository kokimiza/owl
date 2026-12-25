{- | 仮想帳簿（設計書 6.24.8、FR-MGT-008、MG16・MG17）。

仮想帳簿は正本の特定の時点を起点とし、その中だけの Tx の列を持つ端末ローカルの派生データである。正本の Tx にはせず、
同期・バックアップの対象にしない。状態は「起点の祖先だけの再生」＋「仮想帳簿の Tx の再生」で得る。判断は、正本と同じ
ユースケースを仮想帳簿の状態に対して呼ぶ。

締め・報告版の確定と承認と交付・Membership・利用者の構成・値の抹消は、正本でだけ受け付ける（MG17）。正本への反映は、
仮想帳簿の Tx を取り込まず、利用者が正本に対して同じ操作をやり直す（現在の状態で検証し直す）。
-}
module Domain.Sandbox
    ( SandboxBook
    , sandboxId
    , sandboxName
    , sandboxBase
    , sandboxCreatedAt
    , sandboxTxs
    , sandboxHead
    , SandboxError (..)
    , createSandbox
    , recordInSandbox
    , sandboxHistory
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Settings (BookEvent (BookCreated))
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Book.TxHistory (TxHistory, ancestorsOf)
import Domain.Event (DomainEvent (..))
import Domain.Management.Tags (SandboxId)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Text (isBlank)


data SandboxBook = SandboxBook {
    sandboxId :: SandboxId
    , sandboxName :: Text
    , sandboxBase :: Id 'KTx
    -- ^ 起点の Tx（正本の時点）
    , sandboxCreatedAt :: UTCTime
    , recordedTxs :: TxHistory
    -- ^ 仮想帳簿の中だけの Tx（新しい順）
    }
    deriving stock (Eq, Show)


data SandboxError
    = -- | 仮想帳簿の報告は、確定・承認・交付できない（MG17）
      SandboxNotIssuable
    | -- | 正本でだけ受け付ける操作（締め・Membership・利用者の構成・値の抹消・帳簿の作成）
      SandboxCanonicalOnly
    | -- | 仮想帳簿の末端に続かない Tx
      SandboxTxNotNext
    | BlankSandboxName
    deriving stock (Data, Eq, Show)


createSandbox :: SandboxId -> Text -> Id 'KTx -> UTCTime -> Either SandboxError SandboxBook
createSandbox i name base createdAt
    | isBlank name = Left BlankSandboxName
    | otherwise = Right (SandboxBook i (T.strip name) base createdAt [])


-- | 仮想帳簿の Tx（記録した順）。
sandboxTxs :: SandboxBook -> TxHistory
sandboxTxs = reverse . recordedTxs


-- | 次の Tx の親：最後の Tx、まだなければ起点。
sandboxHead :: SandboxBook -> Id 'KTx
sandboxHead sandbox = case recordedTxs sandbox of
    (header, _) : _ -> txId header
    [] -> sandboxBase sandbox


-- | 判断を終えた Tx を仮想帳簿に加える。正本でだけ受け付ける記録は断る。
recordInSandbox
    :: Foldable f => TxHeader -> f DomainEvent -> SandboxBook -> Either SandboxError SandboxBook
recordInSandbox header events sandbox
    | txLink header /= Follows (sandboxHead sandbox) = Left SandboxTxNotNext
    | otherwise = do
        traverse_ accepted events
        Right sandbox {recordedTxs = (header, toList events) : recordedTxs sandbox}
    where
        accepted = \case
            ReportEvent _ -> Left SandboxNotIssuable
            ClosingEvent _ -> Left SandboxCanonicalOnly
            MembershipEvent _ -> Left SandboxCanonicalOnly
            ActorEvent _ -> Left SandboxCanonicalOnly
            RedactionEvent _ -> Left SandboxCanonicalOnly
            BookEvent (BookCreated _) -> Left SandboxCanonicalOnly
            _ -> Right ()


-- | 仮想帳簿で見える Tx：正本（@canonical@）のうち起点の祖先と、仮想帳簿の Tx。
sandboxHistory :: TxHistory -> SandboxBook -> TxHistory
sandboxHistory canonical sandbox =
    filter ((`Set.member` reachable) . txId . fst) canonical <> sandboxTxs sandbox
    where
        reachable = ancestorsOf canonical (sandboxBase sandbox)
