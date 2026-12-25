-- | 取得の結果・失敗・やり取りの出来事（設計書 9.11.8）。
module Infrastructure.Sync.Fetch.Type
    ( FetchError (..)
    , FetchResult (..)
    , FetchEvent (..)
    )
where

import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Domain.Shared.Id (Id (..), Kind (KPeer))
import Infrastructure.Engine (EvidencePiece (..))
import Infrastructure.OpenBook.Session (StoreError)
import Infrastructure.Originals (OriginalError (..))
import Query.NetworkPulse (EngineStop)

import Domain.Evidence qualified as E


data FetchError
    = -- | 読めない接続先アドレス
      FetchBadAddress Text
    | -- | 帳簿がまだ作られていない
      FetchNoBook
    | -- | 証憑が帳簿にない
      FetchEvidenceNotFound E.EvidenceId
    | -- | 指定した相手が現役の構成員でない（自端末・失効済みを含む）
      FetchPeerUnavailable (Id 'KPeer)
    | -- | 取得先の候補（他の現役端末）がいない、または組織がない
      FetchNoCandidate
    | -- | この端末に原本取得の権限がない
      FetchNotPermitted
    | -- | hushway が動かない
      FetchEngineUnavailable EngineStop
    | -- | 認証済みの候補が現れない、または区切りが届かないまま時間切れ
      FetchTimedOut
    | -- | 相手が断った（理由の番号は Handler のもの：1 読込不可・2 権限・3 原本なし・4 位置・5 暗号化不可）
      FetchRefused UUID Word64
    | -- | 区切りの位置・全体の長さがつながらない
      FetchInvalidPiece
    | -- | 区切りを復号できない（鍵・改ざん）
      FetchDecryptFailed
    | -- | 組み立てた原本の ContentHash が証憑と合わない（保存していない）
      FetchHashMismatch
    | -- | 取得後の記録で帳簿を読めない
      FetchStore StoreError
    | -- | 保存・記録の失敗
      FetchOriginal OriginalError
    deriving stock (Eq, Show)


data FetchResult = FetchResult {
    fetchedEvidence :: E.EvidenceId
    , fetchedFrom :: Maybe UUID
    -- ^ 取得した相手。自端末に既にあった場合は 'Nothing'
    , fetchedBytes :: Int
    , fetchedAlreadyLocal :: Bool
    }
    deriving stock (Eq, Show)


-- * 取得の実行


data FetchEvent
    = AuthenticatedPeer UUID
    | PieceArrived EvidencePiece
    | PieceRefused UUID UUID Word64
