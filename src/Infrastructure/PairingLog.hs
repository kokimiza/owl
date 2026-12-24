{- | 参加の失敗の記録（設計書 9.10.3）。

攻撃の兆候を運用で拾えるよう、失敗の理由を区別して端末ローカルのログ（@.owl/logs/pairing.log@）に追記する。
相手に返す情報と利用者向けの表示は区別しない（ここだけが理由を持つ）。招待コード・HMAC・鍵は書かない。
ログは帳簿の外で同期もしない。書けなくても参加の判定は変えない。
-}
module Infrastructure.PairingLog
    ( PairingFailure (..)
    , pairingLogFile
    , formatPairingFailure
    , logPairingFailure
    )
where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Membership (InviteId)
import Domain.Shared.Id (displayId)
import Infrastructure.Store.Layout (localDir)


-- | 参加の失敗の理由。
data PairingFailure
    = -- | 参加の要求が読めない
      MalformedPairRequest
    | -- | 要求の招待がこの招待と違う
      InviteMismatch
    | -- | 要求の端末が接続で証明した端末と違う
      PeerMismatch
    | -- | 招待コードによる HMAC が合わない（コードの誤り・この接続のものでない）
      HmacMismatch
    | -- | 名乗った署名公開鍵の秘密鍵を持つことの署名が合わない
      PossessionMismatch
    | -- | 利用者が指紋を承認しなかった
      FingerprintDeclined
    | -- | 帳簿が端末の登録を拒否した
      RegistrationRefused
    | -- | 登録した端末へ渡す鍵と一覧を用意できなかった
      ResponseUnprepared
    deriving stock (Bounded, Enum, Eq, Show)


pairingLogFile :: FilePath -> FilePath
pairingLogFile root = localDir root </> "logs" </> "pairing.log"


-- | 1 行：記録した時刻・招待・理由。
formatPairingFailure :: UTCTime -> InviteId -> PairingFailure -> Text
formatPairingFailure at invite reason =
    T.unwords [T.pack (iso8601Show at), displayId invite, T.show reason]


-- | 追記する。ログを書けないことで参加の判定を変えないよう、IO の失敗だけを捨てる（非同期例外は捕捉しない）。
logPairingFailure :: FilePath -> InviteId -> PairingFailure -> IO ()
logPairingFailure root invite reason = do
    at <- getCurrentTime
    let
        file = pairingLogFile root
    _ <-
        try @IOException do
            createDirectoryIfMissing True (takeDirectory file)
            BS.appendFile file (TE.encodeUtf8 (formatPairingFailure at invite reason <> "\n"))
    pure ()
