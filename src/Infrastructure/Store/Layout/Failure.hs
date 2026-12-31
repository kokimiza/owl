-- | 保存と読込の失敗と、その理由（設計書 9.6.2）。
module Infrastructure.Store.Layout.Failure
    ( StoreError (..)
    , StoreReason (..)
    , detailReason
    , unreadableObject
    , IntegrityProblem (..)
    , LockOwner (..)
    , guarded
    )
where

import Control.Exception (IOException, try)
import Data.Data (Data)
import Data.List (find, isInfixOf, isPrefixOf, stripPrefix)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Domain.Book (LineageError, TransactionError)
import Domain.Management.Tags (SandboxId)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..), describeFailure)


-- | 保存・読込の失敗（'InfrastructureError' の一種）。帳簿は変えずに中断し、利用者に復旧の方法を示す。
data StoreError
    = -- | E-STO-001：ほかの書込がロックを持っている（保持者が読めればその情報）
      Locked FilePath (Maybe LockOwner)
    | -- | E-STO-002：判断に使った末端（期待）と、保存されている末端（実際）が異なる。分岐したままの帳簿への書込も含む（E-STO-004）
      Stale [Id 'KTx] [Id 'KTx]
    | -- | 同じ Tx ID の Tx が既にある（上書きしない）
      AlreadyStored (Id 'KTx)
    | -- | E-STO-008：暗号化した後の大きさ（バイト）が上限を超え、他の端末へ送れない（9.11.5）
      TooLargeToSync Int Int
    | -- | 読めない・壊れた・差し替えられたファイル（他の帳簿のオブジェクト、正規化されていない表現、新しすぎる版を含む）
      Unreadable FilePath String
    | -- | E-CRY-002：ファイルを読んで確かめるための鍵が、この端末にない（壊れた・差し替えられたとは限らない）
      KeyAbsent FilePath
    | LegacyActorChange
    | RecordKeysAbsent [Text]
    | -- | 帳簿の形式（@owl.toml@ の @book.format@）がこの OWL より新しい（DR-043）
      UnsupportedFormat FilePath Int
    | -- | 正本があるのに帳簿の識別（@owl.toml@）がない
      MissingIdentity FilePath
    | -- | 新しい帳簿を作ろうとしたフォルダに、既に帳簿（@owl.toml@ か @store/@）がある（上書きしない）
      BookExists FilePath
    | -- | 同じ Tx ID で内容（'TxDigest'）が違う Tx が二つある（9.3.4）
      Equivocation (Id 'KTx)
    | -- | 完全性の問題（9.4.2）がある帳簿には書き込まない。照会はできる
      Unhealthy [IntegrityProblem]
    | -- | この ID の仮想帳簿が、この端末にない（6.24.8）
      SandboxMissing SandboxId
    | StoreLineage [LineageError]
    | StoreReplay TransactionError
    | -- | ファイル操作の失敗（権限・容量など）
      StoreFailed StoreReason
    deriving stock (Eq, Show)


{- | 保存・復元の失敗の理由。文言は持たず、種類だけを返す（文言化は Interface 層）。
外部（OS・解析器）の詳細は 'ExternalReason' にそのまま残す。
-}
data StoreReason
    = KeyStoreUnavailableReason
    | RecoveryCodeNotConfirmed
    | DivergedKeyRotationRefused
    | -- | 記録済みの鍵の更新に対して、この端末にまだ新しい鍵が届いていない（古い鍵で暗号化しない。CR4）
      RenewedKeyNotArrived
    | MigrationDestinationExists
    | MigrationEvidenceUnsupported
    | MigrationSourceCheckFailed
    | MigrationTrialMismatch
    | MigrationNoTransactions
    | MigrationMismatch
    | MigrationParentMissing
    | MigrationTxMissing
    | MigrationSymlinkFound
    | MigrationNonTxObject
    | RepositoryMismatch
    | InvalidKeyMaterial
    | DecryptionFailed
    | SignatureMismatch
    | KeyNotRegistered
    | RecoveryPackageInvalid
    | RecoveryPackageSignatureInvalid
    | DifferentKeyRegistered
    | NewPeerIdRequired
    | RootKeyMismatch
    | DataKeyMismatch
    | RecoveryWordListMissing String
    | RecoveryWordListInvalid
    | RecoveryCodeMalformed
    | BackupManifestMissing
    | BackupSealedInvalid
    | BackupCatalogSignatureMismatch
    | StoredObjectInvalid
    | -- | 読む間に正本が書き換わり続け、一時点の状態として読めなかった（ロックを取っても）
      ChangedWhileReading
    | ExternalReason String
    deriving stock (Eq, Show)


{- | 保存オブジェクトを読めなかった理由を分ける。鍵を読めない・鍵がないことは、ファイルが壊れた・差し替えられたことではない
（復元を案内しない。9.8.2）。それ以外は 'Unreadable'。
-}
unreadableObject :: FilePath -> ObjectFailure -> StoreError
unreadableObject file = \case
    KeyStoreUnreadable -> StoreFailed KeyStoreUnavailableReason
    KeyNotHeld -> KeyAbsent file
    failure -> Unreadable file (describeFailure failure)


{- | 下位層（暗号・復旧・解析器）が文字列で返した理由を種類に分類する。
既知の理由は構成子にし、未知の詳細（OS や解析器の文）はそのまま残す。
-}
detailReason :: String -> StoreReason
detailReason detail
    | "E-CRY-001" `isPrefixOf` detail = KeyStoreUnavailableReason
    | Just places <- wordListPlaces detail = RecoveryWordListMissing places
    | otherwise = maybe (ExternalReason detail) snd (find ((`isInfixOf` detail) . fst) known)
    where
        wordListPlaces s = do
            rest <- stripPrefix "復旧コードの語彙ファイル（data/bip39-english.txt）が見つかりません。探した場所: " s
            pure (takeWhile (/= '。') rest)
        known =
            [ ("復旧コードの語彙ファイルが不正", RecoveryWordListInvalid)
            , ("復旧コードは英小文字の 24 語", RecoveryCodeMalformed)
            , ("バックアップ目録の署名が一致しません", BackupCatalogSignatureMismatch)
            , ("バックアップの暗号化区画が不正", BackupSealedInvalid)
            , ("復旧パッケージの署名が不正", RecoveryPackageSignatureInvalid)
            , ("復旧パッケージの形式", RecoveryPackageInvalid)
            , ("復旧元の端末 ID が不正", RecoveryPackageInvalid)
            , ("既に異なる鍵が登録されている", DifferentKeyRegistered)
            , ("復旧には新しい端末 ID が必要", NewPeerIdRequired)
            , ("Organization Root 鍵が復旧パッケージと違う", RootKeyMismatch)
            , ("データ鍵が復旧パッケージと違う", DataKeyMismatch)
            , ("帳簿の鍵がこの端末に登録されていない", KeyNotRegistered)
            , ("暗号文の認証に失敗", DecryptionFailed)
            , ("本文の署名が一致しない", SignatureMismatch)
            , ("移行元にシンボリックリンクがあります", MigrationSymlinkFound)
            , ("移行先に Tx 以外のオブジェクトがあります", MigrationNonTxObject)
            , ("鍵・nonce・署名の形式が不正", InvalidKeyMaterial)
            , ("鍵交換の公開鍵が不正", InvalidKeyMaterial)
            , ("包装する鍵の長さが不正", InvalidKeyMaterial)
            , ("包装された鍵の長さが不正", InvalidKeyMaterial)
            , ("復旧コードまたは salt の形式が不正", InvalidKeyMaterial)
            , ("登録された公開鍵が不正", InvalidKeyMaterial)
            , ("署名鍵が不正", InvalidKeyMaterial)
            , ("鍵の形式が不正", InvalidKeyMaterial)
            , ("Envelope", StoredObjectInvalid)
            , ("非正規", StoredObjectInvalid)
            , ("未知の鍵の種類", StoredObjectInvalid)
            , ("鍵の版が不正", StoredObjectInvalid)
            , ("鍵の版が多すぎる", StoredObjectInvalid)
            , ("Epoch が不正", StoredObjectInvalid)
            , ("帳簿またはオブジェクトの ID が違う", StoredObjectInvalid)
            , ("署名者または署名方式が不正", StoredObjectInvalid)
            ]


-- | 目録の照合（9.4.2、CHK-INT-04）で見つかった Error。照会は続けられるが、更新は拒否する。
data IntegrityProblem
    = -- | Manifest の末端の Tx がない
      TipMissing (Id 'KTx)
    | -- | Manifest の末端の Tx の 'TxDigest' が違う（差し替え）
      TipDigestMismatch (Id 'KTx)
    | -- | 末端から到達できる Tx の数が Manifest の @txCount@ と違う（途中の Tx の欠落）：Manifest の値・実際
      CountMismatch Int Int
    | -- | 子が参照する親の 'TxDigest' が、保存されている親と違う（差し替え）：子・親
      ParentDigestMismatch (Id 'KTx) (Id 'KTx)
    | -- | 抹消を宣言していない値が欠けている（Tx・値の番号。CHK-INT-04、9.15.3）
      ValueMissing (Id 'KTx) Int
    deriving stock (Data, Eq, Show)


-- | ロックの保持者（@owner.json@）。@owl status@・@owl unlock@ で表示する。
data LockOwner = LockOwner {
    ownerProcess :: Integer
    , ownerPeer :: UUID
    , ownerSince :: UTCTime
    }
    deriving stock (Eq, Show)


-- | 環境の失敗（IO 例外）を 'StoreError' に変換する。非同期例外は捕捉しない。
guarded :: IO (Either StoreError a) -> IO (Either StoreError a)
guarded action = either (Left . StoreFailed . detailReason . show) id <$> try @IOException action
