{-# LANGUAGE PatternSynonyms #-}

-- | 帳簿の検査と、残ったロックの解除。
module Infrastructure.OpenBook.Session.Check
    ( BookCheck (..)
    , RecordNotice
    , data BehindControl
    , data ControlUnconfirmed
    , data AttestationSkipped
    , data AttestationFailed
    , data EnvelopesUndelivered
    , data WitnessContradiction
    , data DiscardFailed
    , data MergeFailed
    , data RecoveryChoiceUnconfirmed
    , data RecoveryDiverged
    , data StorageNotice
    , checkBook
    , unlockBook
    )
where

import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Eyrie (Warning)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, CheckInputs (..), bookStorage, emptyCheckInputs)
import Domain.Book.Erasure (ErasureHold)
import Domain.Shared.Check (CheckResult, CheckStatus (..), Finding (..), mkCheckResult)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.OpenBook.Session.Lineage (pendingInLineage, recordFolder, verifiedLineageIn)
import Infrastructure.Storage.Local (StorageError (..), storageIO, unlocatedOriginals)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , LockOwner (..)
    , PendingRedaction (..)
    , StoreError (..)
    , StoredBook (..)
    , loadBookFull
    , pendingRedactionsOf
    , storedTips
    , unlock
    )

import Domain.Book qualified as Book
import Domain.Evidence qualified as E
import Infrastructure.Lineage.Trouble qualified as Trouble


type RecordNotice = Trouble.Notice


{-# COMPLETE
    BehindControl
    , ControlUnconfirmed
    , AttestationSkipped
    , AttestationFailed
    , EnvelopesUndelivered
    , WitnessContradiction
    , DiscardFailed
    , MergeFailed
    , RecoveryChoiceUnconfirmed
    , RecoveryDiverged
    , StorageNotice
    #-}


pattern BehindControl :: RecordNotice
pattern BehindControl = Trouble.BehindControl


pattern ControlUnconfirmed :: RecordNotice
pattern ControlUnconfirmed = Trouble.ControlUnconfirmed


pattern AttestationSkipped :: RecordNotice
pattern AttestationSkipped = Trouble.AttestationSkipped


pattern AttestationFailed :: RecordNotice
pattern AttestationFailed = Trouble.AttestationFailed


pattern EnvelopesUndelivered :: RecordNotice
pattern EnvelopesUndelivered = Trouble.EnvelopesUndelivered


pattern WitnessContradiction :: RecordNotice
pattern WitnessContradiction = Trouble.WitnessContradiction


pattern DiscardFailed :: RecordNotice
pattern DiscardFailed = Trouble.DiscardFailed


pattern RecoveryDiverged :: RecordNotice
pattern RecoveryDiverged = Trouble.RecoveryDiverged


pattern RecoveryChoiceUnconfirmed :: RecordNotice
pattern RecoveryChoiceUnconfirmed = Trouble.RecoveryChoiceUnconfirmed


pattern MergeFailed :: RecordNotice
pattern MergeFailed = Trouble.MergeFailed


pattern StorageNotice :: Warning -> RecordNotice
pattern StorageNotice warning = Trouble.StorageNotice warning


-- | 帳簿の検査（@owl check@）の結果：正本の Tx の数・末端の数・照合の結果。
data BookCheck = BookCheck {
    checkedTxs :: Int
    , checkedTips :: Int
    , checkedReport :: LoadReport
    , checkedState :: BookState
    , checkedReviews :: [CheckResult]
    -- ^ 帳簿の内容の検証（7 章）。目録の照合（@CHK-INT-04@）は、読込の結果から決める
    , checkedPending :: [(PendingRedaction, [ErasureHold])]
    -- ^ 抹消を宣言したが、実体をまだ消していないもの（9.15.4）
    , checkedOrphans :: Either StorageError [(E.EvidenceId, E.ArtifactId)]
    , checkedNotices :: [RecordNotice]
    -- ^ 記録を開いたときの注意。巻き戻しの疑い（'BehindControl'）を捨てない
    }
    deriving stock (Eq, Show)


-- | 正本をすべて読み込み、照合・線形化・再生する（9.6）。読めなければ 'StoreError'。
checkBook :: KeyStore -> UUID -> UTCTime -> FilePath -> IO (Either StoreError BookCheck)
checkBook keys peer now root = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded then checkRecord else checkStored
    where
        checkRecord =
            verifiedLineageIn keys peer root >>= \case
                Left err -> pure (Left err)
                Right Nothing -> pure (Left (MissingIdentity (recordFolder root)))
                Right (Just (held, chronicle, notices)) -> do
                    waiting <- pendingInLineage (Id peer) held chronicle
                    let
                        state = chronicled chronicle
                        report =
                            LoadReport {
                                reportProblems = []
                                , reportPending = []
                                , reportUnreachable = beyond chronicle
                                , reportRollback = Nothing
                                , reportLeftovers = []
                                , reportSeenLost = False
                                , reportCopiesDiffer = False
                                }
                    files <- storageIO (unlocatedOriginals (root </> "originals") (bookStorage state))
                    pure . Right $
                        BookCheck {
                            checkedTxs = length (transcript chronicle)
                            , checkedTips = length (readUpTo chronicle) + length (beyond chronicle)
                            , checkedReport = report
                            , checkedState = state
                            , checkedReviews = Book.checkBook (inputsFrom report) state
                            , checkedPending = waiting
                            , checkedOrphans = files
                            , checkedNotices = notices
                            }
        checkStored =
            loadBookFull keys root peer >>= \case
                Left err -> pure (Left err)
                Right b -> do
                    let
                        state = storedState b
                    files <- storageIO (unlocatedOriginals (root </> "originals") (bookStorage state))
                    waiting <- pendingRedactionsOf keys root peer b
                    pure . Right $
                        BookCheck {
                            checkedTxs = Map.size (storedTxs b)
                            , checkedTips = length (storedTips b)
                            , checkedReport = storedReport b
                            , checkedState = state
                            , checkedReviews = Book.checkBook (inputsFrom (storedReport b)) state
                            , checkedPending = waiting
                            , checkedOrphans = files
                            , checkedNotices = []
                            }
        -- 原本のファイルは読まないので、その状態は渡さない（未検証として示す）
        inputsFrom report =
            emptyCheckInputs {
                externalChecks = [mkCheckResult "CHK-INT-04" Error [Finding [] | _ <- reportProblems report]]
                , checkedAt = Just now
                }


-- | 中断で残ったロックを解除する（@owl unlock --force@）。解除したロックの保持者を返す。
unlockBook :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlockBook = unlock
