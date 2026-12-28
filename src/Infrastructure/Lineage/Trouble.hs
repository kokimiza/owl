-- | 開いた帳簿と、扱えなかった理由。
module Infrastructure.Lineage.Trouble (BookRecord, OpenLineage (..), Trouble (..)) where

import Data.List.NonEmpty (NonEmpty)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Domain.Book.Step (Judged)
import Domain.Event (DomainEvent)
import Infrastructure.Crypto.KeyStore (KeyStoreError)
import Infrastructure.Lineage.Application (Objection)
import Infrastructure.Lineage.Planning (Unplanned)
import Infrastructure.Lineage.Spoken


type BookRecord s = Record s Grant Spoken (Judged CommitId) Objection


-- | 開いた帳簿。どの記録かの目印は、外へ出さない。
data OpenLineage = forall s. OpenLineage (BookRecord s)


data Trouble
    = KeysUnavailable KeyStoreError
    | -- | この端末の鍵がない
      NoDeviceKey
    | -- | 復旧の鍵に封をできない
      CodeNotSealed String
    | NotAttached StoreFailure
    | NotOpened OpenFailure
    | -- | 値を読めない
      NotRead Misread
    | NotPlanned Unplanned
    | NotRecorded (AppendFailure Grant Objection)
    | -- | ほかの端末とやり取りできない
      NotShared ShareFailure
    | -- | 並行した失効で、使える鍵が残っていない。この記録を先に書けば、合わせられる
      NeedsNewKey (NonEmpty DomainEvent)
    | -- | 使おうとした復旧の鍵が、もう有効でない。使い終えたか、この帳簿のものではない
      RecoverySpent
    | -- | 分かれた記録が合わないので、続きを一つに決められない
      InConflict
    deriving stock Show
