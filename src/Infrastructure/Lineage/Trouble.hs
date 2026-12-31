-- | 開いた帳簿と、扱えなかった理由。
module Infrastructure.Lineage.Trouble
    ( BookRecord
    , OpenLineage (..)
    , openedBook
    , Notice (..)
    , noticesOf
    , warningsOf
    , noticed
    , settledOf
    , Trouble (..)
    , lackedKeys
    , lackedToOpen
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified

import Domain.Book.Step (Judged)
import Domain.Event (DomainEvent)
import Infrastructure.Crypto.KeyStore (KeyStoreError)
import Infrastructure.Lineage.Application (Objection)
import Infrastructure.Lineage.Planning (Unplanned)
import Infrastructure.Lineage.Spoken


type BookRecord s = Record s Grant Spoken (Judged CommitId) Objection


-- | 開いた帳簿。どの記録かの目印は、外へ出さない。開く・書く・受け取るたびの注意を、画面へ渡すために抱える。
data OpenLineage = forall s. OpenLineage (BookRecord s) [Notice]


-- | 画面に示す注意。保存の注意と、巻き戻し・証言の注意を一つの並びで渡す。
data Notice
    = StorageNotice Warning
    | -- | 控えより手元の履歴が古い。巻き戻されているかもしれない
      BehindControl
    | -- | 控えがないか読めないので、巻き戻しを確かめられない
      ControlUnconfirmed
    | -- | 証言に使える鍵か、この端末の登録がなく、証言を飛ばした
      AttestationSkipped
    | -- | 証言か、その控えを書けなかった。次に書いたときにもう一度試す
      AttestationFailed
    | -- | 記録の鍵の封筒を置けなかった。相手は新しい記録を読めない。次に開いたときに作る
      EnvelopesUndelivered
    | -- | 同じ端末から、同じ番号で違う証言が届いた。鍵が複製されているかもしれない
      WitnessContradiction
    | -- | 上限を超えた失効した著者の記録を捨てられなかった。次に開いたときに試す
      DiscardFailed
    | -- | 分岐を統合できなかった。記録は残っており、もう一度試す
      MergeFailed
    | RecoveryChoiceUnconfirmed
    | RecoveryDiverged
    deriving stock (Eq, Show)


openedBook :: Done (BookRecord s) -> OpenLineage
openedBook done = completed done \ws record -> OpenLineage record (map StorageNotice ws)


noticesOf :: OpenLineage -> [Notice]
noticesOf (OpenLineage _ warned) = warned


warningsOf :: OpenLineage -> [Warning]
warningsOf lineage = [w | StorageNotice w <- noticesOf lineage]


-- | 注意を足す。前の注意は消さず、同じ注意は重ねない。
noticed :: [Notice] -> OpenLineage -> OpenLineage
noticed more (OpenLineage r warned) = OpenLineage r (foldl' adding warned more)
    where
        adding there one
            | one `elem` there = there
            | otherwise = there <> [one]


-- | 済んだ注意を外す。
settledOf :: [Notice] -> OpenLineage -> OpenLineage
settledOf done (OpenLineage r warned) = OpenLineage r (filter (`notElem` done) warned)


data Trouble
    = KeysUnavailable KeyStoreError
    | -- | この端末の鍵がない
      NoDeviceKey
    | -- | 復旧の鍵に封をできない
      CodeNotSealed String
    | NotAttached StoreFailure
    | NotOpened OpenFailure
    | IncompleteRecord (Set KeyName)
    | -- | 値を読めない
      NotRead Misread
    | NotPlanned Unplanned
    | NotRecorded (AppendFailure Grant Objection)
    | -- | ほかの端末とやり取りできない
      NotShared ShareFailure
    | -- | 上限を超えた分を捨てられなかった
      NotShed ShedFailure
    | -- | 証言できなかった。巻き戻しに気付けなくなる
      NotAttested AttestFailure
    | -- | 並行した失効で、使える鍵が残っていない。この記録を先に書けば、合わせられる
      NeedsNewKey (NonEmpty DomainEvent)
    | -- | 使おうとした復旧の鍵が、もう有効でない。使い終えたか、この帳簿のものではない
      RecoverySpent
    | -- | 分かれた記録が合わないので、続きを一つに決められない
      InConflict
    deriving stock Show


{- | 開けてはいるが、鍵がなくて読めない記録の、鍵の名前。封筒が届けば読める。

壊れているのでも、差し替えられたのでもない。ほかの端末から受け取るか、復旧コードで取り戻す。
-}
lackedKeys :: OpenLineage -> Set KeyName
lackedKeys (OpenLineage r _) =
    Set.union
        (keysIn (troubles r))
        (Set.fromList [key | Held {need = Key key} <- Map.elems (waiting r)])


-- | 帳簿を開けなかった理由が、鍵がないことなら、その名前。
lackedToOpen :: Trouble -> Set KeyName
lackedToOpen = \case
    IncompleteRecord keys -> keys
    NotOpened (RootMissing reasons) -> keysIn reasons
    _ -> Set.empty


keysIn :: [Eyrie.Trouble] -> Set KeyName
keysIn reasons = Set.fromList [key | Eyrie.NoKey _ key <- reasons]
