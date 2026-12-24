-- | ラベルを付ける（FR-VER-001、設計書 6.14.1）。名前は一度付けたら別の Tx へ移せない。
module Application.Command.History.AttachLabel
    ( attachLabel
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.History.AttachLabel
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveTxId)
import Domain.Book (BookCommand (..), BookError (..), BookState, bookHead, bookTransactionIds)
import Domain.Label (LabelCommand (..), labelNameText, mkLabelName)
import Domain.Shared.IdResolution (displayIdAmong)


attachLabel
    :: CommandEnv -> BookState -> AttachLabelRequest -> Either AppError (Committed AttachLabelResponse)
attachLabel env state request = do
    tx <- either (Left . InvalidRequest) Right target
    name <- either (Left . Rejected . pure . BookLabelError) Right (mkLabelName (alName request))
    committed <- commitCommands env state (WriteLabel (AttachLabel name tx) :| [])
    pure
        ( respond
            committed
            (\s -> AttachLabelResponse (labelNameText name) (displayIdAmong (bookTransactionIds s) tx))
        )
    where
        target = case alTx request of
            Just raw -> resolveTxId (bookTransactionIds state) raw
            Nothing -> maybe (Left [UnknownReference mempty]) Right (bookHead state)
