-- | 宣言した抹消のうち、実体をまだ消していないものと、その理由の表示（設計書 9.15.4）。
module Interface.Presenter.History.PendingRedaction
    ( pendingLines
    , holdLines
    )
where

import Data.List.NonEmpty (toList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEvidenceIn)
import Domain.Book (BookState, bookEvidence, bookMembership, bookTransactionIds)
import Domain.Membership (findAllMembers, memberPeer)
import Domain.Shared.IdResolution (displayIdAmong)
import Infrastructure.OpenBook (ErasureHold (..), PendingRedaction (..))
import Interface.Catalog.Cli.Redaction
import Interface.Catalog.Failure (listSeparator)
import Interface.Catalog.Language (Language)


pendingLines :: Language -> BookState -> [(PendingRedaction, [ErasureHold])] -> [Text]
pendingLines lang state = concatMap \(waiting, holds) -> target waiting : holdLines lang state holds
    where
        say = redactionText lang
        target = \case
            WaitingValues values ->
                say . WaitingValuesText . T.intercalate listSeparator $
                    [say (ValuePlaceText (displayIdAmong (bookTransactionIds state) tx) n) | (tx, n) <- toList values]
            WaitingOriginal evidence -> say (WaitingOriginalText (displayEvidenceIn (bookEvidence state) evidence))


-- | 消せない理由。待っている端末は、失効させるときに指定できる ID で示す。
holdLines :: Language -> BookState -> [ErasureHold] -> [Text]
holdLines lang state = \case
    [] -> [redactionText lang WaitingReadyText]
    holds -> map (redactionText lang . reason) holds
    where
        reason = \case
            AwaitsDevices peers -> WaitingDevicesText (T.intercalate listSeparator (map peerText (toList peers)))
            AwaitsErasureSeal peers -> WaitingErasureSealText (T.intercalate listSeparator (map peerText (toList peers)))
            BranchesRemain -> WaitingBranchesText
            MustBeKept _ -> WaitingKeptText
        peerText = displayIdAmong (map memberPeer (findAllMembers (bookMembership state)))
