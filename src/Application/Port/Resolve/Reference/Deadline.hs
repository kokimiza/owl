-- | 期限の識別子の参照と表示形式（FR-DLN-005）。
module Application.Port.Resolve.Reference.Deadline
    ( periodIds
    , displayDeadlineKey
    , resolveDeadlineKey
    )
where

import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Master
import Domain.Book (BookState, bookContracts, bookTaxpayer)
import Domain.Deadline (DeadlineCategory (..), DeadlineKey (..))
import Domain.Taxpayer (TaxPeriodId, currentProfiles, findTaxpayer, profilePeriod, taxPeriodText)


-- | 課税期間の識別子（属性が指す期間）。
periodIds :: BookState -> [TaxPeriodId]
periodIds state =
    maybe [] (map profilePeriod . currentProfiles) (findTaxpayer (bookTaxpayer state))


{- | 期限の識別子を表示形式にする（FR-DLN-005）。
税務系は @規則の識別子\@課税期間@、契約系は @contract:契約:区分:元の期限日@。
そのまま 'resolveDeadlineKey' で解決できる。
-}
displayDeadlineKey :: BookState -> DeadlineKey -> Text
displayDeadlineKey state = \case
    TaxDeadlineKey key period ->
        key <> "@" <> taxPeriodText period
    ContractDeadlineKey contract category due ->
        "contract:"
            <> displayContractIn (bookContracts state) contract
            <> ":"
            <> categoryToken category
            <> ":"
            <> T.show due
    where
        categoryToken = \case
            ContractNotice -> "notice"
            ContractPayment -> "payment"
            _ -> "other"


resolveDeadlineKey :: BookState -> Text -> Either [RequestError] DeadlineKey
resolveDeadlineKey state text = case T.splitOn ":" text of
    ["contract", contract, category, due] -> do
        cid <- resolveContract (bookContracts state) contract
        cat <- case category of
            "notice" -> Right ContractNotice
            "payment" -> Right ContractPayment
            _ -> Left [MalformedReference text]
        day <- maybe (Left [MalformedReference text]) Right (readMaybe (T.unpack due))
        pure (ContractDeadlineKey cid cat day)
    _ -> case T.breakOnEnd "@" text of
        (key, period)
            | not (T.null key) && not (T.null period) ->
                case filter ((== period) . taxPeriodText) (periodIds state) of
                    [found] -> Right (TaxDeadlineKey (T.dropEnd 1 key) found)
                    _ -> Left [UnknownReference text]
        _ -> Left [MalformedReference text]
