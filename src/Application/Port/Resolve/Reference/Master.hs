-- | 科目・拠点・取引先・仕訳辞書・契約・定期取引・資源・保存先の参照と表示形式（UX-015、MS3）。
module Application.Port.Resolve.Reference.Master
    ( resolveResource
    , resolveStorage
    , resolveOffice
    , resolveCounterparty
    , resolveJournalTemplate
    , resolveRecurring
    , resolveContract
    , findCounterpartyByIdOrName
    , findCounterpartyByName
    , displayResourceIn
    , displayStorageIn
    , displayOfficeIn
    , displayCounterpartyIn
    , displayJournalTemplateIn
    , recurringIds
    , displayRecurringIn
    , displayContractIn
    , resourceIds
    , officeIds
    , counterpartyIds
    , journalTemplateIds
    , contractIds
    , resolveAccountAny
    , resolveSubaccountAny
    )
where

import Data.Char (isHexDigit)
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Domain.Asset (AssetState, ResourceId, allResources, resourceId)
import Domain.Book (BookState, bookChart)
import Domain.Book.Account
    ( AccountId
    , SubaccountId
    , accountId
    , code
    , findAccount
    , findAccountByCode
    , findAllAccounts
    , name
    , subaccountCode
    , subaccountId
    , subaccountsOf
    )
import Domain.Contract (ContractId, ContractState, contractId, findAllContracts)
import Domain.Management (ManagementState, findAllRecurring, recurringId)
import Domain.Management.Tags (RecurringId)
import Domain.Master.Counterparty
    ( CounterpartyId
    , CounterpartyState
    , counterpartyId
    , findAllCounterparties
    , findUsableCounterpartiesNamed
    )
import Domain.Master.JournalTemplate
    ( JournalTemplateId
    , JournalTemplateState
    , findAllJournalTemplates
    , journalTemplateId
    )
import Domain.Master.Office (OfficeId, OfficeState, findAllOffices, officeId)
import Domain.Shared.Id (HasPrefix (..), Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Storage (StorageId, StorageState, findAllStorage, storageId)


resolveResource :: AssetState -> Text -> Either [RequestError] ResourceId
resolveResource = resolveAmong . resourceIds


resolveStorage :: StorageState -> Text -> Either [RequestError] StorageId
resolveStorage = resolveAmong . map storageId . findAllStorage


resolveOffice :: OfficeState -> Text -> Either [RequestError] OfficeId
resolveOffice = resolveAmong . officeIds


resolveCounterparty :: CounterpartyState -> Text -> Either [RequestError] CounterpartyId
resolveCounterparty = resolveAmong . counterpartyIds


resolveJournalTemplate :: JournalTemplateState -> Text -> Either [RequestError] JournalTemplateId
resolveJournalTemplate = resolveAmong . journalTemplateIds


resolveRecurring :: ManagementState -> Text -> Either [RequestError] RecurringId
resolveRecurring = resolveAmong . recurringIds


resolveContract :: ContractState -> Text -> Either [RequestError] ContractId
resolveContract = resolveAmong . contractIds


{- | 記録に書かれた取引先。ID の形（@CP-@ と 16 進の桁、または正式な UUID）なら ID として解決し、登録がなければ拒否する
（ID を名称として登録すると、同じ取引先が二つに分かれる。MS3）。それ以外は名称で探し、なければ 'Nothing'。
-}
findCounterpartyByIdOrName
    :: CounterpartyState -> Text -> Either [RequestError] (Maybe CounterpartyId)
findCounterpartyByIdOrName state raw
    | isId = Just <$> resolveCounterparty state text
    | otherwise = findCounterpartyByName state text
    where
        text = T.strip raw
        isId = isJust (UUID.fromText text) || maybe False isDigits (T.stripPrefix "CP-" text)
        isDigits digits = not (T.null digits) && T.all isHexDigit digits


-- | 名称が同じ有効な取引先。なければ 'Nothing'、複数あれば曖昧として拒否する。
findCounterpartyByName :: CounterpartyState -> Text -> Either [RequestError] (Maybe CounterpartyId)
findCounterpartyByName state raw = case map counterpartyId (findUsableCounterpartiesNamed raw state) of
    [] -> Right Nothing
    [one] -> Right (Just one)
    many -> Left [AmbiguousCounterpartyName (T.strip raw) (map (displayCounterpartyIn state) many)]


displayResourceIn :: AssetState -> ResourceId -> Text
displayResourceIn = displayIdAmong . resourceIds


displayStorageIn :: StorageState -> StorageId -> Text
displayStorageIn state = displayIdAmong (map storageId (findAllStorage state))


displayOfficeIn :: OfficeState -> OfficeId -> Text
displayOfficeIn = displayIdAmong . officeIds


displayCounterpartyIn :: CounterpartyState -> CounterpartyId -> Text
displayCounterpartyIn = displayIdAmong . counterpartyIds


displayJournalTemplateIn :: JournalTemplateState -> JournalTemplateId -> Text
displayJournalTemplateIn = displayIdAmong . journalTemplateIds


recurringIds :: ManagementState -> [RecurringId]
recurringIds = map recurringId . findAllRecurring


displayRecurringIn :: ManagementState -> RecurringId -> Text
displayRecurringIn = displayIdAmong . recurringIds


displayContractIn :: ContractState -> ContractId -> Text
displayContractIn = displayIdAmong . contractIds


resourceIds :: AssetState -> [ResourceId]
resourceIds = map resourceId . allResources


officeIds :: OfficeState -> [OfficeId]
officeIds = map officeId . findAllOffices


counterpartyIds :: CounterpartyState -> [CounterpartyId]
counterpartyIds = map counterpartyId . findAllCounterparties


journalTemplateIds :: JournalTemplateState -> [JournalTemplateId]
journalTemplateIds = map journalTemplateId . findAllJournalTemplates


contractIds :: ContractState -> [ContractId]
contractIds = map contractId . findAllContracts


-- | 勘定科目をコード・名称・@AC-…@ のいずれでも解決する（設計書 11.3）。名称が曖昧なら拒否する。
resolveAccountAny :: BookState -> Text -> Either [RequestError] AccountId
resolveAccountAny state raw =
    case findAccountByCode text (bookChart state) of
        Just account -> Right (accountId account)
        Nothing -> case [a | a <- findAllAccounts (bookChart state), name a == text] of
            [account] -> Right (accountId account)
            []
                | prefix (Proxy @'KAccount) `T.isPrefixOf` T.toUpper text ->
                    resolveAmong (map accountId (findAllAccounts (bookChart state))) text
                | otherwise -> Left [UnknownAccountCode text]
            many ->
                Left
                    [ AmbiguousReference
                        text
                        [displayIdAmong (map accountId (findAllAccounts (bookChart state))) (accountId a) | a <- many]
                    ]
    where
        text = T.strip raw


-- | 科目の補助科目をコードか @SUB-…@ で解決する。ID が曖昧なら拒否する。
resolveSubaccountAny :: BookState -> AccountId -> Text -> Either [RequestError] SubaccountId
resolveSubaccountAny state account raw =
    case [subaccountId sub | sub <- known, subaccountCode sub == text] of
        [found] -> Right found
        _
            | prefix (Proxy @'KSubaccount) `T.isPrefixOf` T.toUpper text ->
                resolveAmong (map subaccountId known) text
            | otherwise -> Left [UnknownSubaccountCode (foldMap code owner) text]
    where
        text = T.strip raw
        owner = findAccount account (bookChart state)
        known = foldMap (Map.elems . subaccountsOf) owner
