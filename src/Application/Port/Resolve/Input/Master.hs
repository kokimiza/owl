-- | 拠点・取引先・仕訳辞書の入力（Port）。
module Application.Port.Resolve.Input.Master
    ( OfficeRequest (..)
    , toOfficeInput
    , CounterpartyRequest (..)
    , resolveCounterpartyInput
    , TemplateLineRequest (..)
    , JournalTemplateRequest (..)
    , resolveJournalTemplateInput
    , resolveTemplateLine
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference (resolveCounterparty)
import Application.Port.Resolve.Value (resolveAccount, resolveAmount, resolveSubaccount)
import Domain.Book (BookState, bookChart, bookCounterparties)
import Domain.Book.Account (Side)
import Domain.Master.Counterparty
    ( CounterpartyInput (..)
    , CounterpartyRole
    , mkInvoiceRegistrationNumber
    )
import Domain.Master.JournalTemplate (JournalTemplateInput (..), TemplateLine (..))
import Domain.Master.Office (OfficeAddress (..), OfficeInput (..))


-- | 拠点の内容（帳簿の作成・拠点の登録と変更）。名称・住所の妥当性はドメインが判断する。
data OfficeRequest = OfficeRequest {
    orName :: Text
    , orPostalCode :: Maybe Text
    , orAddress :: Text
    , orOpenedOn :: Day
    }
    deriving stock (Eq, Show)


toOfficeInput :: OfficeRequest -> OfficeInput
toOfficeInput r = OfficeInput (orName r) (OfficeAddress (orPostalCode r) (orAddress r :| [])) (orOpenedOn r)


-- | 取引先の内容（FR-MST-004）。登録番号は記載のまま受け取り、形式（MS7）をここで確かめる。
data CounterpartyRequest = CounterpartyRequest {
    cpName :: Text
    , cpKana :: Maybe Text
    , cpRegistrationNumber :: Maybe Text
    , cpPaymentTerms :: Maybe Text
    , cpInvoiceCheckedOn :: Maybe Day
    , cpRoles :: NonEmpty CounterpartyRole
    }
    deriving stock (Eq, Show)


resolveCounterpartyInput :: CounterpartyRequest -> Resolving CounterpartyInput
resolveCounterpartyInput request =
    ( \number ->
        CounterpartyInput
            (cpName request)
            (cpKana request)
            number
            (cpPaymentTerms request)
            (cpInvoiceCheckedOn request)
            (cpRoles request)
    )
        <$> traverse registration (cpRegistrationNumber request)
    where
        registration raw =
            resolved (maybe (Left [InvalidRegistrationNumber raw]) Right (mkInvoiceRegistrationNumber raw))


{- | 仕訳辞書の明細。科目はコード、補助科目は科目の中のコード、取引先は短縮 ID（@CP-@）で指定する。
金額は空欄にでき、記帳のときに入力する（FR-MST-005）。
-}
data TemplateLineRequest = TemplateLineRequest {
    tlrAccount :: Text
    , tlrSubaccount :: Maybe Text
    , tlrCounterparty :: Maybe Text
    , tlrSide :: Side
    , tlrAmount :: Maybe Integer
    }
    deriving stock (Eq, Show)


-- | 仕訳辞書の内容（FR-MST-005）。参照が使えるかはドメインが判断する。
data JournalTemplateRequest = JournalTemplateRequest {
    jtrName :: Text
    , jtrSearchTerms :: [Text]
    , jtrDescription :: Text
    , jtrLines :: NonEmpty TemplateLineRequest
    }
    deriving stock (Eq, Show)


resolveJournalTemplateInput :: BookState -> JournalTemplateRequest -> Resolving JournalTemplateInput
resolveJournalTemplateInput state request =
    JournalTemplateInput (jtrName request) (jtrSearchTerms request) (jtrDescription request)
        <$> traverse (resolveTemplateLine state) (jtrLines request)


resolveTemplateLine :: BookState -> TemplateLineRequest -> Resolving TemplateLine
resolveTemplateLine state line = lineOf
    where
        chart = bookChart state
        lineOf =
            ( \(account, subaccount) party amount ->
                TemplateLine account subaccount party (tlrSide line) amount
            )
                <$> resolved accountOf
                <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (tlrCounterparty line)
                <*> traverse (resolved . resolveAmount) (tlrAmount line)
            where
                accountOf = do
                    account <- resolveAccount chart (tlrAccount line)
                    (account,) <$> traverse (resolveSubaccount chart account (tlrAccount line)) (tlrSubaccount line)
