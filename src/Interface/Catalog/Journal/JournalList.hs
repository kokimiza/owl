{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳の一覧の画面。
文言の正本は @messages/journal/journal-list/@ の JSON 定義。
-}
module Interface.Catalog.Journal.JournalList
    ( JournalText (..)
    , journalText
    , journalHeader
    , taxText
    , taxAmountText
    , registrationText
    , appTitle
    , bookTitle
    , groupDigits
    , moneyText
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal (EntryStatus (..))
import Domain.Management.Tags
    ( AppliedRate (..)
    , LineTax (..)
    , PartyRegistration (..)
    , RateBasis (..)
    , TaxTreatment (..)
    , isTaxable
    , mayCarryTax
    , taxRateOf
    )
import Domain.Master.Counterparty (registrationNumberText)
import Domain.Shared.Money (Currency (..), Money (..))
import Interface.Catalog.Language (Language, localeOf)
import Interface.Catalog.Token (digitSeparator)
import Query.Export.Value (percentText)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/journal/journal-list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data JournalText
    = JournalLabel
    | NoEntriesYet
    | StatusText EntryStatus
    | ReversedBy Text
    | Reverses Text
    | TakesBack Text
    | Corrects Text
    | Adjusts Text
    | SummaryText Int Text Text
    | DetailTitle
    | EvidenceNone
    | EvidenceCount Int
    | EvidenceWaived
    | IdDetail Text
    | LineDetail Text Text Text Text Text Text Text Text Text
    | SideName Side
    | NoValue
    | JoinedSeparator
    | FilterLabel Text
    | EmptyFiltered
    | Approved Text
    deriving stock (Eq, Show)


journalText :: Language -> JournalText -> Text
journalText lang = \case
    JournalLabel -> label locale
    NoEntriesYet -> noEntriesYet locale
    StatusText Posted -> statusPosted locale
    StatusText Draft -> statusDraft locale
    ReversedBy e -> reversedBy locale e
    Reverses e -> reverses locale e
    TakesBack e -> takesBack locale e
    Corrects e -> corrects locale e
    Adjusts e -> adjusts locale e
    SummaryText n d c -> summary locale n d c
    DetailTitle -> detailTitle locale
    EvidenceNone -> evidenceNone locale
    EvidenceCount n -> evidenceCount locale n
    EvidenceWaived -> evidenceWaived locale
    IdDetail e -> idDetail locale e
    -- 生成関数のパラメータ順は名前順（account, amount, counterparty, department, due, memo, side, tax, taxAmount）
    LineDetail side account amount tax taxAmount department counterparty due memo ->
        lineDetail locale account amount counterparty department due memo side tax taxAmount
    SideName Debit -> sideDebit locale
    SideName Credit -> sideCredit locale
    NoValue -> noValue locale
    JoinedSeparator -> joinedSeparator locale
    FilterLabel q -> filterLabel locale q
    EmptyFiltered -> emptyFiltered locale
    Approved e -> approved locale e
    where
        locale = localeOf lang


-- | 仕訳帳の列の見出し（日付から状態まで）。
journalHeader :: Language -> [Text]
journalHeader lang =
    [ headerDate locale
    , headerDebitAccount locale
    , headerDebitAmount locale
    , headerCreditAccount locale
    , headerCreditAmount locale
    , headerCounterparty locale
    , headerDescription locale
    , headerTax locale
    , headerEvidence locale
    , headerStatus locale
    ]
    where
        locale = localeOf lang


-- | 税区分と税込・税抜の業務語。未設定は未設定と示す。
taxText :: Language -> Maybe LineTax -> Text
taxText lang = \case
    Nothing -> taxUnset locale
    Just lineTax ->
        treatment <> taxInclusiveMark
        where
            rate = maybe (taxUnconfirmedRate locale) percentText (taxRateOf lineTax)
            statedMark = case rateBasis <$> lineTaxRate lineTax of
                Just RateStated -> taxStated locale
                _ -> mempty
            treatment = case lineTaxTreatment lineTax of
                StandardRated -> taxStandard locale rate <> statedMark
                ReducedFood -> taxReducedFood locale rate <> statedMark
                ReducedNewspaper -> taxReducedNewspaper locale rate <> statedMark
                NonTaxable -> taxNonTaxable locale
                NotSubjectToTax -> taxNotSubject locale
                ExportExempt -> taxExportExempt locale
                TreatmentUnconfirmed -> taxUnconfirmedTreatment locale
            -- 税込・税抜は課税取引だけの区別。非課税・対象外・免税には付けない
            taxInclusiveMark
                | not (isTaxable (lineTaxTreatment lineTax)) = mempty
                | otherwise = case lineTaxInclusive lineTax of
                    Just True -> taxInclusive locale
                    Just False -> taxExclusive locale
                    Nothing -> taxUnconfirmedInclusive locale
    where
        locale = localeOf lang


-- | 明細の税額。消費税の記録がなければ未設定、確かめていなければ未確認と示し、0 円と示さない。
taxAmountText :: Language -> Maybe LineTax -> Maybe Integer -> Text
taxAmountText lang tax = \case
    Just amount -> taxAmountYen locale (groupDigits amount)
    Nothing
        | isNothing tax -> taxUnset locale
        | otherwise -> taxUnconfirmedAmount locale
    where
        locale = localeOf lang


-- | 相手方の登録番号と、その確認。税額を伴わない区分には示さない。
registrationText :: Language -> LineTax -> Maybe Text
registrationText lang tax
    | not (mayCarryTax (lineTaxTreatment tax)) = Nothing
    | otherwise = Just case lineTaxRegistration tax of
        RegistrationUnconfirmed -> registrationUnconfirmed locale
        RegistrationWritten number -> registrationWritten locale (registrationNumberText number)
        RegistrationConfirmed number on -> registrationConfirmed locale (T.show on) (registrationNumberText number)
        RegistrationAbsent on -> registrationAbsent locale (T.show on)
    where
        locale = localeOf lang


appTitle :: Text
appTitle = "owl"


-- | 帳簿を開いているときの題。
bookTitle :: Text -> Text
bookTitle name = appTitle <> " · " <> name


-- | 文の中に示す金額（桁を区切り、通貨を付ける）。表では列の見出しに単位を示し、'groupDigits' だけを使う。
moneyText :: Language -> Money -> Text
moneyText lang money = case currency money of
    JPY -> yenAmount (localeOf lang) (groupDigits (minor money))


-- | 3 桁ごとに区切る。
groupDigits :: Integer -> Text
groupDigits n
    | n < 0 = T.cons '-' (groupDigits (negate n))
    | otherwise =
        T.reverse (T.intercalate (T.singleton digitSeparator) (T.chunksOf 3 (T.reverse (T.show n))))
