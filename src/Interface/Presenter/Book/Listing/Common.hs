-- | 一覧と詳細に共通する表・項目・語
module Interface.Presenter.Book.Listing.Common
    ( say
    , table
    , tableOf
    , pairs
    , orNone
    , yen
    , yesNo
    , joinedText
    , accountText
    , itemKey
    , sideText
    , knownDay
    , rangeText
    , indented
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book
import Domain.Book.Account (AccountId, findAccount)
import Domain.Shared.Money (Money, minor)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Finance.FinanceList (FinanceText (SideName), financeText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Retro (spaceText)
import Interface.Presenter.Master.MasterList
import Interface.Presenter.Table (renderTable)
import Query.FinancialView

import Domain.Book.Account qualified as Account
import Domain.Fact qualified as Fact


say :: Language -> ListingText -> Text
say = listingText


-- | 表と件数。行がなければその旨だけを示す。
table :: Language -> [ListingText] -> [[Text]] -> [Text]
table lang header = tableOf lang (map (say lang) header)


tableOf :: Language -> [Text] -> [[Text]] -> [Text]
tableOf lang header = \case
    [] -> [say lang NoRows]
    rows -> renderTable header rows <> [say lang (RowCount (length rows))]


pairs :: Language -> [(ListingText, Text)] -> [Text]
pairs lang = map (\(label, value) -> say lang (Pair (say lang label) value))


orNone :: Language -> (a -> Text) -> Maybe a -> Text
orNone lang = maybe (say lang NoValue)


yen :: Money -> Text
yen = groupDigits . minor


yesNo :: Language -> Bool -> Text
yesNo lang b = say lang (if b then YesValue else NoAnswer)


joinedText :: [Text] -> Text
joinedText = T.intercalate columnGap


accountText :: BookState -> AccountId -> Text
accountText state i =
    maybe
        mempty
        (\a -> T.concat [Account.code a, nameSeparator, Account.name a])
        (findAccount i (bookChart state))


itemKey :: MasterItem -> Maybe Text
itemKey = \case
    OfficeItem i _ -> Just i
    DepartmentItem i _ -> Just i
    CounterpartyItem i _ -> Just i
    TemplateItem i _ _ -> Just i
    ContractItem i _ _ -> Just i
    DeadlineItem i _ -> Just i
    PaymentItem i _ -> Just i
    AccountItem _ -> Nothing


sideText :: Language -> BookLine -> Text
sideText lang = financeText lang . SideName . bookLineSide


knownDay :: Fact.KnownOn -> Text
knownDay = \case
    Fact.Declared day -> T.show day
    Fact.DefaultedToRecordedDay day -> T.show day


rangeText :: Language -> (Day, Day) -> Text
rangeText lang (from, to) = say lang (RangeNote (T.show from) (T.show to))


indented :: Int -> Text -> Text
indented depth value = T.replicate (2 * depth) spaceText <> value
