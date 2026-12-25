-- | 仕訳辞書の一覧（設計書 6.23.4）。
module Query.MasterView.Template
    ( TemplateLineRow (..)
    , JournalTemplateRow (..)
    , journalTemplateView
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Text (Text)

import Domain.Book.Account (AccountCode, ChartState, Side (..))
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Master.JournalTemplate (JournalTemplateId, JournalTemplateState)
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (minor, toMoney)

import Domain.Book.Account qualified as Account
import Domain.Master.JournalTemplate qualified as JournalTemplate


-- | 辞書の明細の型。科目・補助科目はコードで、取引先は識別子で示す（表示形式はプレゼンターが決める）。
data TemplateLineRow = TemplateLineRow {
    templateLineAccountCode :: AccountCode
    , templateLineAccountName :: Text
    , templateLineSubaccountCode :: Maybe AccountCode
    , templateLineCounterparty :: Maybe CounterpartyId
    , templateLineSide :: Side
    , templateLineAmount :: Maybe Integer
    }
    deriving stock (Eq, Show)


data JournalTemplateRow = JournalTemplateRow {
    journalTemplateRowId :: JournalTemplateId
    , journalTemplateRowName :: Text
    , journalTemplateRowSearchTerms :: [Text]
    , journalTemplateRowDescription :: Text
    , journalTemplateRowLines :: [TemplateLineRow]
    , journalTemplateRowActive :: Bool
    }
    deriving stock (Eq, Show)


-- | 仕訳辞書の一覧（名称順）。明細の科目名は今の科目表から引く。
journalTemplateView :: ChartState -> JournalTemplateState -> [JournalTemplateRow]
journalTemplateView chart =
    map toRow
        . sortOn (JournalTemplate.jtName . JournalTemplate.journalTemplateContent)
        . JournalTemplate.findAllJournalTemplates
    where
        toRow template =
            JournalTemplateRow
                (JournalTemplate.journalTemplateId template)
                (JournalTemplate.jtName content)
                (JournalTemplate.jtSearchTerms content)
                (JournalTemplate.jtDescription content)
                (map lineRow (toList (JournalTemplate.jtLines content)))
                (JournalTemplate.isActive template)
            where
                content = JournalTemplate.journalTemplateContent template
        lineRow line =
            TemplateLineRow
                (maybe (displayId (JournalTemplate.tlAccount line)) Account.code account)
                (maybe mempty Account.name account)
                ( Account.subaccountCode
                    <$> ( JournalTemplate.tlSubaccount line
                            >>= \sub -> Account.findSubaccount (JournalTemplate.tlAccount line) sub chart
                        )
                )
                (JournalTemplate.tlCounterparty line)
                (JournalTemplate.tlSide line)
                (minor . toMoney <$> JournalTemplate.tlAmount line)
            where
                account = Account.findAccount (JournalTemplate.tlAccount line) chart
