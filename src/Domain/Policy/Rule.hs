-- | 利用者定義の判断規則：条件・提案の雛形と、その自己検証（設計書 6.7.5、FR-DEC-013）。
module Domain.Policy.Rule
    ( Treatment (..)
    , RuleCondition (..)
    , RuleLineTemplate (..)
    , RuleOutcome (..)
    , DecisionRule (..)
    , RuleInput (..)
    , ProposedDecision (..)
    , RuleApplication (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId, Side (..), SubaccountId)
import Domain.Fact (FactContent (..), FactKind)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Money


data Treatment
    = Expense
    | CapitalizePPE
    | RecognizePayable
    | RecognizeReceivable
    | RecognizeRevenue
    | SettleOpenItem
    | TransferFunds
    | OwnerEquity
    | Borrow
    | Repay
    | NoEntry
    | Depreciate
    | Dispose
    | OtherTreatment Text
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 判断規則の条件（6.7.5）。'Nothing' の条件は限定しない。
汎用ルールエンジン（任意の式・スクリプト）は作らず、この宣言だけを扱う。
-}
data RuleCondition = RuleCondition {
    rcFactKind :: Maybe FactKind
    , rcCounterparty :: Maybe CounterpartyId
    , rcDescriptionContains :: Maybe Text
    , rcMinAmount :: Maybe Money
    , rcMaxAmount :: Maybe Money
    , rcSourceAccount :: Maybe AccountId
    -- ^ 観測元口座
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 明細の雛形。金額は事実の金額に割合を掛けて決まる（借方・貸方それぞれ合計 1）。
data RuleLineTemplate = RuleLineTemplate {
    rltAccount :: AccountId
    , rltSubaccount :: Maybe SubaccountId
    , rltSide :: Side
    , rltShare :: Rational
    }
    deriving stock (Data, Eq, Generic, Show)


data RuleOutcome = RuleOutcome {
    roTreatment :: Treatment
    , roLines :: [RuleLineTemplate]
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 利用者定義の判断規則（6.7.5、FR-DEC-013）。会計方針の版の一部であり、
追加・変更は方針の新しい版になる。
'drAutoConfirm' は利用者が明示的に有効化した印だが、提案の確定は行わない
（確定は利用者の確認による）。
-}
data DecisionRule = DecisionRule {
    drId :: Text
    , drVersion :: Int
    , drWhen :: RuleCondition
    , drPropose :: RuleOutcome
    , drAutoConfirm :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則を当てはめる入力。観測元口座は事実そのものにはないため、読み取り側が渡す。
data RuleInput = RuleInput {
    riFact :: FactContent
    , riSourceAccount :: Maybe AccountId
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則による提案。確定ではなく、利用者の確認を待つ。
data ProposedDecision = ProposedDecision {
    pdRuleId :: Text
    , pdRuleVersion :: Int
    , pdTreatment :: Treatment
    , pdLines :: [(AccountId, Maybe SubaccountId, Side, Money)]
    , pdAutoConfirm :: Bool
    , pdActor :: Actor
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 複数の規則が当てはまる場合は提案を作らず、利用者に選ばせる（6.7.5）。
data RuleApplication
    = NoRuleMatched
    | SingleProposal ProposedDecision
    | MultipleRulesMatched [Text]
    deriving stock (Data, Eq, Generic, Show)
