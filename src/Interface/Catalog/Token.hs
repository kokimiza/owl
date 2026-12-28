{- | 入力欄で使う語（言語によらない）と、入力欄の初期値。

画面の言語を変えても、入力する語は変わらない（記録の手順を言語に依存させない）。
-}
module Interface.Catalog.Token
    ( yesNoTokens
    , isApproval
    , defaultPeerListen
    , factKindTokens
    , treatmentTokens
    , entityKindTokens
    , roleTokens
    , sideTokens
    , taxTreatmentTokens
    , assignmentSign
    , axisTokens
    , axisRequirementTokens
    , taxInclusiveTokens
    , contractKindTokens
    , RenewalChoice (..)
    , renewalTokens
    , defaultContractKind
    , defaultRenewal
    , transactionLineSeparator
    , transactionFieldSeparator
    , templateLineSeparator
    , templateFieldSeparator
    , amountAssignmentSeparator
    , spaceSeparator
    , defaultRoles
    , defaultFactKind
    , defaultTreatment
    , defaultEntityKind
    , defaultCurrency
    , defaultActorName
    , defaultTimeZone
    , clockFormat
    , defaultPost
    , defaultCancelClearings
    , tokenOf
    , tokensOf
    , listSeparator
    , hyphen
    , digitSeparator
    , plusSign
    , minusSign
    , percentSign
    , decimalPoint
    , japaneseListSeparator
    , fullWidthColon
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Input (AxisRequest (..))
import Domain.Book.Account (Side (..))
import Domain.Book.Settings (EntityKind (..))
import Domain.Contract (ContractKind (..))
import Domain.Fact (FactKind (..))
import Domain.Management.Tags
    ( AxisRequirement (..)
    , TaxTreatment (..)
    )
import Domain.Master.Counterparty (CounterpartyRole (..))
import Domain.Policy (Treatment (..))


-- | 時刻の表示（時:分）。
clockFormat :: String
clockFormat = "%H:%M"


-- | 「はい」と読めない答えを同意として扱わない（J10 の明示的な要求など）。
yesNoTokens :: [(Text, Bool)]
yesNoTokens = [("はい", True), ("いいえ", False)]


-- | 端末の参加を承認する答えか（問い合わせの @[y/N]@ に合わせる）。これ以外は承認しない。
isApproval :: Text -> Bool
isApproval answer = T.toLower (T.strip answer) `elem` ["y", "yes", "はい"]


-- | 端末の招待で待ち受ける既定のアドレス。
defaultPeerListen :: Text
defaultPeerListen = "0.0.0.0:4433"


factKindTokens :: [(Text, FactKind)]
factKindTokens =
    [ ("売上", Sale)
    , ("仕入", Purchase)
    , ("入金", Receipt)
    , ("支払", Payment)
    , ("資産取得", ResourceAcquisition)
    , ("資産処分", ResourceDisposal)
    , ("借入", Borrowing)
    , ("返済", Repayment)
    , ("振替", Transfer)
    , ("出資", CapitalContribution)
    , ("事業主元入", OwnerContribution)
    , ("事業主引出", OwnerDrawing)
    , ("返品", Return)
    , ("返金", Refund)
    ]


treatmentTokens :: [(Text, Treatment)]
treatmentTokens =
    [ ("費用計上", Expense)
    , ("有形固定資産計上", CapitalizePPE)
    , ("未払金計上", RecognizePayable)
    , ("未収金計上", RecognizeReceivable)
    , ("収益計上", RecognizeRevenue)
    , ("債権債務の決済", SettleOpenItem)
    , ("資金移動", TransferFunds)
    , ("純資産", OwnerEquity)
    , ("借入計上", Borrow)
    , ("返済計上", Repay)
    , ("仕訳なし", NoEntry)
    , ("減価償却", Depreciate)
    , ("除却", Dispose)
    ]


entityKindTokens :: [(Text, EntityKind)]
entityKindTokens = [("個人事業主", SoleProprietor), ("法人", Corporation), ("個人", Individual)]


-- | 取引先の区分（FR-MST-004。複数のときは 'listSeparator' で区切る）。
roleTokens :: [(Text, CounterpartyRole)]
roleTokens = [("得意先", Customer), ("仕入先", Supplier), ("その他", Other)]


defaultRoles :: [CounterpartyRole]
defaultRoles = [Supplier]


-- | 仕訳辞書の明細の貸借（FR-MST-005）。
sideTokens :: [(Text, Side)]
sideTokens = [("借方", Debit), ("貸方", Credit)]


-- | 明細の消費税区分。後ろに税率を付けられる（例：@軽減（飲食料品）8%@）。省けば取引日の規則から選ぶ。
taxTreatmentTokens :: [(Text, TaxTreatment)]
taxTreatmentTokens =
    [ ("標準税率", StandardRated)
    , ("軽減（飲食料品）", ReducedFood)
    , ("軽減（新聞）", ReducedNewspaper)
    , ("非課税", NonTaxable)
    , ("不課税", NotSubjectToTax)
    , ("輸出免税", ExportExempt)
    , ("未確認", TreatmentUnconfirmed)
    ]


-- | 明細金額が税込か税抜か。
taxInclusiveTokens :: [(Text, Maybe Bool)]
taxInclusiveTokens = [("税込", Just True), ("税抜", Just False), ("未確認", Nothing)]


-- | 取引の仕訳明細表で明細を分ける区切り。
transactionLineSeparator :: Char
transactionLineSeparator = ';'


-- | 取引の仕訳明細表で列を分ける区切り。
transactionFieldSeparator :: Char
transactionFieldSeparator = '|'


-- | 仕訳辞書の明細を一つの欄に並べるときの区切り。
templateLineSeparator :: Char
templateLineSeparator = ';'


-- | 仕訳辞書の明細の中で、科目・補助科目・貸借・金額・取引先を分ける区切り。
templateFieldSeparator :: Char
templateFieldSeparator = ':'


-- | 展開のときに明細番号と金額を結ぶ区切り（@2=5000@）。
amountAssignmentSeparator :: Char
amountAssignmentSeparator = '='


-- | 軸と値を結ぶ記号（@dept=営業@）。
assignmentSign :: Text
assignmentSign = "="


-- | 標準の軸の語。ほかの語は、利用者の分析軸の名前として読む。
axisTokens :: [(Text, AxisRequest)]
axisTokens = [("office", OfficeAxisRequest), ("dept", DepartmentAxisRequest)]


-- | 勘定科目ごとの、軸の要否の語。
axisRequirementTokens :: [(Text, AxisRequirement)]
axisRequirementTokens = [("required", AxisRequired), ("optional", AxisOptional), ("unused", AxisNotUsed)]


-- | 区切りの後に置く空白。
spaceSeparator :: Text
spaceSeparator = " "


-- | 一つの欄に複数の語を書くときの区切り。
listSeparator :: Char
listSeparator = ','


-- | UUID の区切り（末尾の省略形を比べるときに除く）。
hyphen :: Text
hyphen = "-"


-- | 複数の値の語（'listSeparator' と空白で区切る）。
tokensOf :: Eq a => [(Text, a)] -> [a] -> Text
tokensOf table = T.intercalate (T.pack [listSeparator, ' ']) . map (tokenOf table)


-- | 表の中の値の語。表になければ空。
tokenOf :: Eq a => [(Text, a)] -> a -> Text
tokenOf table value = maybe mempty fst (lookupValue table)
    where
        lookupValue = foldr (\entry rest -> if snd entry == value then Just entry else rest) Nothing


defaultFactKind :: FactKind
defaultFactKind = Purchase


defaultTreatment :: Treatment
defaultTreatment = Expense


defaultEntityKind :: EntityKind
defaultEntityKind = Corporation


defaultCurrency :: Text
defaultCurrency = "JPY"


-- | 行為者名が環境から取れないときの既定値（言語によらない）。
defaultActorName :: Text
defaultActorName = "owner"


defaultTimeZone :: Text
defaultTimeZone = "Asia/Tokyo"


-- | 記録した仕訳はまず下書きにし、確認と承認を経て確定する。
defaultPost :: Bool
defaultPost = False


-- | 消込は明示しない限り取り消さない（J10）。
defaultCancelClearings :: Bool
defaultCancelClearings = False


-- | 金額の桁区切り（入力でも表示でも同じ）。
digitSeparator :: Char
digitSeparator = ','


-- | 正の差異に付ける符号。
plusSign :: Text
plusSign = "+"


-- | 負の値に付ける符号。
minusSign :: Text
minusSign = "-"


-- | 比率の単位。
percentSign :: Text
percentSign = "%"


-- | 小数の区切り。
decimalPoint :: Text
decimalPoint = "."


-- | 日本語の列挙の区切り。
japaneseListSeparator :: Text
japaneseListSeparator = "・"


-- | ラベルと値の区切り。
fullWidthColon :: Text
fullWidthColon = "："


-- | 契約の種類の入力語。
contractKindTokens :: [(Text, ContractKind)]
contractKindTokens =
    [ ("賃貸借", LeaseContract)
    , ("サブスクリプション", SubscriptionContract)
    , ("保険", InsuranceContract)
    , ("借入", LoanContract)
    , ("業務委託", ServiceContract)
    , ("その他", OtherContract)
    ]


defaultContractKind :: Text
defaultContractKind = "その他"


-- | 更新条件の入力語。自動更新の月数は別の欄で受ける。
data RenewalChoice = RenewalNone | RenewalManual | RenewalAuto
    deriving stock (Bounded, Enum, Eq, Ord, Show)


renewalTokens :: [(Text, RenewalChoice)]
renewalTokens =
    [ ("なし", RenewalNone)
    , ("手続き", RenewalManual)
    , ("自動", RenewalAuto)
    ]


defaultRenewal :: Text
defaultRenewal = "なし"
