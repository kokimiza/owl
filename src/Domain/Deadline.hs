{- | 期限エンジン（設計書 6.27, FR-DLN-*）。

申告・納付・届出・契約更新などの期限を、帳簿の状態（納税者の課税期間ごとの
属性と契約台帳）から根拠付きで導出する読み取り専用のドメイン。完了記録だけは
イベントとして帳簿に残す（'DeadlineCommand'）。

法令上の期限日はコードに書かない。期限の規則は 'DeadlineRule' という
データとして入力され（'Domain.LegalRule' の規則データから
'deadlineRuleFromLegalRule' で供給する）、このモジュールは
「規則 × 属性 → 期限」の導出だけを行う。
個人事業者でも法人でも同じ導出を使い、対象の絞り込みは規則側が持つ。

休日による繰り延べは国税通則法第10条第2項（期限が日曜日、国民の祝日に関する
法律に規定する休日その他一般の休日又は政令で定める日に当たるときは、
これらの日の翌日をもってその期限とみなす）による。政令で定める日は
国税通則法施行令第2条第2項の土曜日と12月29日・30日・31日で、
1月2日・3日は一般の休日として扱う（国税庁・国税通則法基本通達第10条関係）。
祝日は内閣府公表の「国民の祝日」一覧（2024〜2027年分、2026-12-20確認）を
同梱し、範囲外の年は推測せず要確認として示す。契約系の期限は契約の定めに
よるため繰り延べない。
-}
module Domain.Deadline
    ( module Domain.Deadline.Types
    , DeadlineRule (..)
    , DeadlineSource (..)
    , DeadlineKey (..)
    , Deadline (..)
    , validateRule
    , japaneseHoliday
    , bankBusinessDay
    , deferDeadline
    , taxDeadlines
    , deriveTaxDeadlines
    , deriveContractDeadlines
    , deriveDeadlines
    , deadlineRuleFromLegalRule
    , DeadlineCompletion (..)
    , DeadlineCompletionState
    , emptyDeadlineCompletions
    , findCompletion
    , allCompletions
    , DeadlineContext (..)
    , DeadlineCommand (..)
    , DeadlineEvent (..)
    , DeadlineError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar
    ( Day
    , DayOfWeek (..)
    , addDays
    , addGregorianMonthsClip
    , dayOfWeek
    , fromGregorian
    , gregorianMonthLength
    , toGregorian
    )
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Contract
    ( Contract
    , ContractId
    , contractContent
    , contractId
    , contractPayment
    , contractTitle
    , isActiveOn
    , noticeDeadline
    , paymentAmount
    , paymentDaysBetween
    , terminatedOn
    )
import Domain.Deadline.Types
import Domain.LegalRule
    ( Applicability (..)
    , Condition (..)
    , ConsumptionTaxStatus
    , DeadlineValue (..)
    , LegalRule (..)
    , ReviewStatus
    , RuleValue (..)
    , Source (..)
    , TaxpayerType
    , ruleIdText
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Money (Money)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)
import Domain.Taxpayer.Profile
    ( PeriodProfile (..)
    , TaxPeriodId
    )

import Domain.LegalRule qualified as LegalRule


-- | 期限の規則。法令・制度に基づく値はここにデータとして入る。
data DeadlineRule = DeadlineRule {
    -- 規則の識別子（例：@income-tax.filing@）。根拠の表示に使う。
    ruleKey :: Text
    , ruleTitle :: Text
    , ruleCategory :: DeadlineCategory
    , ruleTaxpayers :: [TaxpayerType]
    -- ^ 対象の納税者の種類。空なら限定しない。
    , ruleConsumptionTax :: Maybe ConsumptionTaxStatus
    -- ^ 消費税の課税状態による限定。'Nothing' なら限定しない。
    , ruleOffset :: DueOffset
    , ruleUseFilingExtension :: Bool
    -- ^ 申告期限の延長（'profileFilingExtension'）を加えるか。
    , ruleDeferOnHoliday :: Bool
    -- ^ 休日に当たるとき翌日に繰り延べるか（国税通則法第10条第2項等）。
    , ruleNote :: Maybe Text
    -- ^ 適用の条件（例：中間申告の要否）。期限と一緒に示す。
    , ruleBasis :: Maybe Text
    -- ^ 根拠の条項（例：所得税法第120条第1項）。
    , ruleVersionNumber :: Maybe Int
    -- ^ 規則の版。根拠の表示に使う。
    , ruleReview :: Maybe ReviewStatus
    -- ^ 規則の確認状態。下書きの規則による期限は要確認として示す。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 期限の根拠。なぜその期限が自分に当てはまるかを示す。
data DeadlineSource
    = FromTaxRule Text TaxPeriodId
    | FromContract ContractId
    deriving stock (Data, Eq, Generic, Show)


{- | 期限の同一性。完了記録の鍵にする。

税務系は規則と課税期間で決まり、繰り延べで日が動いても変わらない。
契約系は契約・区分・元の期限日で決まる（支払予定の回を区別する）。
-}
data DeadlineKey
    = TaxDeadlineKey Text TaxPeriodId
    | ContractDeadlineKey ContractId DeadlineCategory Day
    deriving stock (Data, Eq, Generic, Ord, Show)


data Deadline = Deadline {
    deadlineKey :: DeadlineKey
    , deadlineDueOn :: Day
    -- ^ 実際の期限日（繰り延べ後）。
    , deadlineOriginalDueOn :: Day
    -- ^ 繰り延べ前の期限日。繰り延べがなければ 'deadlineDueOn' と同じ。
    , deadlineTitle :: Text
    , deadlineCategory :: DeadlineCategory
    , deadlineSource :: DeadlineSource
    , deadlineAmount :: Maybe Money
    -- ^ 契約の支払予定など、金額が分かる場合。
    , deadlineNote :: Maybe Text
    -- ^ 適用の条件など、期限と一緒に示す注記。
    , deadlineBasis :: Maybe Text
    -- ^ 根拠の条項。
    , deadlineRuleVersion :: Maybe Int
    , deadlineRuleReview :: Maybe ReviewStatus
    , deadlineDeferralUncertain :: Bool
    -- ^ 祝日データの範囲外で、繰り延べの要否を確定できない。
    , deadlineCompletedOn :: Maybe Day
    -- ^ 完了記録がある場合の完了日。導出では 'Nothing' で、読み取り側が付ける。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則データの自己検証。空の識別子・題名と使えないずらしを拒否する。
validateRule :: DeadlineRule -> [Text]
validateRule rule =
    ["規則の識別子が空" | T.null (T.strip (ruleKey rule))]
        <> ["規則の題名が空" | T.null (T.strip (ruleTitle rule))]
        <> ["期限のずらしが使えない" | not (validDueOffset (ruleOffset rule))]
        <> ["規則の注記が空" | maybe False (T.null . T.strip) (ruleNote rule)]


{- | 国民の祝日・休日か。内閣府公表の一覧（2024〜2027年分）で判定し、
範囲外の年は 'Nothing'（分からないものは分からないと返す）。
-}
japaneseHoliday :: Day -> Maybe Bool
japaneseHoliday day = case toGregorian day of
    (year, _, _)
        | year `elem` [2024 .. 2027] -> Just (day `Set.member` bundledHolidays)
        | otherwise -> Nothing


{- | 銀行の営業日か。返済の期日を動かすかの判定に使う。
休日は日曜（銀行法第15条第1項）と、国民の祝日・12月31日から1月3日まで・土曜（銀行法施行令第5条第1項。
e-Gov 法令検索、2026-12-25確認）。祝日の一覧にない年の平日は 'Nothing'。
営業所ごとに告示・承認された休日（同条第2項）は含まない。
-}
bankBusinessDay :: Day -> Maybe Bool
bankBusinessDay day
    | dayOfWeek day `elem` [Saturday, Sunday] || aroundNewYear = Just False
    | otherwise = not <$> japaneseHoliday day
    where
        aroundNewYear = case toGregorian day of
            (_, 12, dom) -> dom == 31
            (_, 1, dom) -> dom <= 3
            _ -> False


-- | 内閣府「国民の祝日」一覧（syukujitsu.csv、2026-12-20確認）の2024〜2027年分。
bundledHolidays :: Set Day
bundledHolidays =
    Set.fromList
        [ fromGregorian year month dom
        | (year, days) <-
            [
                ( 2024
                ,
                    [ (1, 1)
                    , (1, 8)
                    , (2, 11)
                    , (2, 12)
                    , (2, 23)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 15)
                    , (8, 11)
                    , (8, 12)
                    , (9, 16)
                    , (9, 22)
                    , (9, 23)
                    , (10, 14)
                    , (11, 3)
                    , (11, 4)
                    , (11, 23)
                    ]
                )
            ,
                ( 2025
                ,
                    [ (1, 1)
                    , (1, 13)
                    , (2, 11)
                    , (2, 23)
                    , (2, 24)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 21)
                    , (8, 11)
                    , (9, 15)
                    , (9, 23)
                    , (10, 13)
                    , (11, 3)
                    , (11, 23)
                    , (11, 24)
                    ]
                )
            ,
                ( 2026
                ,
                    [ (1, 1)
                    , (1, 12)
                    , (2, 11)
                    , (2, 23)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 20)
                    , (8, 11)
                    , (9, 21)
                    , (9, 22)
                    , (9, 23)
                    , (10, 12)
                    , (11, 3)
                    , (11, 23)
                    ]
                )
            ,
                ( 2027
                ,
                    [ (1, 1)
                    , (1, 11)
                    , (2, 11)
                    , (2, 23)
                    , (3, 21)
                    , (3, 22)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (7, 19)
                    , (8, 11)
                    , (9, 20)
                    , (9, 23)
                    , (10, 11)
                    , (11, 3)
                    , (11, 23)
                    ]
                )
            ]
        , (month, dom) <- days
        ]


{- | 休日に当たる期限を翌日へ繰り延べる（国税通則法第10条第2項等）。
返り値の真偽は、祝日データの範囲外で繰り延べの要否を確定できないか。
-}
deferDeadline :: Day -> (Day, Bool)
deferDeadline = go False
    where
        go uncertain day
            | isDeferralDay day = go (uncertain || isNothing (japaneseHoliday day)) (addDays 1 day)
            | otherwise = (day, uncertain || isNothing (japaneseHoliday day))
        isDeferralDay day =
            dayOfWeek day `elem` [Saturday, Sunday]
                || japaneseHoliday day == Just True
                || case toGregorian day of
                    (_, 12, dom) -> dom >= 29
                    (_, 1, dom) -> dom <= 3
                    _ -> False


monthEndOf :: Day -> Day
monthEndOf day = fromGregorian y m (gregorianMonthLength y m)
    where
        (y, m, _) = toGregorian day


dueOn :: DeadlineRule -> PeriodProfile -> Day
dueOn rule profile = case ruleOffset rule of
    MonthsAfterPeriodEnd n -> monthEndOf (addGregorianMonthsClip (toInteger (n + extension)) (rangeEnd range))
    FixedDayAfterPeriodEnd n dom ->
        let
            shifted = addGregorianMonthsClip (toInteger (n + extension)) (rangeEnd range)
            (y, m, _) = toGregorian shifted
        in
            fromGregorian y m (min dom (gregorianMonthLength y m))
    DaysAfterPeriodEnd n -> addDays (toInteger n) (rangeEnd range)
    MonthsAfterPeriodStart n -> monthEndOf (addGregorianMonthsClip (toInteger n) (rangeStart range))
    where
        range = profileRange profile
        extension = if ruleUseFilingExtension rule then profileFilingExtension profile else 0


ruleAppliesTo :: DeadlineRule -> PeriodProfile -> Bool
ruleAppliesTo rule profile =
    (null (ruleTaxpayers rule) || profileTaxpayerType profile `elem` ruleTaxpayers rule)
        && maybe True (== profileConsumptionTax profile) (ruleConsumptionTax rule)


{- | 課税期間ごとの属性と規則から税務系の期限を導出する。
期間 [from, end] に入る期限だけを、期限日の順に返す。
期間の判定は繰り延べ後の実際の期限日で行う。
-}
deriveTaxDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Deadline]
deriveTaxDeadlines from end rules profiles =
    filter (\d -> from <= deadlineDueOn d && deadlineDueOn d <= end) (taxDeadlines rules profiles)


-- | 課税期間ごとの属性と規則から導出できる、すべての税務系の期限（期限日の順）。規則と属性の組ごとに一つ。
taxDeadlines :: [DeadlineRule] -> [PeriodProfile] -> [Deadline]
taxDeadlines rules profiles =
    sortOn
        deadlineDueOn
        [ Deadline {
            deadlineKey = TaxDeadlineKey (ruleKey rule) (profilePeriod profile)
            , deadlineDueOn = due
            , deadlineOriginalDueOn = original
            , deadlineTitle = ruleTitle rule
            , deadlineCategory = ruleCategory rule
            , deadlineSource = FromTaxRule (ruleKey rule) (profilePeriod profile)
            , deadlineAmount = Nothing
            , deadlineNote = ruleNote rule
            , deadlineBasis = ruleBasis rule
            , deadlineRuleVersion = ruleVersionNumber rule
            , deadlineRuleReview = ruleReview rule
            , deadlineDeferralUncertain = uncertain
            , deadlineCompletedOn = Nothing
            }
        | rule <- rules
        , null (validateRule rule)
        , profile <- profiles
        , ruleAppliesTo rule profile
        , let
            original = dueOn rule profile
            (due, uncertain) =
                if ruleDeferOnHoliday rule then deferDeadline original else (original, False)
        ]


{- | 契約台帳から、解約・更新の申出期限と支払予定日を導出する。
解約済みの契約からは導出しない。繰り延べはしない（契約の定めによる）。
-}
deriveContractDeadlines :: Day -> Day -> [Contract] -> [Deadline]
deriveContractDeadlines from end contracts =
    sortOn deadlineDueOn (noticeDeadlines <> paymentDeadlines)
    where
        live = filter (maybe True (from <) . terminatedOn) contracts
        base c due category amount =
            Deadline {
                deadlineKey = ContractDeadlineKey (contractId c) category due
                , deadlineDueOn = due
                , deadlineOriginalDueOn = due
                , deadlineTitle = contractTitle (contractContent c)
                , deadlineCategory = category
                , deadlineSource = FromContract (contractId c)
                , deadlineAmount = amount
                , deadlineNote = Nothing
                , deadlineBasis = Nothing
                , deadlineRuleVersion = Nothing
                , deadlineRuleReview = Nothing
                , deadlineDeferralUncertain = False
                , deadlineCompletedOn = Nothing
                }
        noticeDeadlines =
            [ base c due ContractNotice Nothing
            | c <- live
            , Just due <- [noticeDeadline c]
            , from <= due && due <= end
            , isActiveOn due c
            ]
        paymentDeadlines =
            [ base c due ContractPayment (fmap paymentAmount (contractPayment (contractContent c)))
            | c <- live
            , due <- paymentDaysBetween from end c
            ]


-- | 税務系と契約系を合わせて期限日の順に返す。
deriveDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Contract] -> [Deadline]
deriveDeadlines from end rules profiles contracts =
    sortOn
        deadlineDueOn
        (deriveTaxDeadlines from end rules profiles <> deriveContractDeadlines from end contracts)


{- | 法令の規則データから期限の規則を供給する。期限の値を持たない規則は 'Nothing'。
適用期間の判定は、課税期間の末日が適用期間に入るかで行うため、ここではしない
（呼び出し側が課税期間ごとに絞る。'Domain.Book.Context.deadlineRuleSets'）。
-}
deadlineRuleFromLegalRule :: LegalRule -> Maybe DeadlineRule
deadlineRuleFromLegalRule rule = case value rule of
    DeadlinePeriod v ->
        Just
            DeadlineRule {
                ruleKey = ruleIdText (ruleId rule)
                , ruleTitle = maybe (ruleIdText (ruleId rule)) id (ruleName rule)
                , ruleCategory = deadlineValueCategory v
                , ruleTaxpayers = forTaxpayers (appliesTo rule)
                , ruleConsumptionTax = forConsumptionTax (appliesTo rule)
                , ruleOffset = deadlineValueOffset v
                , ruleUseFilingExtension = deadlineValueUseExtension v
                , ruleDeferOnHoliday = deadlineValueDeferOnHoliday v
                , ruleNote = noteOf (preconditions rule)
                , ruleBasis = Just (provision (source rule))
                , ruleVersionNumber = Just (LegalRule.ruleVersionNumber (ruleVersion rule))
                , ruleReview = Just (review rule)
                }
    _ -> Nothing
    where
        noteOf [] = Nothing
        noteOf conditions = Just (T.intercalate "、" [text | Condition text <- conditions])


-- | 期限の完了記録（申告・納付・支払いを済ませたこと）。
data DeadlineCompletion = DeadlineCompletion {
    completionKey :: DeadlineKey
    , completionOn :: Day
    , completionNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


newtype DeadlineCompletionState = DeadlineCompletionState (Map DeadlineKey DeadlineCompletion)
    deriving stock (Data, Eq, Generic, Show)


emptyDeadlineCompletions :: DeadlineCompletionState
emptyDeadlineCompletions = DeadlineCompletionState Map.empty


findCompletion :: DeadlineKey -> DeadlineCompletionState -> Maybe DeadlineCompletion
findCompletion key (DeadlineCompletionState m) = Map.lookup key m


allCompletions :: DeadlineCompletionState -> [DeadlineCompletion]
allCompletions (DeadlineCompletionState m) = Map.elems m


data DeadlineCommand
    = CompleteDeadline DeadlineKey Day (Maybe Text)
    | ReopenDeadline DeadlineKey Reason
    deriving stock (Data, Eq, Generic, Show)


data DeadlineEvent
    = DeadlineCompleted {completedDeadline :: DeadlineKey, completedDay :: Day, completedNote :: Maybe Text}
    | DeadlineReopened DeadlineKey Reason
    deriving stock (Data, Eq, Generic, Show)


data DeadlineError
    = DeadlineAlreadyCompleted DeadlineKey
    | DeadlineNotCompleted DeadlineKey
    | BlankDeadlineNote
    | -- | 帳簿の属性・採用した規則・契約台帳から導出できない期限
      UnknownDeadline DeadlineKey
    deriving stock (Data, Eq, Generic, Show)


{- | 期限の判断に要る、帳簿のほかの集約からの事実：帳簿から導出できる期限か。
完了を記録できるのは導出できる期限だけ。
-}
newtype DeadlineContext = DeadlineContext {isDerivableDeadline :: DeadlineKey -> Bool}


decide
    :: DeadlineContext
    -> DeadlineCommand
    -> DeadlineCompletionState
    -> Either [DeadlineError] [DeadlineEvent]
decide context command state = case command of
    CompleteDeadline key on note ->
        toEither $
            [DeadlineCompleted key on note]
                <$ ( check (isDerivableDeadline context key) (UnknownDeadline key)
                        *> check (isNothing (findCompletion key state)) (DeadlineAlreadyCompleted key)
                        *> check (maybe True (not . T.null . T.strip) note) BlankDeadlineNote
                   )
    ReopenDeadline key reason ->
        toEither $
            [DeadlineReopened key reason]
                <$ check (maybe False (const True) (findCompletion key state)) (DeadlineNotCompleted key)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: DeadlineCompletionState -> DeadlineEvent -> DeadlineCompletionState
applyEvent (DeadlineCompletionState m) = \case
    DeadlineCompleted key on note ->
        DeadlineCompletionState (Map.insert key (DeadlineCompletion key on note) m)
    DeadlineReopened key _ -> DeadlineCompletionState (Map.delete key m)
