{- | 転記の可否を判断するドメインサービス（設計書 6.8.2）。

仕訳が自分自身について満たす規則（貸借一致）は 'validateBalance' としてエンティティが持つ。
ここで扱うのは、仕訳単体では判断できず、科目表・会計期間・帳簿の他の仕訳を読む必要がある規則である。
-}
module Domain.Ledger.PostingService
    ( PostingContext (..)
    , Occasion (..)
    , validatePosting
    , validatePostingLines
    , findUnassignedLines
    , validateNoActiveClearings
    , validateNoActiveAdjustments
    , validateNoScheduledReversal
    )
where

import Data.Time.Calendar (Day)
import GHC.Conc (par)

import Data.Map.Strict qualified as Map

import Domain.Book.Account
    ( AccountStatus (..)
    , ChartState
    , PostabilityStatus (..)
    , SubaccountRequirement (..)
    , axisRequirements
    , derivePostability
    , findAccount
    , findSubaccount
    , requirementFor
    , subaccountRequirement
    , subaccountStatus
    )
import Domain.Ledger.JournalEntry
import Domain.Management
    ( ManagementState
    , TagProblem (..)
    , isReversalWithdrawn
    , validateLineTagsOn
    )
import Domain.Management.Tags (Axis (..), AxisRequirement (..), hasAxisValue, tagCustom)
import Domain.Master.Counterparty
    ( CounterpartyProblem (..)
    , CounterpartyState
    , findCounterpartyProblem
    )
import Domain.Master.Office (OfficeState)
import Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.Id (Id, Kind (..), PolicyRef)
import Domain.Shared.Occasion


-- | 転記の検証に必要な他コンテキストの読み取り専用の情報（設計書 4.3 規則3）。
data PostingContext = PostingContext {
    chart :: ChartState
    , findPeriodOf :: Day -> PeriodLookupResult
    , openingDays :: [Day]
    -- ^ 期首残高を記録できる日（J11）
    , occasion :: Occasion
    , findActiveClearingsOnEntry :: EntryId -> [Id 'KClearing]
    -- ^ 仕訳の明細に充当している有効な消込（J10）。Ledger は Clearing に依存しないため関数として受け取る
    , policyOfDecision :: Id 'KDecision -> Maybe PolicyRef
    -- ^ 判断の適用日に、今適用される方針の版
    , counterparties :: CounterpartyState
    -- ^ 明細の取引先の参照先（MS4・J13）
    , management :: ManagementState
    -- ^ 分析軸・部門の状態（MG2・MG3・MG7）
    , offices :: OfficeState
    -- ^ 拠点の状態（MG3）
    }


{- | 確定してよいかを、違反をすべて集めて返す（J1〜J5, J7, J11, FR-JNL-013）。
承認済みの重複候補（@acks@）は重複として扱わない。
-}

{- | 有効な消込がある仕訳は取り消せない（J10, FR-CLR-014）。消込も含めて取り消すのは
"Domain.Correction" の判断だけで、単独の取消からは迂回できない。
-}
validateNoActiveClearings :: PostingContext -> EntryId -> [JournalError]
validateNoActiveClearings ctx e = case findActiveClearingsOnEntry ctx e of
    [] -> []
    cs -> [HasActiveClearings e cs]


-- | 有効な差額修正を持つ仕訳は単独で取り消せない（K4, FR-COR-012）。グループごと取り消すのは訂正（'Correct'）だけ。
validateNoActiveAdjustments :: LedgerState -> EntryId -> [JournalError]
validateNoActiveAdjustments ledger e = case activeAdjustments e ledger of
    [] -> []
    adjustments -> [HasActiveAdjustments e adjustments]


{- | 期首の取崩しを確定した仕訳は、取崩しを残したまま取り消せない（MG13）。
取り消すと、同じ額を二度戻すことになる。先に取崩しを取り消す。
-}
validateNoScheduledReversal :: LedgerState -> EntryId -> [JournalError]
validateNoScheduledReversal ledger e =
    [ HasScheduledReversal e (entryId takedown)
    | Just takedown <- [Map.lookup e (scheduledReversals ledger)]
    , entryStatus takedown == Posted
    ]


validatePosting :: PostingContext -> LedgerState -> JournalEntry -> [EntryId] -> [JournalError]
validatePosting ctx ledger e acks =
    filter (not . isTolerated ctx) $
        validatePostingLines ctx e
            <> reversalDateViolation
            <> amendmentDateViolation
            <> scheduledReversalViolation
            <> periodViolation
            <> openingViolation
            <> keyViolation
            <> duplicateViolation
    where
        -- 転記のたびに全件を調べないよう、比べる相手は会計日か転記キーから引く
        others = filter ((/= entryId e) . entryId)

        -- 反対仕訳は元仕訳より前の日付にできない（2 つの仕訳の関係）。
        reversalDateViolation = case origin e of
            ReversalOf t _ ->
                [ ReversalBeforeOriginal (accountingDate o)
                | Just o <- [findEntry t ledger]
                , accountingDate e < accountingDate o
                ]
            _ -> []

        -- 訂正・差額修正は元仕訳より前の日付にできない（K7）。
        amendmentDateViolation = case origin e of
            CorrectionOf t _ _ -> beforeRoot t
            AdjustmentOf t _ -> beforeRoot t
            _ -> []
        beforeRoot t =
            [ AmendmentBeforeOriginal (accountingDate o)
            | Just o <- [findEntry t ledger]
            , accountingDate e < accountingDate o
            ]

        -- 期首の取崩しは、効力のある元の仕訳の全額を、予定の日に取り崩す（MG12・MG13）。
        scheduledReversalViolation = case origin e of
            ScheduledReversalOf t -> case findEntry t ledger of
                Just original
                    | isActive original && not (isReversalWithdrawn t (management ctx)) ->
                        [ScheduledReversalDiffers t | not (e `takesBack` original)]
                _ -> [ScheduledReversalObsolete t]
            _ -> []

        periodViolation = case findPeriodOf ctx (accountingDate e) of
            NoFiscalYear -> [OutsideFiscalYears (accountingDate e)]
            InPeriod p Closed -> [PeriodClosed p]
            InPeriod _ Open -> []

        openingViolation
            | entryKind e /= Opening = []
            | otherwise =
                [OpeningNotOnFirstDay (accountingDate e) | accountingDate e `notElem` openingDays ctx]
                    <> take 1 [OpeningExists (entryId x) | x <- others (findActiveEntries ledger), entryKind x == Opening]

        keyViolation = case postingKey e of
            Nothing -> []
            Just k -> take 1 [DuplicatePostingKey k (entryId x) | x <- others (findActiveEntriesByKey k ledger)]

        -- 受信時の重複候補は統合後に調べる。ここで候補を集めてから捨てると、
        -- 同日の転記が増えるほど再生のたびに比較する組が二次的に増える。
        duplicateViolation = case (occasion ctx, origin e) of
            (Recording, Manual _) ->
                let
                    dups =
                        [ entryId x
                        | x <- others (findActiveEntriesOn (accountingDate e) ledger)
                        , hasSameEffect x e
                        , entryId x `notElem` acks
                        ]
                in
                    [PossibleDuplicate dups | not (null dups)]
            _ -> []


{- | 受け取った記録では断らない違反（eyrie の設計書 8.4）。必須化・使用の停止・閉鎖は過去の転記にさかのぼらず、
二重の記帳の疑いは統合した後に示す。登録のない参照は、並行しても生じないので断る。
-}
isTolerated :: PostingContext -> JournalError -> Bool
isTolerated ctx problem =
    occasion ctx == Receiving && case problem of
        RequiredSubaccountMissing _ _ -> True
        RequiredAxisMissing _ _ -> True
        AxisNotUsedOnLine _ _ -> True
        InactiveSubaccountOnLine _ _ -> True
        CounterpartyUnavailableOnLine _ _ InactiveCounterparty -> True
        _ -> False


{- | 明細の科目と補助科目（J4, A3, A9, J13）。

取消（反対仕訳）は元の明細を再現するので、後で無効化した補助科目と、後で必須にした科目の
補助科目のない明細をそのまま受理する（設定を過去の明細に遡及しない）。補助科目の親の一致は常に求める。
-}
validatePostingLines :: PostingContext -> JournalEntry -> [JournalError]
validatePostingLines ctx entry =
    validateBalance entry <> checkLines (journalLines entry)
    where
        -- 各行が参照するのは同じ転記前の状態だけ。貸借の検証は仕訳全体で一度行い、
        -- 各行の違反は評価の順序によらず明細番号順に連結する。小さな仕訳は逐次のまま。
        checkLines ls
            | null (drop 127 ls) = concatMap checkLine ls
            | otherwise =
                let
                    (batch, rest) = splitAt 512 ls
                    groups = blocks batch
                in
                    foldr par (concat groups <> checkLines rest) groups
        blocks [] = []
        blocks ls = let (chunk, rest) = splitAt 64 ls in concatMap checkLine chunk : blocks rest
        checkLine l =
            accountViolation l
                <> subaccountViolation l
                <> counterpartyViolation l
                <> tagViolation l
        chartState = chart ctx
        counterpartyViolation l =
            [ CounterpartyUnavailableOnLine (lineNo l) c problem
            | not reproduces
            , Just c <- [lineCounterparty l]
            , Just problem <- [findCounterpartyProblem c (counterparties ctx)]
            ]
        reproduces = reproducesOriginal entry
        -- MG2・MG3・MG7：必須の軸の欠落、使わない軸への割当、会計日に使えない値。
        -- 取消・取崩しは元の明細を再現するので、後から止めた値・必須化を遡及しない。
        tagViolation l
            | reproduces = []
            | otherwise = requirementViolation <> problemViolation
            where
                tags = lineTags l
                axes =
                    [OfficeAxis, DepartmentAxis]
                        <> map CustomAxis (Map.keys (tagCustom tags))
                        <> maybe
                            []
                            (Map.keys . axisRequirements)
                            (findAccount (lineAccount l) chartState)
                requirementViolation =
                    missingAxes chartState l
                        <> [ AxisNotUsedOnLine (lineNo l) axis
                           | axis <- dedup axes
                           , Just account <- [findAccount (lineAccount l) chartState]
                           , requirementFor axis account == AxisNotUsed
                           , hasAxisValue axis tags
                           ]
                problemViolation =
                    [ case problem of
                        OfficeProblem i -> OfficeUnavailableOnLine (lineNo l) i
                        DepartmentProblem i -> DepartmentUnavailableOnLine (lineNo l) i
                        DimensionValueProblem d v -> DimensionValueUnavailable (lineNo l) d v
                        TaxProblem -> InconsistentLineTax (lineNo l)
                    | problem <-
                        validateLineTagsOn
                            (occasion ctx)
                            (management ctx)
                            (offices ctx)
                            (accountingDate entry)
                            tags
                    ]
                dedup = Map.keys . Map.fromList . map (,())
        subaccountViolation l = case lineSubaccount l of
            Just s -> case findSubaccount (lineAccount l) s chartState of
                Nothing -> [SubaccountAccountMismatch (lineNo l) s (lineAccount l)]
                Just sub -> [InactiveSubaccountOnLine (lineNo l) s | not reproduces, subaccountStatus sub /= Active]
            Nothing -> [missing | not reproduces, missing <- missingSubaccount chartState l]
        accountViolation l = case derivePostability (lineAccount l) chartState of
            Postable -> []
            UnknownAccount -> [UnknownAccountOnLine (lineNo l) (lineAccount l)]
            IsAggregate -> [AggregateAccountOnLine (lineNo l) (lineAccount l)]
            IsInactive -> [InactiveAccountOnLine (lineNo l) (lineAccount l)]


{- | 今の科目の設定なら求める補助科目・分析軸の、指定のない明細（J13、MG2）。必須化は過去の明細にさかのぼらない
ので誤りではない。ほかの仕訳を写した仕訳は、写した元の方で示す。
-}
findUnassignedLines :: ChartState -> JournalEntry -> [JournalLine]
findUnassignedLines chartState entry
    | reproducesOriginal entry = []
    | otherwise =
        filter (not . null . (missingSubaccount chartState <> missingAxes chartState)) (journalLines entry)


missingSubaccount :: ChartState -> JournalLine -> [JournalError]
missingSubaccount chartState l =
    [ RequiredSubaccountMissing (lineNo l) (lineAccount l)
    | null (lineSubaccount l)
    , fmap subaccountRequirement (findAccount (lineAccount l) chartState) == Just Required
    ]


missingAxes :: ChartState -> JournalLine -> [JournalError]
missingAxes chartState l =
    [ RequiredAxisMissing (lineNo l) axis
    | Just account <- [findAccount (lineAccount l) chartState]
    , axis <- Map.keys (axisRequirements account)
    , requirementFor axis account == AxisRequired
    , not (hasAxisValue axis (lineTags l))
    ]
