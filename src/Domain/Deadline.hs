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
    , DeadlineContext (..)
    , DeadlineCommand (..)
    , DeadlineEvent (..)
    , DeadlineError (..)
    , commandOf
    , decide
    , applyEvent
    )
where

import Domain.Deadline.Completion
import Domain.Deadline.Derivation
import Domain.Deadline.Holiday
import Domain.Deadline.Rule
import Domain.Deadline.Types

