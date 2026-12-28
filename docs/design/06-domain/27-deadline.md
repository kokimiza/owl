# 6.27. Deadline（期限エンジン）

申告・納付・届出・契約更新などの期限を、帳簿の状態（納税者の課税期間ごとの属性と契約台帳）から根拠付きで導出するドメイン。導出は読み取り専用で、完了記録だけをイベントとして帳簿に残す。要件は 8.26（FR-DLN-*）。

## 6.27.1. 方針

- 法令上の期限日はコードに書かない。期限の規則は `DeadlineRule` というデータとして入力され、このモジュールは「規則 × 属性 → 期限」の導出だけを行う。供給元は LegalRule（6.19）の規則データ（`deadlineRuleFromLegalRule`）。
- 個人事業者でも法人でも同じ導出を使う。対象の絞り込み（納税者の種類・消費税の課税状態）は規則側が持つ。
- すべての期限は根拠（`DeadlineSource`：規則の識別子と課税期間、または契約）と、税務系では条項・規則の版・確認状態・適用条件を持つ。「なぜ自分が対象か」を説明できることが目的。下書き規則による期限は要確認として示し、専門家の保証のように表現しない。
- 税務系の規則は、課税期間の属性が指す規則の組（`profileRules`）を帳簿が採用している場合だけ供給する。未採用なら税務の期限は出さず、足りない組の版と対処を示す（黙って別の版で代用しない）。規則の適用期間は、課税期間の末日が適用期間に入るかで判定する。

## 6.27.2. 型

```haskell
data DeadlineCategory = TaxFiling | TaxPayment | Notification
                      | ContractNotice | ContractPayment | OtherDeadline

data DueOffset = MonthsAfterPeriodEnd Int      -- 期間末日の n か月後の月の末日
               | FixedDayAfterPeriodEnd Int Int -- 期間末日の属する月の n か月後の月の d 日（月末に寄せる）
               | DaysAfterPeriodEnd Int        -- 期間末日の n 日後
               | MonthsAfterPeriodStart Int    -- 期間開始日の属する月の n か月後の月の末日

data DeadlineRule = DeadlineRule
  { ruleKey :: Text, ruleTitle :: Text, ruleCategory :: DeadlineCategory
  , ruleTaxpayers :: [TaxpayerType]                    -- 空なら限定しない（事業をしていない個人を除く。6.18.4）
  , ruleConsumptionTax :: Maybe ConsumptionTaxStatus
  , ruleOffset :: DueOffset
  , ruleUseFilingExtension :: Bool                     -- 申告期限の延長を加えるか
  , ruleDeferOnHoliday :: Bool                         -- 休日に当たるとき繰り延べるか
  , ruleNote :: Maybe Text                             -- 適用条件
  , ruleBasis :: Maybe Text                            -- 根拠の条項
  , ruleVersionNumber :: Maybe Int, ruleReview :: Maybe ReviewStatus }

data DeadlineKey = TaxDeadlineKey Text TaxPeriodId
                 | ContractDeadlineKey ContractId DeadlineCategory Day
  -- 完了記録の鍵。税務系は規則と課税期間（繰り延べで動いても不変）、
  -- 契約系は契約・区分・元の期限日。

data Deadline = Deadline
  { deadlineKey :: DeadlineKey
  , deadlineDueOn :: Day, deadlineOriginalDueOn :: Day  -- 繰り延べ後と本来の日
  , deadlineTitle :: Text, deadlineCategory :: DeadlineCategory
  , deadlineSource :: DeadlineSource, deadlineAmount :: Maybe Money
  , deadlineNote :: Maybe Text, deadlineBasis :: Maybe Text
  , deadlineRuleVersion :: Maybe Int, deadlineRuleReview :: Maybe ReviewStatus
  , deadlineDeferralUncertain :: Bool   -- 祝日データの範囲外で要確認
  , deadlineCompletedOn :: Maybe Day }
```

## 6.27.3. 導出

- `deriveTaxDeadlines`：規則と課税期間ごとの属性から。申告期限の延長月数（`profileFilingExtension`）は規則が指定した場合だけ加える。期間の判定は繰り延べ後の実際の期限日で行う。
- `deriveContractDeadlines`：契約台帳から解約・更新の申出期限と支払予定日。解約済みの契約からは導出しない。繰り延べはしない（契約の定めによる）。
- `taxDeadlines`：規則と属性の組ごとの、期間で区切らないすべての税務系の期限。`deriveTaxDeadlines` はこれを期間で絞る。
- `Domain.Book.Context.deadlineRuleSets`：課税期間の属性ごとに、帳簿が採用した規則の組から、課税期間の末日に効力のある期限の規則を供給する。属性が指す組を採用していなければ、その版を返す（黙って別の版で代用しない）。帳簿の状態から期限を導くのはこの関数だけで、書き込み側（完了記録の判断）と読み取り側（一覧）が同じものを使う。
- `deriveDeadlines` / `Query.DeadlineView.deadlineView`：合わせて期限日の順に返し、完了記録と、未採用の規則の組・納税者の有無を添える。
- 不正な規則データ（空の識別子・題名、使えないずらし）は導出に使わない（`validateRule`）。

## 6.27.4. 休日による繰り延べ

国税通則法第10条第2項：国税に関する法律に定める申告・申請・請求・届出その他書類の提出・通知・納付・徴収に関する期限が、日曜日、国民の祝日に関する法律に規定する休日その他一般の休日、政令で定める日に当たるときは、これらの日の翌日をもってその期限とみなす。政令で定める日は国税通則法施行令第2条第2項の土曜日と12月29日・30日・31日。1月2日・3日は一般の休日として扱う（国税庁・国税通則法基本通達第10条関係）。連続する休日は順次繰り下がる。

祝日は内閣府公表の「国民の祝日」一覧（2024〜2027年分、2026-12-20確認）を同梱データとして持ち、振替休日・国民の休日も含む。春分・秋分の日は官報の暦要項で決まるため計算式で作らず、範囲外の年（2028年以降）は推測せず、繰り延べの要否を要確認として示す（`deadlineDeferralUncertain`）。繰り延べるかどうかは規則が持つ（`ruleDeferOnHoliday`）。同梱の税務規則では真、契約系では適用しない。

出典（2026-12-20確認）：国税通則法（昭和三十七年法律第六十六号）第10条第2項 `https://laws.e-gov.go.jp/law/337AC0000000066`、国民の祝日に関する法律（昭和二十三年法律第百七十八号）第3条 `https://laws.e-gov.go.jp/law/323AC1000000178`、内閣府「国民の祝日」一覧 `https://www8.cao.go.jp/chosei/shukujitsu/syukujitsu.csv`。

## 6.27.5. 同梱する期限の規則

`rules/jp` に法令の規則データとして同梱し（組の版 `jp-2026.19`）、`owl deadlines adopt-rules` で帳簿へ採用する。いずれも一次資料で確認済み（確認日 2026-12-20）で、条項と出典は各規則ファイルに残す。

| 規則 | 対象 | 期限 | 根拠 |
| --- | --- | --- | --- |
| `income-tax.filing` / `income-tax.payment` | 個人 | 翌年3月15日 | 所得税法第120条第1項・第128条 |
| `consumption-tax.filing.individual` / `.payment.individual` | 個人・課税事業者 | 翌年3月31日 | 租税特別措置法第86条の4（消費税法第45条第1項・第49条第1項の特例） |
| `corporation-tax.filing` / `.payment` | 法人 | 事業年度終了日の翌日から2月以内（申告期限の延長を加える） | 法人税法第74条第1項・第77条 |
| `corporation-tax.interim-filing` / `.interim-payment` | 法人（条件付き） | 開始日以後6月を経過した日から2月以内 | 法人税法第71条第1項・第76条 |
| `consumption-tax.filing.corporation` / `.payment.corporation` | 法人・課税事業者 | 課税期間の末日の翌日から2月以内（法人の申告期限延長の特例を加える） | 消費税法第45条第1項・第45条の2・第49条第1項 |

中間申告は要否が前事業年度の税額等で決まるため、適用条件を期限と一緒に示す。次のものは条件付き・対象外として同梱しない（推測実装しない）：消費税の中間申告（前課税期間の税額で回数が変わる）、所得税の予定納税（予定納税基準額15万円以上で7月31日・11月30日）、源泉徴収の納付（Phase 19）、地方税、課税期間特例（3か月・1か月の短縮）による個人消費税の期限。

## 6.27.6. 完了記録

| コマンド | イベント |
| --- | --- |
| `CompleteDeadline`（期限・完了日・メモ任意） | `DeadlineCompleted` |
| `ReopenDeadline`（期限・理由） | `DeadlineReopened` |

二重の完了、完了していない期限の取消、空のメモは拒否する。取消で未完了に戻り、経緯はイベントに残る。

帳簿から導出できない期限の完了は `UnknownDeadline` で拒否する（存在しない期限への完了記録は残さない）。この判断はドメインが行う：帳簿は `deadlineContext` で「導出できる期限か」を渡し、`decide` が確かめる。税務系の期限は規則と課税期間から、契約系の期限は契約と期限日から一意に決まるので、期間を区切って探さない（遠い将来の期限も完了を記録できる）。取消は完了記録があればできる（規則の組の変更で導出できなくなった期限の誤った完了も取り消せる）。

期限の識別子の表示形式は、税務系が `規則の識別子@課税期間`、契約系が `contract:契約:notice|payment:元の期限日` で、そのまま次のリクエストで解決できる。

## 6.27.7. 入口

- CLI：`owl deadlines [--from 日付 --to 日付] [--all]`（既定は今日から1年、完了済みは `--all` で示す）、`owl deadlines complete 識別子 [--on 日付] [--note メモ]`、`owl deadlines reopen 識別子 --reason 理由`、`owl deadlines adopt-rules [--rules フォルダ]`。
- 画面：マスタ画面の期限タブ（今日の90日前から1年後まで、完了記録と取消）。一覧は期限日・内容・区分・根拠・金額・完了状態を示す。
- 通知は一覧表示までで、能動的な通知（期限が近づいたら知らせる）は含まない。
