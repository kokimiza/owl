# 6.30. Withholding と申告後の事象（源泉徴収・訂正申告・更正）

給与計算は対象外のまま、帳簿側の源泉徴収の記録と申告後の事象を扱う設計。要件は 8.29（FR-WHT-*、FR-AMD-*）。税率・対象・期限の具体値は規則データ（6.19）で扱い、コードに固定しない（DEC-017、DEC-032）。

## 6.30.1. 置き場所

- 源泉徴収は Tax（6.16）の子概念とし、徴収の記録は支払の Fact（6.5）と参照で結ぶ。徴収額の負債は未消込明細（6.10）として管理し、納付で消し込む。
- 申告の記録は Tax の集約に置き、報告版（6.12）と帳簿の時点への参照を持つ。訂正申告・更正は元の申告への参照を持つ新しい記録とし、元の記録は書き換えない。
- 納付期限・申告期限は Deadline（6.27）の規則として供給し、特例の適用は納税者の属性（6.18）と規則データで評価する。

## 6.30.2. 型（案）

```haskell
data Withholding = Withholding
  { withholdingId :: Id 'KWithholding
  , withholdingPayment :: FactId        -- 支払の経済的事実
  , withholdingCounterparty :: CounterpartyId
  , withholdingGross :: Money           -- 支払額
  , withholdingAmount :: Money          -- 徴収額
  , withholdingRule :: LegalRuleRef     -- 根拠の規則と版
  , withholdingState :: Withheld | Remitted Day | Overdue
  }

data TaxReturnInput = TaxReturnInput
  { returnKind :: InitialReturn | AmendedReturn | CorrectionByAuthority
  , returnTax :: FiledTax               -- 所得税・消費税・法人税・住民税・事業税・償却資産税
  , returnPeriod :: TaxPeriodId
  , returnFiledOn :: Day
  , returnReport :: Maybe ReportId      -- 基礎にした、確定した報告の版
  , returnAmends :: Maybe TaxReturnId   -- 訂正・更正の場合は元の申告
  , returnReason :: Maybe Text
  , returnDifferences :: [FilingDifference]
  }

data TaxReturnStatus = StandingReturn | WithdrawnReturn Reason
```

## 6.30.3. 不変条件（案）

| ID | 不変条件 |
| --- | --- |
| WH1 | 徴収額は支払額以下。差引支払額は支払額から徴収額を引いた額と一致する |
| WH2 | 納付による消込の合計は徴収額を超えない |
| WH3 | 訂正・更正の記録は元の申告を参照し、税目と対象期間は元の申告と一致する |
| WH4 | 帳簿と申告の差異の記録は、帳簿側の訂正イベントとは別の記録として残る |
| WH5 | 申告の税目は、決まった選択肢から選ぶ。同じ申告かどうかは税目と課税期間で決め、書き方の違いで別の申告として扱わない。税目と課税期間ごとに、取り下げていない最初の申告は一つだけとする |
| WH6 | 申告の期間は、納税者の課税期間として記録した期間から、基礎にした報告は、確定した報告から選ぶ |
| WH7 | 誤った申告の記録は、理由を付けて取り下げる。取り下げた記録は残り、訂正の元にも、再開の警告の理由にもしない。訂正した申告が残っている間は、元の申告を取り下げられない |

## 6.30.4. 申告済みの期間の締めの再開

- 申告は `owl tax return <課税期間> --of <税目> --on <提出日> [--report <RPT>]` で記録し、`owl tax returns` で一覧にする（第 11 章）。提出したことの記録であり、申告書は作らず、提出もしない。基礎にした報告を示さなければ「記録なし」と表示する。
- 締めの期間と日が一日でも重なる課税期間に、取り下げていない申告があれば、`owl period reopen` は申告の税目・期間・提出日を示して一度止まる（E-CLS-006）。`--already-filed` を付ければ、理由とともに再開できる。再開は禁止しない（FR-AMD-004、AC-125）。
- 再開できない締め（CL2 など）では、その理由だけを示す。申告済みかは、再開できると分かってから確かめる。
- この確認は、再開する端末で利用者に知らせるためのものである。申告と再開が別々の端末で並行して記録されても、受け取った再開は断らない。
- 申告の記録がない期間が、申告済みでないとは限らない。警告が出ないことを、申告していないことの根拠にしない。

## 6.30.5. テスト観点

- 徴収から納付・消込までの残高導出と、期限超過の検出。
- 特例の適用有無で納付期限の導出が切り替わること（規則データの差し替えで再現できること）。
- 訂正申告の記録後も元の申告の記録が変わらないこと。
- 相手方ごとの年間集計が元帳と一致すること。
