# 6.34. ContractTerms（契約条件の予定表）

要件定義書 8.34（FR-SCH-001〜010）、DEC-044 を具体化する。貸付・借入の予定表の計算（6.34.4 の `deriveSchedule`）は `Domain.Contract.Schedule` に、条件・変更・繰上返済の記録は `Domain.Contract` とユースケース（`AgreeTerms`・`AmendTerms`・`RecordPrepayment`）に実装した。CLI の入口と照会は `Interface.Cli.Loan`・`Query.ScheduleView` に、仕訳との対応付けと候補は `Domain.Contract.Settlement`・`Domain.Contract.SettlementService` に実装した。

貸付の返済も、年払いの保険料の配分も、「条件 → 予定表 → 実績との対応付け → 残り」という同じ形をしている。話題ごとに機能を作らず、共通の形を一つ持つ。

| 段 | 何か | 正本か |
| --- | --- | --- |
| 条件 | 契約で合意した内容とその変更（`ContractTerms`） | 記録する |
| 予定表 | 条件と、元本を変えた実績から計算した回の列（`PlannedLine`） | 記録しない |
| 実績 | 入出金・仕訳・消込（既存の Fact・Ledger・Clearing） | 記録済み |
| 残り | 予定と実績の差（`ScheduleView`） | 記録しない |

予定表を保存しないので、条件を直したのに古い表が残ることがない。相手方が作った返済予定表だけは、相手方の主張という事実なので記録する（6.34.4）。

## 6.34.1. 型

```haskell
-- 契約（6.26）は、返済の条件（貸付・借入）を高々一つと、期間配分をいくつでも持つ。
-- 契約の期間・相手方・証憑は契約の側にあり、ここで重ねて持たない

data FinancingSide = Lent | Borrowed

data FinancingTerms = FinancingTerms
  { side :: FinancingSide
  , opening :: OpeningPrincipal                    -- 元本と、その日付
  , rates :: RateHistory                           -- 適用開始日 → 年利率（Rational）。空にならない
  , repayment :: RepaymentMethod
  , dueDates :: DueDateRule                        -- 初回の期日・周期（月数）・回数、休日の扱い
  , interest :: InterestConvention }

data OpeningPrincipal
  = AtInception Day Positive                       -- 実行日と当初の元本
  | CarriedIn Day Positive                         -- 途中からの登録。この日より前の回は「記録なし」

data RepaymentMethod
  = LevelPayment Positive                          -- 元利均等。毎回の支払額
  | LevelPrincipal Positive                        -- 元金均等。毎回の元本
  | Bullet                                         -- 利息だけを払い、元本は最終回

data DueDateRule = DueDateRule
  { firstDueOn :: Day
  , dueDay :: SameDayOfMonth | EndOfMonth          -- 2 月 28 日が「28 日」か「月末」かは日付から分からない
  , cycleInMonths, numberOfDues :: Int
  , holidayRule :: KeepDueDate | PreviousBusinessDay | NextBusinessDay | NextBusinessDayInMonth }

data InterestConvention = InterestConvention
  { dayCount :: DayCount
  , timing :: InArrears | InAdvance                -- 後払い・先払い
  , rounding :: RoundingMethod }

data DayCount
  = Daily DailyBasis BoundaryDays MovedDates       -- 日割
  | Monthly DailyBasis                             -- 月割。1 か月に満たない日だけを日割にする

data DailyBasis = Over365 | OverActualYear         -- うるう年に属する日だけを 366 日で割る
data BoundaryDays                                  -- 利息の期間ごとの、両端の日の数え方
  = ExcludeLastDay                                 -- 初日算入・最終日不算入
  | ExcludeFirstDay                                -- 初日不算入・最終日算入
  | IncludeBothDays                                -- 両端入（途中の期日は、前後の期間の両方で数える）
  | ExcludeBothDays                                -- 両端落
data MovedDates = CountToMovedDate | CountToOriginalDate  -- 期日が休日で動いたとき、どの日まで数えるか

-- 予定を変える記録。日付は、記録した順に後戻りしない
data Amendment = TermsAmended Day TermsChange | PrincipalPrepaid Day Prepayment
data TermsChange
  = ChangeRate Rational | ChangeRepayment RepaymentMethod | ChangeDueDates DueDateRule
  | ChangeInterest DayCount RoundingMethod         -- 適用開始日以後に始まる利息の期間から使う
data Prepayment = Prepayment
  { prepaidAmount :: Positive, prepaymentEffect :: PrepaymentEffect, prepaymentInterest :: PrepaymentInterest }
data PrepaymentEffect = KeepPayment | ReducePayment Positive     -- 期間の短縮・返済額の軽減（新しい額は合意した額）
data PrepaymentInterest = PayWithPrepayment | PayOnNextDue       -- その日までの利息をいつ払うか

-- 番号は契約ごとに 1 から。自動更新の保険のように、一つの契約が毎年一つずつ持てる
data Apportionment = Apportionment
  { apportionmentNumber :: Int, apportionmentTerms :: ApportionmentTerms, apportionmentStatus :: ApportionmentStatus }
data ApportionmentTerms = ApportionmentTerms
  { apportionmentSide :: PaidInAdvance | ReceivedInAdvance
  , apportionedTotal :: Positive
  , servicePeriod :: DateRange
  , apportionmentBasis :: ByDay | ByCalendarMonth | ByContractMonth FirstMonth
  , apportionmentRounding :: RoundingMethod }
data FirstMonth = CountFirstMonth | SkipFirstMonth               -- 月の途中から始まるとき、始まる月に一か月分を配るか
data ApportionmentStatus
  = Apportioning
  | EndedEarly Day Money Reason                    -- サービスを受けなくなった最初の日と、返金額
  | ApportionmentRetracted Reason

-- 予定の一回。金額だけでなく、計算の根拠を必ず持つ
data PlannedLine = PlannedLine
  { lineKey :: LineKey                             -- 6.34.2
  , dueOn :: Day
  , principal, interestAmount, remaining :: Money
  , calculation :: LineCalculation }               -- 期首の元本・利率・日数・丸め前の値・方式・適用した条件の版
```

- 利息の計算の約束は、契約ごとの条件として帳簿に記録する（DEC-045）。利用者設定にも帳簿の設定にも置かず、既定値も置かない。入力画面は候補を示すが、選ばれるまで登録しない。

  | 約束 | 置き場所 | 選べる値 |
  | --- | --- | --- |
  | 初日・最終日 | 契約の条件（`BoundaryDays`） | 初日算入・最終日不算入／初日不算入・最終日算入／両端入／両端落 |
  | 日割の基準日数 | 契約の条件（`DayCount`） | 365 日／実日数（うるう年は 366 日）／月割（1 か月に満たない日の基準も選ぶ） |
  | 期日が休日で動いたときの利息 | 契約の条件（`MovedDates`。期日の動かし方 `HolidayRule` とは別の欄） | 本来の期日まで／動いた日まで |
  | 繰上返済の日までの利息の支払時期 | 繰上返済の記録（`PrepaymentInterest`） | その場で払う／次の期日に払う |

- 同じ取引先の別の契約から約束を写せるが、利用者が契約を指定したときだけ行う。写した値は、写した先の契約の条件として記録する。元の契約を後で変えても、写した先は変わらない。
- 途中計算は `Rational` で行い、丸めは回ごとに一度だけ（7 の値の原則、`Money`）。最終回は残りの元本をすべて返す回とし、元利均等の端数はそこに寄せる。

## 6.34.2. コマンドとイベント

集約は既存の `Contract`（6.26）とし、新しい集約を作らない。

| コマンド | イベント |
| --- | --- |
| `AgreeTerms` | `ContractTermsAgreed` |
| `AmendTerms`（適用開始日・理由付き） | `ContractTermsAmended` |
| `RecordPrepayment`（期間の短縮か返済額の軽減かの選択・理由付き） | `PrepaymentAgreed` |
| `StateCounterpartySchedule`（証憑付き） | `CounterpartyScheduleStated` |
| `WithdrawCounterpartySchedule`（番号・理由） | `CounterpartyScheduleWithdrawn` |
| `AssignSettlement`（回・仕訳・充当の内訳と根拠） | `SettlementAssigned` |
| `WithdrawSettlement`（回・仕訳・理由） | `SettlementWithdrawn` |
| `DraftSchedulePayment`（帳簿の操作。下書きと対応付けを一つの Tx で作る） | `JournalDrafted`（`FromSchedule <契約> <回>`）・`SettlementAssigned` |
| `DraftScheduleInterest`（帳簿の操作。利息の見越し・繰延べの下書き） | `JournalDrafted`（`FromSchedule <契約> <日>`） |

- 回の識別（`LineKey`）は契約と当初の回の番号とする（先払いの実行日の利息と繰上返済は、別の識別を持つ）。期日は休日や条件の変更で動くので、識別に使わない。条件の変更でなくなった回の番号は、別の回に使い回さない。
- 記録できるのは、予定表を最後まで計算できる条件・変更・繰上返済だけとする（PS4）。検証には予定表の導出をそのまま使う。条件は契約に一度だけ登録し、以後は変更として記録する。解約した契約には条件を登録できない。すぐ前と理由まで同じ変更は断る。二度記録したのか、同じ変更を二度行ったのかを見分けられないためで、二度行ったのなら理由を分けて書く。
- 期日を動かす営業日の判定には、銀行の休日（銀行法第15条第1項、銀行法施行令第5条第1項。`bankBusinessDay`）を使う。営業所ごとに認められた休日は含まない。
- 契約の `paymentAmount`（6.26.1 の定額の支払条件）と `ContractTerms` は同時に持てない。同じ支払いを二か所に書かせないためである。
- 仕訳との対応付けは、仕訳の取消・訂正（6.8・6.17）で無効になる。対応付けを消すのではなく、有効な仕訳がないので、回は対応付ける前の状態に戻ると導出する。

```haskell
-- 「契約・回・仕訳」の組で一つに決まるので、別の識別子を持たない
data Settlement = Settlement
  { settledLine :: LineKey, settledBy :: EntryId
  , settlementParts :: NonEmpty SettlementPart     -- 用途（費用・利息・元本）・明細の番号・金額
  , settlementBasis :: AllocationBasis }

data AllocationBasis
  = AgreedInContract                               -- 契約の定め（予定どおりの内訳を含む）
  | AgreedByParties Reason                         -- 支払いのときの当事者の合意と、その内容（民法第490条）
  | StatutoryOrder LegalRuleRef                    -- 合意がないときの法令の順序（民法第489条第1項）。使った規則の版を残す
```

- 対応付ける明細は、返済を表す向きのものに限る（貸付は貸方、借入は借方）。内訳を省いたときは、残っている利息と元本にちょうど同じ額の明細を当て、候補が二つ以上あれば選ばずに断る。
- 充当の順序はコードに書かず、規則 `civil-code.payment-allocation`（`RuleValue` の `AllocationOrder`）から読む。帳簿が採用した規則のうち、支払いの日に効力のあるものを使う。採用していなければ、法令の順序とは言わずに断る。2020-04-01 より前の弁済は改正前の規定によるので、この規則を使わない。
- 法令の順序を根拠にしたときは、先に充てるもの（利息）が残っているのに後のもの（元本）へ充てた内訳を断る。順序を変えられるのは当事者の合意だけで、一方の指定では変わらない。
- 足りない額だけを渡されたら、法令の順序で分ける。予定の額を超えたら、超えた分を何に充てたかは額から決まらないので、内訳と根拠を求める。

## 6.34.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| PS1 | 予定表の元本の合計は、登録した元本に等しい。残りの元本は負にならず、最終回で 0 になる。 | FR-SCH-002 |
| PS2 | 各回の利息は、その回の根拠（期首の元本・利率・日数・約束）から計算し直した値に等しい。 | FR-SCH-002 |
| PS3 | 条件の変更・繰上返済は、適用開始日より前の回を変えない。過去の時点（6.14.3）で照会すれば、当時の条件による予定表になる。 | FR-SCH-005 |
| PS4 | 元本が減らない条件（元利均等の支払額が、利息以下になる回がある）は拒否する。利率の変更で後からそうなる場合も、変更を拒否する。 | FR-SCH-001・005 |
| PS5 | 一つの回の候補から確定する仕訳は高々一つ（転記キー `schedule/<ContractId>/<回>`、J7）。分割の入金は、同じ回への複数の対応付けで表す。 | FR-SCH-006・007 |
| PS6 | 一つの明細から充てる額の合計は、契約と回をまたいで、明細の金額を超えない。予定と違う金額は差額として示し、予定も実績も書き換えない。 | FR-SCH-006 |
| PS7 | 期間配分の合計は総額に等しい。どの日でも、配分済みと未経過の合計は総額に等しい。 | FR-SCH-008 |
| PS8 | 一つの支払いは、期限の一覧と資金繰り予測に一度だけ現れる。契約に結び付けた定期取引（6.24.3）があれば、予定表の側だけを数える。 | FR-SCH-009 |
| PS9 | 相手方の予定表があるとき、契約上の予定はその金額とし、計算との違いを回ごとに示す。違いがあるだけでは、どちらが誤りとも判定しない。 | FR-SCH-003 |

仕訳を取り消すか下書きを捨てれば、同じ回の候補をもう一度作れる（PS5 は有効な仕訳だけを数える）。分割で入金されたときも、回の候補から作る仕訳は一つだけである（PS5）。2 回目以降の入金の仕訳は、利用者が起こして同じ回に対応付ける。

## 6.34.4. 導出

- `deriveSchedule :: BusinessCalendar -> FinancingTerms -> [Amendment] -> Either [ScheduleError] [PlannedLine]`：純粋関数。今日の日付も入出金も受け取らない。成り立たない条件（PS4 など）は `Left` で返し、記録するときの検証にも同じ関数を使う。
  - 条件の変更は適用開始日の回から効く。同じ日の繰上返済は、その日の回を払った後の元本に充てる。
  - 営業日か分からない日（祝日データの範囲外の年）では期日を動かさず、`dueUncertain` で確かでないと示す。
  - 期間の途中で利率や元本が変わると、利息を区間（`InterestSegment`）に分けて示す。丸めは回ごとに一度だけ行う。
  - 利息の約束を変えたとき、途中の利息の期間は元の約束で数え終え、適用開始日以後に始まる期間から新しい約束を使う。一つの期間に二つの数え方を混ぜないためである。
  - 先払いの利息を払った期間の途中では、利率・期日の変更と繰上返済を受け付けない。戻し利息の約束が決まっていないためである。先払いの元利均等も同じ理由で扱わない。
- `agreedSchedule :: BusinessCalendar -> Maybe Day -> AgreedTerms -> Either [ScheduleError] [PlannedLine]`：条件・変更・相手方の予定表から導いた契約上の予定。照会・実績との対応付け・下書き・期限の一覧は、どれもこれを使う（PS9）。
  - 相手方の予定表に載っている回だけ、期日・元本・利息・残りをその額に置き換え、計算した額を `computedFigure` に残す。載っていない回は計算のままとする。残りの欄がなければ、前の回の残りから相手方の元本を引く。
  - 予定表には契約ごとに 1 から番号を付け、作られた日と証憑を持たせる。後に記録したものを優先し、載っている回だけ前のものと入れ替える。取り消せば前のものに戻る。取り消した番号は使い回さない。
  - 予定表を記録した後に条件の変更・繰上返済を記録したら、それが効く回からは計算に戻し、新しい予定表がないことを知らせる。古い金額を使い続けない。条件の変更は適用開始日以後の回、繰上返済はその日より後の回に効く。変更を先に記録していれば、予定表に織り込まれているものとする。
  - 時点を指定したら、その日より後に作られた予定表を使わない。
  - 金額が計算と違うこと、元本の合計が借りた額と違うことでは断らず、差として示す（PS1・PS2 は計算した予定についての条件である）。断るのは、負の金額・番号か期日の順の乱れ・契約の予定にない回・見つからない証憑だけとする。
- `interestPosition :: BusinessCalendar -> FinancingTerms -> [Amendment] -> Day -> Either [ScheduleError] (Maybe InterestPosition)`：指定した日の終わりの、利息の見越し（後払いで、発生したが期日の来ていない分）か繰延べ（先払いで、払ったが期間の過ぎていない分）。期末の候補に使う。取崩しは逆仕訳の予定（6.24.4）に任せる。
  - 相手方の予定表があっても、条件から計算する。予定表は回ごとの額だけを示し、途中の日の額を示さないためである。
  - その日が期日なら、その回は払うべきものとして数え終えており、見越しは残らない。元本の始まる前と、返し終えた後には値がない。
  - 記帳した後に条件を変えると、見越し・繰延べの額が合わなくなることがある。今の条件で計算し直した額と違うものを`CHK-SCH-01`（警告）で並べ、直すかどうかは利用者が決める。差額修正した仕訳は、修正と合わせた額で比べる。取り消して作り直すか、差額を修正すれば外れる。
  - 指定した日そのものは過ぎたものとして数える。最後の日を数えない約束でも、期日の前日までに、その回の利息がすべて発生する。
- `unexpiredAmount :: ApportionmentTerms -> Day -> Money`：指定した日の終わりの、未経過の残額。
  - 指定した日までに配った額を、総額から一度だけ丸めて求める。月ごとの額はその差とする。どの日の残額も、前の月の丸めに左右されない。
  - 月割は、月の末日に一か月分を配る。暦月の月割は、月の初日から末日までの期間だけに使える。月の途中から始まる期間は、ちょうど何か月かであることを確かめ、始まる月の扱いを利用者が選ぶ。方法・端数処理・前払か前受かに既定値はない。
  - 途中で終えたら、終えた日の前日までを配り、残額と返金額を別々に示す。違いがあっても、どちらも書き換えない。
  - 期間配分は支払いではないので、期限の一覧と資金繰り予測には数えない。返済の条件や定額の支払条件と同じ契約に並べて持てる。
  - 取り消した番号は使い回さない。
- 遅れて入金されたときに、利息がどう増えるか（遅延損害金）は計算しない。期日超過と日数を示し、請求する額は利用者が決めて記録する。

## 6.34.5. 読み取りモデル（`ScheduleView`）

「この前の貸付の利息、次はいくらだっけ」への答えを例に示す。

| 問い | 答えと根拠 |
| --- | --- |
| 次はいつ、いくらか | 次の未決済の回。元本と利息の内訳と、`LineCalculation` |
| なぜその額か | 期首の元本 × 利率 × 日数 ÷ 基準日数、丸め前の値、条件を決めた Tx と契約書の証憑 |
| 残りはいくらか | 予定上の残りの元本と、元帳上の残高。違えば、その理由になる回（未入金・過入金・未記帳） |
| 前と額が違うのはなぜか | 条件の変更の適用開始日・理由・記録した Tx |
| 1 年以内に返る額は | 基準日から 1 年以内に期日が来る元本と、それより後の元本 |

- 予定上の残高を元帳の残高として見せない。
- 回の状態（`PaymentStatus`）は、対応付けた仕訳の今の姿から毎回導く。

  | 状態 | 条件 |
  | --- | --- |
  | 予定 | 期日が来ておらず、対応付けた仕訳がない |
  | 未照合 | 期日を過ぎたが、対応付けた仕訳がない。払われたかどうかは分からないので、延滞とは言わない |
  | 下書き | 対応付けた下書きが、確定を待っている |
  | 一部 | 確定した仕訳の充当が、利息か元本の予定に足りない |
  | 済 | 確定した仕訳の充当が、利息と元本の両方の予定を満たす |
  | 要確認 | 下書きを直したなどの理由で、仕訳の明細が、対応付けた内訳を支えていない |

  取り消した仕訳と捨てた下書きは数えないが、対応付けの記録としては示す。基準の日を指定したら、その日より後の会計日の仕訳は含めない。
- 期日を過ぎた回は、状態ごとの件数と、支払いを仕訳で確かめられない額をまとめて示す。
- 期限の一覧（6.27、`DeadlineView`）は、税務・契約の期限と返済の回を日付の順に並べる。返済の回が済んだかどうかは完了記録ではなく、対応付けた仕訳から決める。返済の条件と定額の支払条件は同じ契約に並べて持てないので、一つの支払いは一度だけ現れる（PS8）。定期取引（6.24.3）は、登録する入口ができたときに、契約との結び付きと合わせて同じ一覧に加える。
- 資金繰り予測（6.24.7）にも、同じ `PlannedLine` を渡す。予測では、相手が期日どおりに払うかを決済時期の推定（6.24.7.2）で扱い、予定の日を確実な入金として扱わない。
- 射影は、契約ごとに宣言した部分だけを読む形（`Reads`、6.13.1）で作る。一つの入金で、関係のない契約の予定表を作り直さない。

- 期間配分（`ApportionmentView`）は、基準の日までに配った額・未経過の残額・1 年以内と 1 年超・月ごとの額に、配分の割合と丸める前の値、条件と終わりを記録した Tx を添える。基準の日より後に終えた配分は、終わる前の姿で示す。取消は記録の誤りなので、どの時点から見ても取り消したものとして示し、一覧と合計に含めない。

## 6.34.6. 会計基準との関係（6.33）

契約の条件は一度だけ登録し、会計基準ごとの違いは読み方で扱う。例えば、手数料を含めた実効金利による利息の配分は、同じ `ContractTerms` を入力にして、論点の規則（`TopicRule`）が計算する。予定表の利息は契約上の額であり、どの基準による測定額でもない。画面でも「契約上の予定」と表示する。

## 6.34.7. 入口

- CLI：`owl schedule`（一覧・次の期日・貸付と借入のそれぞれの残りの合計。`--as-of`・`--counterparty`）、`owl schedule show <契約>`（`--as-of`）。答えには、基準の日までに発生し期日の来ていない利息（先払いなら、払ったうちの過ぎていない分）も示す。
- `show` は、答えを先に出す（UX-006）：次の期日と金額、完済の日、残りと 1 年以内・1 年超、注意、近い 12 回、次の回の理由。計算式を全部の行に並べない。長い契約では数百行になり、行も端末の幅に収まらず、大事なことが埋もれるためである。
  - `--all`：条件・変更と、全部の回。`--compare`：記録した相手方の予定表（取り消したものを含む）と、計算と違う回の差。`--payment <回|期日>`：その回の計算式、前の回と違う理由（元本・利率・期間）、利率を決めた記録。`--csv <新しいファイル>`：全部の回と計算式。
- 画面（11.7）：マスタ画面の契約台帳で `s` を押すと、選んだ契約の返済の予定を開く。
  - 上から、答え（次の期日と金額・残り）、注意、返し終えた割合と完済の日、残りが契約上の額であることの断り、回の一覧、選んだ行の理由を並べる。80×24 の端末に収める。
  - 次の回を選んだ状態で開く。過ぎた回は 1 行に、これからの回が 24 を超えるなら年ごとに 1 行にまとめ、`Enter` で開閉する。まとめた行には、繰上返済・条件の変更を含むことを印で示し、件数・金額・内容を行の理由に書く。条件の変更は、効き始める所に行として挟む。
  - `t` で、その行の利率を決めた記録（いつ・誰が・何を・なぜ）を示す。`x` で、対応付けた仕訳の説明（6.13）を開く。`n` で次の期日の回へ戻る。
  - 行の先頭に、支払いの状態を印で示す（済 `✓`・一部 `◐`・下書き `…`・未照合 `?`・要確認 `!`、次の回 `●`）。言葉での状態・仕訳・内訳・根拠は、選んだ行の理由に示す。
  - 元本・利息・残りの推移のグラフは置かない。知りたいのは次の金額と理由で、推移は年ごとの行の数字で読めるためである。
- 注意（`ScheduleWarning`）は、条件どおりに計算したら出てきた、気づかずに済ませてはいけない結果を示す。誤りとは判定せず、登録も止めない。一覧・詳細に加えて、登録・変更・繰上返済の直後にも示す。
  - 最終回の支払額が、その前の回の 2 倍を超える。元本を最終回にまとめて返す条件では約束どおりなので示さない。
  - 約束した回数より前に返し終わる。期間を短くする繰上返済と、期日の変更があれば示さない。
  - 仕訳を対応付けた回が、期日の変更でなくなった。
  - 相手方の予定表の額か期日が、計算と違う回がある。
  - 条件が変わり、相手方の新しい予定表をまだ記録していない。
- `owl contract terms`・`amend`・`prepay`・`settle`・`match`・`unmatch`・`accrue` に `--dry-run` を付けると、記録せずに、その内容にした場合の予定を示す（UX-010）。検証は記録するときと同じで、同じ理由で断る。
- `--as-of` は基準の日で、省けば今日とする。指定すると、その日までに適用が始まった変更と繰上返済だけで計算する。省いたときは、先の日付の変更も含める。基準の日が期日なら、その回はまだ支払っていないものとして数える。1 年以内は、基準の日から 1 年後の同じ日までに期日が来る元本とする。
- 残りは、前の回が予定どおり支払われたものとした契約上の額である。支払いを仕訳で確かめられるのは「済」の回だけであることを、一覧・詳細・書き出しのすべてで示す。祝日の一覧にない年の期日には印を付ける。
- 条件の記録は契約のコマンドで行う：`owl contract terms <契約>`（登録）・`amend`（変更。一度に一種類）・`prepay`（繰上返済）。利息の約束と繰上返済の扱いには既定値がなく、足りなければ受け付けない（DEC-045）。同じ取引先の契約から写すのは `--same-as <契約>` を付けたときだけとする。繰上返済の記録は予定を変えるだけで、支払いの仕訳は作らない。
- 支払いの記録も契約のコマンドで行う。仕訳は下書きまでで、確定は `owl post` で行う。
  - `owl contract settle <契約> --payment <回> --on <日> --money <科目>`：回から下書きと対応付けを作る。利息・元本・費用の科目を指定する。額を省けば残りの全額、`--amount` なら法令の順序で分け、`--fees`・`--interest`・`--principal` なら根拠（`--as-contracted` か `--agreed <合意の内容>`）を必ず添える。
  - `owl contract match <契約> --payment <回> --entry <仕訳>`：記録済みの仕訳を対応付ける。内訳は `--interest 2=1500` のように明細の番号と額で指す。根拠には `--by-law` も選べる。
  - `owl contract unmatch`：理由を添えて対応付けを取り消す。仕訳は残る。
  - `owl contract accrue <契約> --through <日>`：利息の見越し・繰延べの下書きを作る。`--reverse-on` で取崩しの日を持たせる。
- 相手方の予定表の記録も契約のコマンドで行う（どちらも `--dry-run` を付けられる）。
  - `owl contract state-schedule <契約> --evidence <証憑> --on <作られた日> --file <CSV>`：ファイルは UTF-8 で、最初の行を `payment,due,principal,interest,balance` とし、続きを一行に一回ずつ書く。金額は桁区切りを付けてもよく、残りは空でよい。読めない行があれば、行の番号を示して全体を断る。
  - `owl contract withdraw-schedule <契約> --number <番号> --reason <理由>`：誤って記録したものを取り消す。
- 期間配分の記録も契約のコマンドで行う（いずれも `--dry-run` を付けられる）。
  - `owl contract apportion <契約> (--prepaid | --received) --total <円> --from <日> --to <日> --by day|month|month-from-start|month-from-next --round <端数処理>`
  - `owl contract end-apportionment <契約> --number <番号> --on <日> --refund <円> --reason <理由>`：途中で終える。返金がなければ 0 と書く。
  - `owl contract retract-apportionment <契約> --number <番号> --reason <理由>`：誤って記録したものを取り消す。
  - 照会は `owl schedule apportionments`（一覧と、前払・前受それぞれの残りの合計）と `owl schedule apportionment <契約> [--number] [--as-of] [--csv]`。いくつもある契約で番号を省けば、選ばずに並べる。契約から計算した額で、元帳の残高ではないことを、画面と書き出しの両方で示す。
- 書き出し（CSV）は、`owl export` と同じ書き方（新しいファイルだけに書く・数式として読まれる文字を無害にする・平文であることを知らせる）を使う。
- 取引先の名前・契約の題名で探せるようにする。一つに決まらなければ候補を示す。

## 6.34.8. 実装の段階

| 段階 | 内容 |
| --- | --- |
| 1 | 貸付・借入の条件、予定表の導出、条件の変更と繰上返済、照会（PS1〜PS4） |
| 2 | 実績との対応付け、仕訳の候補、経過利息、期限と資金繰り予測への接続（PS5・PS6・PS8） |
| 3 | 前払・前受の期間配分（PS7） |
| 4 | 相手方の予定表との照合、途中からの登録の画面、出力（PS9） |
| 5（P2） | 割賦、敷金・保証金、納付予定、分割入金（FR-SCH-010）。リース料は 6.35 |

## 6.34.9. 実装の前に確かめること

- 充当の順序は 2026-12-25 に e-Gov 法令検索で確かめ、規則 `civil-code.payment-allocation` として登録した（民法第489条第1項：費用・利息・元本の順。第490条：合意があればその順序）。2029-06-24 時点までの未施行の改正に、第488条から第491条を変えるものはなかった。
- 日割の基準日数・うるう年・両端の扱いについて、実際の返済予定表（複数の金融機関のもの）と計算を突き合わせる。型にない約束が見つかれば、型を足す。近い約束で代用しない。
