# 6.26. Contract（契約台帳）

家賃・サブスクリプション・保険・借入・リースなど、期間を持ち更新や解約の期限がある契約そのものを記録する集約。定期取引（6.24.3、支払いの発生）とは別の概念で、こちらは「何を・誰と・いつまで・どう更新するか」を持つ。個人事業者でも法人でも同じ形で使える（事業者の種類に依存しない）。要件は 8.26（FR-CTR-*）。

## 6.26.1. 型

```haskell
data ContractKind = LeaseContract | SubscriptionContract | InsuranceContract
                  | LoanContract | ServiceContract | OtherContract

newtype BillingCycle = BillingCycle Int          -- 支払周期（月数）
data PaymentTerms = PaymentTerms
  { paymentAmount :: Money, paymentCycle :: BillingCycle, firstPaymentOn :: Day }
data RenewalTerms = NoRenewal | ManualRenewal | AutoRenewal Int  -- 自動更新の月数

data ContractInput = ContractInput
  { contractTitle :: Text
  , contractKind :: ContractKind
  , contractCounterparty :: Maybe CounterpartyId
  , contractStartsOn :: Day
  , contractEndsOn :: Maybe Day        -- 期間の定めがなければ Nothing
  , contractRenewal :: RenewalTerms
  , contractNoticeDays :: Int          -- 解約・更新拒否の申出期限（満了日の何日前か）
  , contractPayment :: Maybe PaymentTerms
  , contractNote :: Maybe Text }
```

## 6.26.2. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `RegisterContract` | `ContractRegistered` |
| `ChangeContract`（理由付き） | `ContractChanged` |
| `TerminateContract`（解約日・理由付き） | `ContractTerminated` |
| `LinkContractEvidence`（理由付き） | `ContractEvidenceLinked` |
| `UnlinkContractEvidence`（理由付き） | `ContractEvidenceUnlinked` |

契約は紐付けた契約書の証憑の識別子を紐付け順に持つ（`contractEvidence`）。解約後も紐付け・解除できる（契約書は解約後も残る）。変更で紐付けは消えない。

## 6.26.3. 不変条件

| ID | 不変条件 |
| --- | --- |
| CT1 | 題名は空でない。終了日は開始日以降。申出期限日数は 0 以上 |
| CT2 | 自動更新の月数は正。支払周期は正、支払額は正、初回支払日は開始日以降 |
| CT3 | 取引先を指定する場合は登録済みの取引先であること |
| CT4 | 解約は一度だけ。解約日は開始日以降 |
| CT5 | 証憑の紐付けは登録済みの証憑だけ。二重の紐付けと、紐付いていない証憑の解除は拒否する |

## 6.26.4. 導出

- `isActiveOn`：開始日以降、期間満了日まで、解約日より前。
- `noticeDeadline`：期間満了日から申出期限日数を引いた日。期限エンジン（6.27）の対象。
- `paymentDaysBetween`：初回支払日から周期ごとの支払予定日。契約終了日・解約日を過ぎた分は含めない。

## 6.26.5. 入口

- Application 層：登録・変更・解約・証憑の紐付け・解除のユースケース。取引先は短縮 ID の文字列で受け、Application が解決する（ドメインの入力型を入口に漏らさない）。
- CLI：`owl contract list | show ID | add … | change ID … --reason 理由 | terminate ID --on 日付 --reason 理由 | link-evidence ID 証憑 --reason 理由 | unlink-evidence ID 証憑 --reason 理由`。
- 画面：マスタ画面の契約タブ（追加・変更・解約・証憑の紐付け・解除）。一覧は題名・種類・取引先・期間・申出期限・支払条件・証憑の件数・状態を示す。

## 6.26.6. 残り

- 定期取引（6.24.3）との連携：`owl recurring add --contract` で定期取引を契約に結び付ける（資金繰り予測で二重に数えない。6.34）。契約の支払条件から定期取引そのものを作る機能は未実装。
