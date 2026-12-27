# 6.6. Policy（会計方針）

```haskell
data AccountingPolicy = AccountingPolicy
  { policyId :: PolicyId                 -- 例："owl-jp-ifrs-oriented"
  , versions :: NonEmpty PolicyVersion }

data PolicyVersion = PolicyVersion
  { version :: Int, effectiveFrom :: Day
  , framework :: FrameworkRef            -- 参照基準名と準拠主張の有無（常に NotClaimed）
  , rounding :: RoundingMode
  , capitalizationThreshold :: Money     -- 資産計上の重要性基準
  , measurementBasis :: MeasurementBasis -- 取得原価（DEC-011）
  , references :: Map Treatment [StandardRef] -- 処理区分ごとに参照した IFRS の基準（DEC-012）
  , depreciation :: DepreciationDefaults -- 既定の償却方法（6.15）
  , rules :: [DecisionRule]              -- 判断規則（6.7.5。P1）
  , supported :: Set Treatment           -- 本方針がシステムとして対応する処理区分
  , evidenceRule :: EvidenceRule         -- 証憑要求の対象（6.3.3）
  , reason :: Reason }

data PolicyRef = PolicyRef PolicyId Int   -- 表示："owl-jp-ifrs-oriented@1"
applicablePolicy :: Day -> BookState -> Maybe PolicyRef
```

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| PO1 | 版番号は 1 から連続し、`effectiveFrom` は版の順に厳密に増加する。 | FR-POL-003, FR-POL-004 |
| PO2 | 新しい版の `effectiveFrom` は、最後に締めた期間の末日より後でなければならない（締め済み期間へ遡及しない）。 | FR-BOOK-003, FR-POL-004 |
| PO3 | 任意の日付に適用される版は高々一つ。 | FR-POL-004 |
| PO4 | 版は変更できない。変更は理由付きの新しい版の採用で行う。 | FR-POL-003, FR-POL-005 |
| PO5 | `framework` は Full IFRS を参照基準とし、準拠を主張しない（`NotClaimed`）。報告書には「IFRS を参照した処理であり、IFRS 準拠の財務諸表ではない」と表示する。 | 4.3, DEC-012 |

コマンド：`AdoptPolicyVersion { policyId, content, effectiveFrom, reason }`。

**判断の後に採用した方針**（FR-POL-004）：締める前なら、すでに判断のある日から適用する方針も採用できる（PO2）。判断と転記は前の方針のまま残るので、`CHK-POL-02` で要確認に挙げる。採用した人は判断を知りうるので拒否はせず、判断し直すかどうかも利用者が決める。

- 線引きは、**確定した判断かどうか**である。転記の有無は問わない。耐用年数の見積りのように、転記がなくても後の計算を決める判断があり、「仕訳にしない」と決めた判断も、方針が変われば結論が変わりうるためである。誤謬の評価と重要性の判断（6.17.4）も含める。
- 提案のままの判断は挙げない。方針が変わった後は、提案のままでは確定できない（`DecisionBasisChanged`）。評価の提案は確定でき、確定したときから挙げる。
- 仕訳を作ると決めた判断は、下書きか有効な転記が残っているときだけ挙げる。下書きの破棄や転記の取消で、結果がもう帳簿に効いていないものは挙げない。
- 比べる日は、判断なら適用日、評価なら判断した日である。新しい方針で判断し直せば（見積りなら改めれば）、挙げなくなる。

方針外の処理（FR-POL-006）：判断の処理区分が適用版の `supported` に含まれない場合、その判断は `manual = True`（手動判断）として記録され、表示上も手動判断であることを示す（6.7）。

既定方針の内容は付録B に定める。
