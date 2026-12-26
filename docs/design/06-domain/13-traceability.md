# 6.13. Traceability（会計グラフ・由来・説明）

## 6.13.1. 関係の所有と向き

関係はグラフ専用のストアに保存しない。各集約が持つ参照から導出する（D3, 27.6）。向きは「派生側（後から生じた情報）→ 由来側（元になった情報）」に統一する。

| 関係 | from（派生側） | to（由来側） | 所有する集約・データ | 金額 | 適用時点 |
| --- | --- | --- | --- | --- | --- |
| EvidencedBy | 事実・判断・仕訳・照合 等 | 証憑 | EvidenceLink | — | — |
| ObservedFrom | 観測情報 | 取込（→ 取込元 CSV 証憑） | Observation | — | 取込 Tx |
| Identifies | 観測情報 | 経済的事実 | Observation.resolution | — | — |
| DerivedFrom | 仕訳 | 判断・事実・手動参照 | JournalEntry.origin | — | 会計日 |
| Recognizes | 判断（認識・非認識） | 経済的事実 | AccountingDecision | 判断金額 | effectiveOn |
| Measures | 判断（測定・見積り） | 経済的資源・事実 | AccountingDecision | 測定額 | effectiveOn |
| Settles | 事実（支払等） | 事実（購入等） | FactLink | 任意 | — |
| Allocates | 解消側明細 | 発生側明細 | Clearing.allocations | 充当額 | appliedOn |
| Clears | 消込 | 両明細 | Clearing | 合計 | appliedOn |
| ReconcilesWith | 観測情報 | 仕訳明細 | Reconciliation.pairs | 明細額 | 照合確定 Tx |
| Reverses | 反対仕訳 | 元仕訳 | JournalEntry.origin | — | 会計日 |
| TakesBack | 期首の取崩しの仕訳 | 元仕訳 | JournalEntry.origin | — | 会計日 |
| Corrects | 訂正仕訳／事実の改訂／新消込 | 元の記録 | 各集約 | — | — |
| Supersedes | 新判断／新方針版／新証憑／再締め | 旧 | 各集約 | — | — |
| ContributesTo | 仕訳明細 | 報告の表示行 | Figure.contributions（計算時） | 寄与額 | 報告範囲 |

```haskell
data Edge = Edge
  { relation :: RelationKind, from, to :: EntityRef
  , amount :: Maybe Money, effectiveOn :: Maybe Day
  , recordedIn :: TxRef, endedIn :: Maybe TxRef }   -- 取消・取下げ・改訂で終了した Tx（FR-TRC-005）

edges :: BookState -> [Edge]                          -- 全関係の導出
```

- 記録 Tx・終了 Tx は、Tx 履歴を線形化した順に再生して、関係とノードが初めて現れた Tx・終了した Tx を刻む（射影 `projectTrace`）。Tx ごとに全関係を導出し直すと件数の二乗になるので、Tx のイベントが変えた状態の部分（イベントの文脈ごとに一つ）を読む関係・ノードのグループだけを導出し直す。取引とともに件数が増えるもの（仕訳・経済的事実・事実のリンク・判断・証憑とそのリンク・取込と観測情報・方針・消込・報告書・資産）は、イベントが示すもの（取消・訂正の確定では元の仕訳も）だけを導出し直す。どのグループも読まない文脈のイベント（保存先の確認・法定保存・契約など）では、何も導出し直さない。銀行照合の関係は照合と組の明細の金額（仕訳）を読むので、照合が変わった Tx ではその照合だけを、仕訳が変わった Tx では、その仕訳の科目と会計日を含む照合のうち、その仕訳の明細を組にした関係だけを導出し直す（組にできる明細は照合の科目と期間の中のものだけ）。次はテストで確かめる：読む部分が同じ二つの状態（イベント 1 件の前後）でグループの結果が同じであること、イベントが宣言しない部分を変えないこと、記録したイベントを落とし・並べ替えた（証憑の差し替え・リンクの解除・観測情報の重複・消込の取消など、後から変えるイベントも足した）ランダムな列で差分の射影と定義どおりの射影が一致すること。変わっていないものから導いた関係は前の Tx の後と同じなので、結果は Tx ごとに全関係を導出し直す定義（`projectTraceFull`）と一致する（テストで確かめる。設計書 12.4）。
- **読む部分は、宣言ではなく引数で限る。** 読む部分を別に宣言すると、宣言の漏れはテストでしか見つからない。
  - グループは `Reads`（`Domain.Shared.Reads`。6.33.4 と同じ部品）で書き、状態の全体（`BookState`）を受け取らない。読む部分の一覧は、読み取りそのものから取り出す（`groupOf`）。頼んでいない部分は手に入らないので、宣言が漏れない。
  - 部分の名前と取り出し方の組（`Source`）、範囲の中の記録を引く処理は、`Query.TracePart` だけが持つ。`Source` の構成子は公開しない。関係・ノードは、引いた一件の記録から作る関数として書く。グループは Tx によらない値で、読む部分の一覧は一度だけ求める。
  - イベントが変える部分は、すべての文脈を場合分けして書き、既定の分岐（`_`）を使わない。文脈を足すと、読むか読まないかを決めるまでコンパイルが通らない。
  - 要約の不足のうち、証憑の関連付けと保存先の確認から分かるものは、最後の状態の要約にだけ足す（`currentGaps`）。射影が記録するのはノードの識別子だけなので、保存先を確認するたびに証憑のノードを作り直す必要はない。
  - 型にしても残る約束は、テストで確かめる：部分の名前と取り出し方の対応、イベントが示す識別子に漏れがないこと（取消・訂正の確定で変わる元の仕訳、照合の開始・確定で変わる置き換え前の照合など）、変わっていない関係を記録し直しても記録が変わらないこと、差分の射影と `projectTraceFull` の一致（13.18）。
- 再生は Tx ごとに状態・関係・ノードの記録を評価しきる。未評価のまま連ねると、すべての Tx の時点の状態を抱え、メモリと GC で極端に遅くなる。

## 6.13.2. 関係の妥当性

- 参照先の存在は decide で確認する。読込後は `CHK-INT-03` で再確認する（FR-TRC-006）。
- 循環の可否は関係ごとに定める（FR-TRC-007）：`Reverses`, `TakesBack`, `Corrects`, `Supersedes`, `DerivedFrom`, `Allocates`, `Settles` は自己参照と循環を禁止する（生成時に「既存の記録のみを参照できる」ことで構造上保証し、さらに検証する）。`RelatedTo`（FactLink）は対称関係であり循環の概念を持たない。

## 6.13.3. 探索

```haskell
data GraphQuery = GraphQuery
  { root :: EntityRef
  , direction :: Upstream | Downstream | Both      -- 由来方向／派生方向（FR-GRP-004）
  , depth :: Int, relations :: Maybe (Set RelationKind)
  , entityKinds :: Maybe (Set Kind), dateRange :: Maybe DateRange
  , limitPerNode :: Int, asOf :: AsOf }             -- FR-GRP-008, FR-GRP-010

explore :: GraphQuery -> BookState -> TraceTree

data TraceTree = Node EntityRef NodeSummary [(Edge, TraceTree)]
               | SeenAbove EntityRef                -- 既出ノードへの参照（FR-GRP-007）
               | Truncated Int                      -- 省略件数（FR-GRP-009）
```

- 会計グラフは一般に有向非巡回グラフ（DAG）であり木ではない。表示は木に展開し、二度目以降に現れるノードは `SeenAbove` として「↑ JE-… （上に表示）」と示す。同一の情報が別の情報に見えることを防ぐ（FR-GRP-007, AC-029）。
- 多くの記録が共有するマスタ（方針・勘定科目・補助科目・取引先・拠点）は、表示するがその先へは進まない。進むと、同じ方針や科目を使うだけの無関係な記録まで由来として並ぶ。マスタ自身を起点にした照会では、それを使う記録へ進む。
- 一つのノードからの関係が `limitPerNode` を超える場合は `Truncated n` として省略件数を示す。
- 過去時点（FR-GRP-010）：記録軸では指定 Tx までの前方部分を再生した状態で探索する。会計日軸では `effectiveOn` が指定日より後の関係を除く。現在の消込・訂正関係を過去に存在したかのように表示しない。
- 会計グラフは Tx 履歴（`owl log`）とは別の照会であり、Tx の前後関係を会計上の関係として表示しない（FR-GRP-011）。

## 6.13.4. 由来の状態（FR-TRC-025）

```haskell
provenance :: EntityRef -> BookState -> Provenance
data Provenance = Provenance { path :: [EntityRef], gaps :: [Gap] }
data Gap = NoDecision              -- 判断のない仕訳（手動仕訳で参照もない）
         | NoFact                  -- 事実のない判断
         | EvidenceMissing         -- 証憑未登録（未調査）
         | EvidenceUnobtainable    -- 調査の結果存在しない（宣言済み）
         | EvidenceFileMissing | EvidenceFileAltered | EvidenceNotChecked
```

由来の経路は「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を標準とし、経路が途切れる箇所を `Gap` として明示する（AC-030）。

## 6.13.5. 説明（explain）

```haskell
explainBalance  :: Id 'KAccount -> AsOf -> BookState -> Explanation
explainDecision :: Id 'KDecision -> BookState -> Explanation
explainFigure   :: FigureRef -> ReportSpec -> BookState -> Explanation
explainItem     :: LineRef -> AsOf -> BookState -> Explanation   -- 未消込明細：当初・充当・残額
```

`explainBalance` は寄与明細を由来（判断・処理区分）ごとにまとめ、各まとまりについて事実・判断・証憑・方針・計算（`Calculation`）を示し、最後に合計の計算式を示す（17.5）。

## 6.13.6. 1 件の照会で読む範囲

`owl trace`・`owl graph` は、履歴の全体の射影（`projectTrace`）を作らず、たどって届く記録の分だけに記録した Tx を刻む（`Query.Traceability.Nearby`）。全体の射影の時間の大半は、すべての関係とノードに Tx を刻み、同一性の順にまとめる時間だからである（12.4）。

1. **届く範囲**：起点から一段ずつ、現在の状態のすべての関係を流し読みし、今の段の記録につながるものだけを残す。残した関係を探索と同じ順（6.13.3）に並べ、1 ノードの上限に一つ足した数までを次の段とする。深さの上限か、新しい記録がなくなるまで繰り返す。共有するマスタの先には進まない。関係の索引は作らない。流し読みは、仕訳を等分して並行に評価する（結果は変わらない）。
2. **刻む**：履歴を一度だけ再生し、両端が届く範囲にある関係と、範囲の中のノードにだけ、記録した Tx と終了した Tx を刻む。Tx の一部だけの再生はしない。途中の状態は、全体の射影を作るときと同じである。仕訳と判断は、届いたものの関係だけを作る（どちらの関係も、その記録か明細を端に持つ）。
3. **現在の状態から消えた関係**：下書きの編集・破棄や照合の組の解除で消えた関係も、履歴として示す（`projectTrace` と同じ）。2 の再生で、Tx の前にあって後にない関係を拾う。届く範囲に触れるものがあれば、それを足して 1 からやり直す。
4. **ノードの要約**は、届く範囲の記録だけから作る。

- 関係を作る式は一つのままにする。1 件の照会のための別の式を書かない。違うのは、残す範囲だけである。
- 次の照会は `projectTrace` を使い続ける：グラフの全体が要るもの（書き出し・整合性の検査）、`owl explain`、記録軸の過去時点（刻んだ後でないと、見える関係が決まらない）、起点が方針・科目などの共有するマスタのもの。
- 上限に一つ足すのは、来た関係を除いて数える探索より範囲を狭くしないためである。省いた件数は、残した関係の数から求める。

**確かめること**：ランダムな履歴（取消・訂正・差し替え・リンクの解除・下書きの編集・確定報告・分岐・除外を含む）のすべてのノードを起点に、向き・深さ・上限・時点（6.14.3）を変えて、結果が `projectTrace` から探索した結果と等しいこと。3 を外す、上限に一つ足さない、のように壊すと、このテストが落ちること。

**最初の案から変えた点**：現在の状態から「記録 → それを指す記録」の索引を作り、関わる Tx だけを再生する案だった。索引を現在の状態だけから作ると、消えた関係を経由する記録が漏れる。測ると、全関係の流し読みは 0.08 秒、全件の再生は 0.25〜0.35 秒で済み、索引も一部だけの再生も要らなかった。

流し読みは段ごとに繰り返すので、段の多い照会は遅くなる。消えた関係に触れる照会は、2 度たどって 2 度再生する。

再生の途中から残す値（刻む Tx など）は、取り出してから残す。再生の一段を指したままにすると、すべての Tx の時点の状態を抱え、最大量が 1.5 倍ほどになる（12.4）。
