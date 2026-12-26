# 1. 構成

## 1.1 パッケージ

`packages/eyrie/` に、一つのcabalパッケージとして置く。中を三つのライブラリに分ける。

| ライブラリ | 中身 | 依存 |
|---|---|---|
| `eyrie` | 公開API | 下の二つ |
| `eyrie:core`（非公開） | 形式、採否、不足分の計算。純粋な関数だけ | `base`、`bytestring`、`containers`、`transformers`、`text`、`crypton`、`ram` |
| `eyrie:testing`（公開） | メモリ内の保存先、障害の注入、履歴の生成器、性質を試す部品 | `eyrie`、`QuickCheck` |

- `eyrie`が加える依存は、`directory`、`filepath`、`entropy`と、OSごとの`unix`か`Win32`だけである。
- `aeson`、`uuid`、`time`、データベースのライブラリには依存しない。時刻は、利用側が付随情報として渡す。
- OWLのパッケージには依存しない。会計の語が公開する名前にないことと合わせて、CIで検査する（FR-EYR-099）。
- 形式の見本、CHANGELOG、ベンチは、このパッケージの中に置く。`haraglide`、`hasskey`と同じ持ち方である。

## 1.2 モジュール

```
Eyrie                    公開API
Eyrie.Application        利用側が渡すもの（7章）
Eyrie.Store              保存先の操作（六つ）と、ローカルファイルの実装

core/
  Eyrie.Document         利用側とやり取りする値
  Eyrie.Document.Canonical  正規形のJSON。読み手と書き手
  Eyrie.Digest           用途を区別したSHA-256
  Eyrie.Failure          読めない理由、書けない理由
  Eyrie.Name             名前（乱数と、統合の名前）
  Eyrie.Format.*         本文、署名、封筒、詰め物、証言、まとめたファイル
  Eyrie.Commit           コミットの識別子と足跡。主体、支配イベント
  Eyrie.History          足跡の索引。番号、祖先、正準順、分岐の差分
  Eyrie.Judge            三つの層をまとめる。差分の計算し直し
  Eyrie.Judge.Judgement  採否、合わない理由、先端を合わせた結果の値
  Eyrie.Judge.Authority  第1層：権限
  Eyrie.Judge.Boundary   第2層：境界
  Eyrie.Judge.States     第3層：規則を祖先の状態に当てる
  Eyrie.Judge.Join       先端を合わせる。解決で外すもの
  Eyrie.Exchange         位置の要約と不足分

testing/
  Eyrie.Testing.Bank      口座の応用
  Eyrie.Testing.Scenario  履歴の生成器
  Eyrie.Testing.Order     並べ方を試す部品（FR-EYR-118）

io/
  Eyrie.Open  Eyrie.Append  Eyrie.Import  Eyrie.Pack
  Eyrie.Erase Eyrie.Copy    Eyrie.Witness
```

`core`は入出力を持たない（FR-EYR-096）。`core`の`build-depends`に`directory`などを入れないことで守る。

## 1.3 分担

| 仕事 | eyrie | 利用側（OWL） |
|---|---|---|
| イベントの意味 | 知らない | 型、符号化、`step` |
| 登録・失効・縮小 | 組み合わせと境界を計算する | どのイベントがそれに当たるか、誰が行えるか |
| 署名 | 何に署名するか、いつ検証するか | 署名する関数と検証する関数、秘密鍵 |
| 暗号化 | 方式、封筒、鍵の用途の分離 | 鍵、配布 |
| 競合 | 見つける、材料を渡す | 選ぶ |
| 同期 | 何を送るか、受け取ったものをどう扱うか | 運ぶ（hushway）、相手の認証 |
| 時期 | 持たない | いつ統合し、いつまとめるか |

利用側の関数は、レコード一つにまとめて渡す（7章）。OWLと試験用の応用の二つの実装があるので、関数のレコードにする理由がある。

## 1.4 不変条件

後の章は、次を前提にする。それぞれを、一つの性質テストに対応させる。

| ID | 不変条件 |
|---|---|
| EI-1 | 履歴は親について閉じている |
| EI-2 | 履歴の根は一つで、ダイジェストが記録の同一性と一致する |
| EI-3 | 採否と状態は、履歴の集合と規則の版だけで決まる |
| EI-4 | 名前・大きさ・数・更新時刻・鍵の名前のほかに、平文で読めるものはない |
| EI-5 | 成功を返した追記は残る。失敗を返した追記は、履歴に現れない |
| EI-6 | 写しを消しても、答えは変わらない |
| EI-7 | 抹消した値は、宣言が届いた端末で復活しない |

EI-5の後半には例外がある。フォルダの同期に失敗したときは、記録されたかどうかを確かめられない。この場合は「失敗」ではなく`Uncertain`を返し、開き直すまで追記を断る（4.3節）。
