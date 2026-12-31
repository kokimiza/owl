# 1. 構成

## 1.1 パッケージ

`packages/eyrie/` に、一つのcabalパッケージとして置く。中を四つのライブラリに分ける。

| ライブラリ | 中身 | 依存 |
|---|---|---|
| `eyrie` | 公開APIと、開く・書く手順 | `eyrie:core`、`eyrie:store` |
| `eyrie:core`（非公開） | 形式、採否、不足分の計算。純粋な関数だけ | `base`、`bytestring`、`containers`、`transformers`、`text`、`steady`、`crypton`、`ram` |
| `eyrie:store`（非公開） | 保存先の操作と、ローカルの実装。暗号文を置くだけで、中身は知らない | `eyrie:core`、`directory`、`filepath`、OSごとの`unix`か`Win32` |
| `eyrie:testing`（公開） | 障害を起こせる模擬のディスク、履歴の生成器、性質を試す部品 | `eyrie`、`QuickCheck` |

- 乱数は、暗号に使う`crypton`の`getRandomBytes`から取る。
- `aeson`、`uuid`、`time`、データベースのライブラリには依存しない。時刻は、利用側が付随情報として渡す。
- OWLのパッケージには依存しない。会計の語が公開する名前にないことと合わせて、CIで検査する（FR-EYR-099）。
- 閲覧の土台は、このパッケージの外に置く任意のパッケージ `eyrie-view` とする（10章）。記録層は通信、SQL、画面を持たず、`eyrie-view` を使わない応用にその依存を持ち込まない。
- 形式の見本、CHANGELOG、ベンチは、このパッケージの中に置く。`haraglide`、`hasskey`と同じ持ち方である。

## 1.2 モジュール

```
api/
  Eyrie                  記録の開始、追記、現在の状態、履歴と結果の読み取り
  Eyrie.Definition       イベントの意味と書く内容の定義、連名の指定
  Eyrie.Access           指定した時点の権限、封筒の鍵名、選択の確認
  Eyrie.Sync             端末間のやり取りと鍵到着後の再検査

src/                     公開しない（副ライブラリ engine）
Eyrie.Scope              記録を開いて使う範囲を囲む（7.2節）
Eyrie.Application        利用側が渡すもの（7章）
Eyrie.Interpret          本文を、利用側のイベントと足跡に読む
Eyrie.Survey             すべてのファイルを読む
Eyrie.Envelopes          封筒を開ける
Eyrie.Vouch              親から順に、署名を確かめて履歴に入れる
Eyrie.Sketch  Eyrie.Sharing
                         本文を手放した後に残す欄。同じ識別子を一つの値にする
Eyrie.Copy  Eyrie.Copy.Layout
                         確かめ終えたコミットの写し（6.2節）
Eyrie.Shelf              本文を、写しか元のファイルから読む
Eyrie.Range              本文を順に読んでは手放す（6.5節）
Eyrie.Record             開いた記録の値
Eyrie.Open  Eyrie.Append  Eyrie.Pack  Eyrie.Erase  Eyrie.Value
                         開く、書く、まとめる、抹消する、値を読む

store/
  Eyrie.Store            保存先の操作とパス
  Eyrie.Store.Files      書く手順。本物と模擬のディスクで共有する
  Eyrie.Store.Local      ローカルのファイル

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
  Eyrie.Testing.Passbook  口座の応用を、保存できる形にしたもの
  Eyrie.Testing.Disk      障害を起こせるディスク
  Eyrie.Testing.Scenario  履歴の生成器
  Eyrie.Testing.Fleet     仮想の時計の上で、10台をやり取りさせる模擬（9.5節）
  Eyrie.Testing.Order     並べ方を試す部品（FR-EYR-118）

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
| 閲覧 | 履歴・採否・系譜の表と、同じ端末で読む参照実装（`eyrie-view`、10章） | 表と列の宣言、表示名、分類と秘匿、主体と権限 |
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
