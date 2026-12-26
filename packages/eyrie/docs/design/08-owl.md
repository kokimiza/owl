# 8. OWLの載せ替え

載せ替えは、eyrieの記録層が単独で試験を通ってから始める。今の帳簿は読まず、作り直す。

## 8.1 置き換わるもの

行数は、2026-12-26のOWLの`src/`を数えたものである（コメントと空行を含む）。

| 今のモジュール | 行数 | 行き先 |
|---|---|---|
| `Store.Object`、`Store.Pack`、`Store.Layout`の一部 | 1,017 | 2章、4章 |
| `Crypto.Envelope`、`Crypto.ObjectFailure`、`Codec.Redactable`、`Codec.Json` | 648 | 2章 |
| `Store.Tx` | 1,339 | 4章、6章 |
| 証明のキャッシュと記録の写し | 324 | 6章 |
| `Store.Manifest`、`Store.MergeAttestation` | 519 | 2.7節、5.6節。統合の証明はなくなる |
| `Sync.Store` | 1,338 | 5章 |
| `Store.Migration` | 203 | なくなる。前の版を守る必要がないため |
| 基盤層の合計 | **5,388** | |
| `Domain.Book`の`Revocation`、`Withdrawal`、`Merge`、`TxHistory`、`Replay`、`Branch` | 832 | 3章。会計の競合の説明は残る |

- このほかに、`Backup`の761行の一部と、`Domain.Book.Admission`の252行の多くが減る。
- 代わりに、つなぐコードが増える。帳簿の値と`Application`・`Custody`の対応、失敗の言い換え、画面に出す採否の説明である。**差し引きで何行減るかは、載せ替えるまで分からない。** 基盤層で5,000行弱という見込みは、上の表と矛盾しない。
- なくなるコードはeyrieに移るだけで、リポジトリの全体では減らない。得るものは、会計を知らない所で、単独で試験できることである。

## 8.2 残るもの

| もの | 理由 |
|---|---|
| `Codec.Stored`（1,749行）、`Codec.Compact`（557行） | イベントの型の符号化と、速く読む形。利用側の仕事（FR-EYR-017）。JSONの値の型だけが変わる |
| `Crypto.KeyStore`、`Crypto.Recovery`、`Store.KeyEnvelope`、`Store.BookKey`、`Store.Identity` | 鍵の保管・配布・復旧（FR-EYR-002） |
| `Membership`、`Domain.Membership` | 役割の意味、招待、復旧。権限の集合だけをeyrieに渡す |
| `Engine`、`Ipc`、hushway | 運搬（FR-EYR-001） |
| `Originals`、`Storage` | 証憑の原本 |

## 8.3 対応

| OWL | eyrie |
|---|---|
| Tx | `events`のコミット |
| 統合Tx、解決Tx | `merge`、`resolution`のコミット。再生の順は持たない |
| 帳簿の作成、最初のOwnerの登録 | `root` |
| Peer、Actor、パスキー | 主体 |
| 失効、役割の引き下げ、利用者とパスキーの停止 | `Revoke`、`Withdraw` |
| 役割の引き上げ | 引き継ぎのある登録 |
| Membership Epoch | なくなる。境界は祖先で決まる。鍵の版は残る |
| Manifest | 位置の証言 |
| Quarantine | 保留と隔離。失効した端末の記録は、履歴に入れて除外する |
| `BookState`、`applyEvent` | `state`、`step`。検証と反映を一つにする |
| 試算用の帳簿（Sandbox） | 別の記録 |

最も手間がかかるのは`step`である。OWLは、統合のときに再生と残高の検査をまとめて行い、一件ごとの追記ではユースケースの中で検証している。`step`は、届いた一件が祖先の状態に対して正しいかを、イベントだけから判断しなければならない。OWLに以前からある残件「昇格時の会計検査」は、ここで片付く。3.7節の並べ替えの性質が、OWLのどの操作で破れるかを最初に調べる（E8）。

## 8.4 SQLite

SQLiteは、法定検索（取引年月日・金額・取引先）の索引にだけ使っていた。eyrieを待たずに、2026-12-26に外した。OWLはコマンドのたびに帳簿の状態をメモリに作るので、その後に別の索引を引く理由がなかった。測定はOWL設計書の12.4節に置く。

## 8.5 文書の変更

載せ替えと同時に改める。要件定義書のFR-MEM-003、FR-SYN-005、DEC-030、DEC-043、基本設計書の6.22.2節、6.25.6節、9.2〜9.7節、9.11節、9.13節、9.16節。載せ替えるまでは、今の文書と実装のままとする。
