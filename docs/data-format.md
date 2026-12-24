# OWL のデータ形式

この文書は、OWL が帳簿のフォルダに書くデータの形式を、別の実装でも読めるように公開するものです（DR-041）。設計の背景と詳しい規則は、基本設計書 9 章（[`docs/design/09-persistence/`](design/09-persistence/README.md)）にあります。

形式はすべて版を持ちます。版が新しすぎるもの・知らない種類のものは、OWL は読まずに拒否し、更新を案内します。保存したオブジェクトは書き換えません。古い版は、読み込むときに新しい版へ変換します。

## 1. 帳簿のフォルダ

```
<book>/
  owl.toml                               帳簿の識別（平文。秘密を含まない）
  store/
    objects/<先頭2文字>/<object-id>.owl  保存オブジェクト（追記のみ）
    manifests/<peer-id>.owl              端末ごとの最新の Manifest
  .owl/                                  端末ローカル（正本ではない。バックアップに含めない）
```

```toml
[book]
format = 2                                  # 帳簿の形式。2 = Canonical Store
id = "0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e0"  # 帳簿（Repository）の ID
organization = "…"                          # 組織の ID
```

証憑の原本は `store/` に置きません。登録した保存先にあり、正本には暗号化した所在と内容のハッシュだけを記録します。

## 2. Envelope（保存オブジェクトの外側）

すべての保存オブジェクトと Manifest は、次のバイト列です。

```
"OWLOBJ\n"            7 バイトの magic
<見出し>              正規化 JSON（1024 バイト以下）
"\n"
<nonce>               24 バイト（オブジェクトごとに乱数）
<暗号文>               XChaCha20-Poly1305。末尾 16 バイトが認証タグ
```

見出しは、次のキーだけを持つ正規化 JSON です。

```json
{"aead":"xchacha20poly1305/1","format":2,"keyRef":{"kind":"DEK","version":3},"objectId":"…","repository":"…"}
```

- 追加認証データ（AAD）は `"OWLOBJ\n" ‖ 見出し ‖ "\n"` です。オブジェクトの ID と帳簿の ID を AAD に含むので、オブジェクトを別の ID や別の帳簿に差し替えると復号に失敗します。
- `objectId` は UUIDv7 で、内容から導きません（内容のハッシュではありません）。
- 見出しを読み直して正規化し、元のバイト列と一致しなければ拒否します。
- 鍵の版は 1 以上です。

## 3. 平文（署名付きのオブジェクト）

暗号文を開くと、次の正規化 JSON が出てきます。

```json
{"body":{…},"kind":"Tx","signature":{"alg":"ed25519/1","epoch":12,"peer":"…","value":"<16進>"},"values":[["<ソルト>","<値>"],null]}
```

- 最上位の欄は `body`・`kind`・`signature` と、摘要・取引先名・メモなどの自由記述を持つ Tx の `values` だけです。ほかの欄があるオブジェクトは読みません。
- 自由記述の値は `body` に入れず、代わりに `{"alg":"sha256/redaction/1","value":"<16進>"}` を置きます。値そのものは `values` に、`body` の `events` をキーの辞書順にたどった順で `[ソルト, 値]` として並べます。後から抹消した値は `null` です。`values` は署名の対象の外にあるので、抹消しても署名と Tx の参照は変わりません。
- 署名は Ed25519 で、対象は `"owl/sig/1/" ‖ kind ‖ 正規化した body` です。`body` の `peer`・`epoch` と、`signature` の `peer`・`epoch` は一致しなければなりません。
- 署名してから暗号化します。誰が書いたかは、組織の構成員にしか見えません。
- 統合 Tx（`MergeTx`）は署名を持たず（`signature` の端末が null）、内容は親から計算し直して確かめます。

### 正規化 JSON

- RFC 8785（JSON Canonicalization Scheme）。キーは辞書順、空白なし、UTF-8。
- JSON の数値は ±(2^53−1) の範囲の整数（版・Epoch・件数）だけです。それ以外の数値を含む本文は、署名も検証も拒否します。
- **金額は最小通貨単位の 10 進の文字列**です（`Int64` を超える金額も正確に表します）。
- 日付は `YYYY-MM-DD`、日時は UTC の ISO 8601（末尾 `Z`）です。
- 構成子：引数のないものは文字列、レコードは `{"tag": 構成子名, フィールド…}`、位置引数は `{"tag": 構成子名, "contents": …}` です。

## 4. Tx

```json
{
  "format": 2,
  "repository": "…",
  "tx": "…",
  "link": …,
  "peer": "…",
  "epoch": 12,
  "actor": …,
  "recordedAt": "2027-03-01T09:00:00Z",
  "events": [ {"v": 2, …}, … ]
}
```

- `link` は親の関係です（最初の Tx・一つの親・統合・競合の解決）。親は `{"tx": Tx の ID, "digest": TxDigest}` の組で参照します。
- `TxDigest`（`sha256/tx/1`）は正規化した Tx の `body` の SHA-256 です。親の `TxDigest` を含むので、末端の `TxDigest` が一致すれば、そこから辿れるすべての Tx が一致します。
- 因果関係は親の集合で表します。`recordedAt` は表示用で、順序の根拠にしません。
- イベントはそれぞれ `v`（イベントの形式の版。今は 2）を持ちます。イベントの種類の一覧は基本設計書の[付録 C](design/appendix-c-events.md) です。
- 同じ ID で内容の違う Tx は不正（Equivocation）として拒否します。

## 5. Manifest

端末ごとに一つ、`store/manifests/<peer-id>.owl` に置く、署名付きの目録です（`kind` は `Manifest`）。

```json
{"createdAt":"…","epoch":3,"format":1,"peer":"…","previous":…,"repository":"…","seq":128,"tips":[{"digest":…,"tx":"…"}],"txCount":18342}
```

- `seq` は端末ごとに増え続け、`previous` は直前の Manifest の `ManifestHash`（`sha256/manifest/1`）です。巻き戻しの検出に使います。
- `tips` は Tx DAG の末端の集合です。全オブジェクトの一覧は持ちません。

## 6. 鍵の包装（KeyEnvelope）

データ暗号化鍵（DEK）・証憑暗号化鍵（EEK）を端末の鍵交換鍵で包んだもので、Envelope で暗号化せず、署名付きの正規化 JSON として `store/objects/` に置きます。包装は X25519 ＋ HKDF-SHA256 ＋ XChaCha20-Poly1305（`x25519-hkdf-xchacha/1`）、HKDF の info は `"owl/key-wrap/1" ‖ 帳簿 ‖ 鍵の種類 ‖ 版 ‖ 受け取る端末` です。

## 7. ハッシュ

用途ごとに別の値です。アルゴリズム ID の違うハッシュは比べません。

| アルゴリズム ID | 対象 |
| --- | --- |
| `sha256/tx/1` | Tx の正規化した `body` |
| `sha256/manifest/1` | Manifest の正規化した `body` |
| `sha256/object/1` | Envelope のバイト列全体（鍵なしの照合：転送・バックアップ） |
| `sha256/evidence/1` | 証憑の原本のバイト列 |
| `sha256/redaction/1` | ソルト（16 進の文字列）と自由記述の値を UTF-8 でつないだもの |

## 8. バックアップ

`owl backup` は `<名前>.owlbak/` に `owl.toml`・`store/`（暗号化されたまま）・`backup-manifest.json`（平文の目録。各オブジェクトの `sha256/object/1`・Manifest の `seq`・末端の `TxDigest` と Tx の数）を書きます。詳しくは [`docs/backup.md`](backup.md) です。

## 9. hushway・shittaka との IPC

Protocol Buffers（パッケージ `owl.ipc.v1`・`owl.search.v1`）を、4 バイトのビッグエンディアンの長さを前置して送ります。定義は [`proto/owl/ipc/v1/ipc.proto`](../proto/owl/ipc/v1/ipc.proto)・[`proto/owl/search/v1/search.proto`](../proto/owl/search/v1/search.proto) で、符号化の例は同じフォルダの `vectors.txt` です（Rust と Haskell の両方のテストが同じ例を使います）。読み取りは厳格で、最短でない varint・未定義の列挙値・長さの合わない識別子を拒否します。接続は利用者だけが使える口に限り、起動時に標準入力で渡す 256 ビットのトークンと接続元のプロセス ID で相手を確かめます（基本設計書 9.9.3）。

## 10. 端末間の通信

QUIC（ALPN `owl/1`）です。HTTP/3 は使いません。相手の認証は、TLS Exporter の値・双方の Peer ID・組織 ID・帳簿 ID・ALPN・Membership Epoch・プロトコルの版・接続上の役割に、各端末の Peer 署名鍵で署名して行います（基本設計書 9.10）。
