# 12. eyrie をアプリケーションから使う

**承認待ちの設計案**。比較の基準は `8526cd84`。現行の契約は [7章](07-api.md)。以下の新しい名前は提案で、まだパッケージからは呼べない。[利用箇所の付表](12-usage.md)と併せて読む。

## 12.1 最初に書けてほしいコード

たとえば通帳の残高を読む人は、保存先と鍵を指定し、警告、読み切れなかった箇所、残高が一つに決まるかを判断できればよい。履歴を自分で評価する必要はない。

```haskell
showBalances store keys =
  withRecord Compared (bindRecord passbook keys store) (\opened ->
    completed opened \ws r -> do
      reportWarnings ws
      case problems r of
        p : ps -> reportIncomplete (p : ps)
        [] -> case current r of
          Agreed heads balances -> display heads balances
          Conflicted conflict   -> explain conflict)
  >>= either reportOpenFailure pure
```

例の `report…`、`display`、`explain` は利用側の IO。ここでは不完全な残高を表示しない方針を選んだ。競合を調べるツールは同じ記録から枝別に読める。`Compared` は通常の照合、完全検査には `Whole` を明示する。名前だけを比較する `Listed` は高度な入口に限定する。型クラスのインスタンスはモジュール別に隠せないので、列挙で選べないよう `Depth` の `Enum` と `Bounded` は外す。完全検査でも開けたことと全件が使えることは別に確認する。

**評価**。既に `Application` が純粋な判定、`Draft` が書く内容、`Range` が読む条件、`Record s` が開いた時点を表す。これらは残す。困るのは [唯一の入口](../../api/Eyrie.hs) で、初めて開く人にも `advance`、`Batch`、`Proof`、`FastCodec` まで同列に見え、`result` だけ取れば警告が消え、`wholeRange` と採用先端が異なることも分かりにくい点だ。成功例から次に処理すべき分岐が見えるようにする。

## 12.2 OWL が知っている手順と責任の移し先

[全直接 import と周辺の利用側](12-usage.md)のうち本体は36ファイル。下の短いファイル名は [Lineage](../../../../src/Infrastructure/Lineage/) 配下を指す。試験のために必要な詳細まで通常の入口に置く理由はない。

| 現在の根拠 | eyrie にまとめること | OWL に残すこと |
|---|---|---|
| [Application](../../../../src/Infrastructure/Lineage/Application.hs) の `bookApplication`、Ruling、Spoken、Codec/{Compact,Document,Remark,Stored} | 署名文の構築、共通の値、参照、標準ダイジェスト、写しを使わない初期設定 | 組織と帳簿の結合、`decideAgain`、必要な権限、イベント版、正規形検査、独自符号化の等価性 |
| [Recording:153–193](../../../../src/Infrastructure/Lineage/Recording.hs#L153) と OpenBook/Peers/Recovery | 一度だけ使える主体の候補を列挙し、指定した候補だけを照合して再評価する手順 | 控えの読出し・真正性、候補の表示、人が選ぶこと。控えが未着なら別候補で代用しない |
| [Planning.draftOf](../../../../src/Infrastructure/Lineage/Planning.hs) と [Recording.recordPlanned](../../../../src/Infrastructure/Lineage/Recording.hs#L377) | 空でない本文、付随情報、連名の重複検査、根の登録位置の検査 | 支配・事実・抹消の順、摘要、承認者の特定、`SignerMissing`、復旧用の次の封筒を先に置く判断 |
| [Line.ownFirst](../../../../src/Infrastructure/Lineage/Line.hs#L125)、[Chronicle](../../../../src/Infrastructure/Lineage/Chronicle.hs#L185)、Recording の `recordKeyNameFor` | 祖先差分、参照の所属、鍵名を得るための足跡とヘッダの対応 | 自端末の枝を優先する方針、Tx ID の変換、表示版、監査用の除外理由 |
| Signing、KeyRing、Envelope、RecoveryKey、Store/BookKey、OpenBook/{Actor,Peers/Rotation} | 鍵の要求、署名対象、登録と署名の照合、鍵の使用可否 | Ed25519・パスキーの処理、組織の検証、保管・配付・更新先、端末と主体の対応 |
| [Exchange:94–136](../../../../src/Infrastructure/Lineage/Exchange.hs#L94)、Attesting、Sync/{Handler,Overview}、OpenBook/Peers/Response | 受信結果から新しい記録を取り出すこと、鍵到着後の保留再検査、警告と証言結果の引継ぎ | 接続認証、登録前か拒否かの区別、付帯物の許可と鍵取込、送信上限、通信終了の判断 |
| Sync/Store/{Merge,Resolve}、Line、OpenBook/Session/{Lineage,UseCase,UseCase/Prepare,Check}、Sandbox | 合意・競合・採否の参照、書込時の先端再検査、統合と解決の検証 | 仕訳の可否、統合を試す時機、捨てる祖先と理由、締め、検査モード、試行用の規則 |
| Unveil、OriginalErasure、Originals/Redact、OpenBook/Redaction | 値の未着と抹消の区別、採用された宣言の反映、物理消去の再試行 | 表示文、法定保存、原本への許可、端末ごとの消去確認。原本は eyrie の値とは別物 |
| [Trouble](../../../../src/Infrastructure/Lineage/Trouble.hs#L37)、Recording の `afterWriting`、`tidied` | 成功と警告を組で渡す。保守の失敗で確定済みの追記を失敗に戻さない | `OpenLineage` による存在型での保持、利用者への通知、復旧控えの保存、保守の予算 |

特に `attach` と `append`、受信と端末の鍵保管は別々に失敗する。一括して「成功／失敗」だけを返す補助関数にすると、再試行で二重記録を作る。既存の [8章](08-owl.md) と [11章](11-owl-interplay.md) の呼び手の義務は、移せるものを試験で確認するまでは残す。

## 12.3 Ecto から何を採るか

| 調べたもの | eyrie での判断 |
|---|---|
| [Ecto の構成](https://hexdocs.pm/ecto/Ecto.html) と [Schema](https://hexdocs.pm/ecto/Ecto.Schema.html) | アプリケーションが宣言する内容と保存の実行を分ける。`Application` にイベントの意味を一度書く。テーブル、関連の自動読込、マクロは導入しない |
| [Changeset](https://hexdocs.pm/ecto/Ecto.Changeset.html) の外部入力の絞り込みと保存時の制約 | `Draft` を純粋に構築し、重複などは署名前に返す。採否、権限、先端の移動は実行時にも必ず調べる。検証済みという永続的な印は付けない |
| [Query の実装](https://github.com/elixir-ecto/ecto/blob/v3.15.0/lib/ecto/query.ex#L115-L166) の局所的な束縛と合成 | `Range` を値で渡し、別の関数が条件を追加しても既存の絞込みを消さない。本文を読む前の条件に限定する |
| [Multi の契約](https://hexdocs.pm/ecto/Ecto.Multi.html) と [実装](https://github.com/elixir-ecto/ecto/blob/v3.15.0/lib/ecto/multi.ex) の名前付き操作、事前検査と実行中の検査 | 一つの `Draft` の順序と失敗した署名者を追えるようにする。別々のコミットや端末 IO にロールバックを約束しない |
| [Repo](https://hexdocs.pm/ecto/Ecto.Repo.html) と Hex の実例 [User](https://github.com/hexpm/hexpm/blob/main/lib/hexpm/accounts/user.ex)・[Users](https://github.com/hexpm/hexpm/blob/main/lib/hexpm/accounts/users.ex#L6-L40) | Hex では登録の入力欄と検証を User に置き、Users は条件を作って `Repo.one` などに渡す。eyrie では保存先・鍵の取得方法・規則を一組にして開く。グローバルな接続、暗黙の著者、可変の現在状態は置かない |

宣言は内容、範囲、実行環境の三つを独立に組み合わせる。安全な通常経路は警告も競合も分岐に現れる。高度な操作は目的別のモジュールから発見でき、失敗の型から次の行動を引けるようにする。

## 12.4 公開契約

### 入口の分け方

| 読む順 | 公開するもの | 表現を隠すもの |
|---|---|---|
| `Eyrie` | 作成・開始、追記、現在、履歴の基本、`Reading(..)`、`Done` の分解、失敗・警告の分岐 | `Binding`、`Record`、`CommitRef`、`Draft`、`Range`、`Done` の構築子と更新用フィールド |
| `Eyrie.Definition` | アプリ作者向け。`Application` の定義、`Rule`、`Powers`、`Control`、`Entry` の読取り、`Typed`、`Document`、`Custody`、`Signer`、署名の検査結果 | ダイジェストの内部表現、署名対象の組立て、写し。外部実装が値を返すために必要な構築子は公開 |
| `Eyrie.History`、`Eyrie.Access` | 条件の合成、値、採否、権限、復旧候補、統合・解決・裏書き。`Choice` は捨てる祖先、理由、付随情報、連名をすべて指定する | 評価途中の状態、権限表、足跡の構築。判定結果の構築子と読取り用関数は公開 |
| `Eyrie.Sync`、`Eyrie.Maintenance` | 挨拶、応答、受信、待機、証言、付帯物、消去完了、整理。上限と許可関数は必須のまま | 受信の途中状態、ファイル配置 |
| `Eyrie.Advanced` | 純粋な `evaluate`・`advance`、`Evaluation`、`calculated`、既存の封筒・要約・取込、`withAdoptedRecord`、`FastCodec`、ダイジェスト選択、監査用の詳細 | 内部モジュール一括公開はしない。ここでも参照の偽造、検証の迂回は不可 |

各モジュールに明示的な export リストを置く。同じ型を共有し、値の変換層を増やさない。`Eyrie` のシグネチャに現れる型はそこから名前を参照できるようにする。実装専用の棚、パックの位置、判定用の内部番号、ファイルの原子的な入替えは非公開。パッケージ外から公開ライブラリだけを使う試験で境界を固定する。高度な入口も互換性の対象に含める。

### 定義と開始

以下は提案する型の抜粋。`p e st v` は権限、イベント、状態、違反。`R` と `Written` は紙面上の略記。`Binding` は純粋な引数の組で接続も鍵の中身もキャッシュしない。

```haskell
type R s p e st v = Record s p e st v
type Written s p e st v = Either (AppendFailure p v) (Done (R s p e st v))

application :: Rules p (Entry e) st v -> Definition p e -> Application p e st v
data Definition p e = Definition
  { decodeEvent    :: Typed ValueRef -> Maybe e
  , controlOf      :: e -> Maybe (Control p)
  , reliesOn       :: Entry e -> Map Principal (Set p)
  , erases         :: e -> Set ValueRef
  , checkSignature :: e -> SignedMessage -> Signature -> Checked }
bindRecord :: Application p e st v -> Custody -> Store -> Binding p e st v
withRecord :: (Eq v, Ord p) => Depth -> Binding p e st v
           -> (forall s. Done (R s p e st v) -> IO a) -> IO (Either OpenFailure a)
withNewRecord :: Ord p => Binding p e st v -> RecordName -> Founder -> Draft
              -> (forall s. Done (R s p e st v) -> IO a)
              -> IO (Either (AppendFailure p v) a)
data Founder = Founder { registrationIndex :: Int, foundingSigner :: Signer }
completed :: Done a -> ([Warning] -> a -> b) -> b
```

`Definition` には利用側が必ず指定する純粋な関数だけをまとめる。`application` は `standardDigests` と `copying = Nothing` から始める。既存の OWL と通帳は高度な設定で今の codec とダイジェストを明示的に復元する。`Rules.chosen` は明示したまま。署名の常時成功、権限不要、抹消なしをライブラリが仮定しない。`Founder` は根のどの登録で署名するかを示す。位置は既存のイベント列のゼロ起点で、範囲・登録内容・署名は根を作る時に検証する。通常の追記に根の情報を持ち回らない。

`completed` は警告なしでも一度呼ぶ。`Done` の `result` 単独の出口は通常・高度とも作らない。Haskell で引数の無視は防げないため、警告の完全な伝達は結合試験でも調べる。`Binding` に最後の `Record`、署名者、親、深さは保持しない。新規作成後も再開後もスコープは毎回新しい。

### 作る、確認する、実行する

```haskell
draft :: NonEmpty (Typed Plain) -> Document Plain -> Draft
cosign :: Enrollee -> Signer -> Draft -> Either DraftError Draft
data DraftError = DuplicateSigner Enrollee
append :: (Eq v, Ord p) => R s p e st v -> CommitRef s -> Principal -> Signer
       -> Draft -> IO (Written s p e st v)
current :: R s p e st v -> Reading st v
problems :: R s p e st v -> [Trouble]
position :: R s p e st v -> Set (CommitRef s)
locate :: R s p e st v -> CommitId -> Maybe (CommitRef s)
authorityAt :: Ord p => R s p e st v -> CommitRef s -> Maybe (Authority p)
mergeHeads :: (Eq v, Ord p) => R s p e st v -> Principal -> IO (Written s p e st v)
resolve :: (Eq v, Ord p) => R s p e st v -> Principal -> Signer -> Choice s
        -> IO (Written s p e st v)
```

`draft` は本文と付随情報の両方を要求する。付随情報なしは `Null`。`cosign` は同じ登録を二度指定しても上書きしない。異なる表現で同じ主体を指す場合や著者との重複は現行の実行時検証を残す。署名者を検査のために先に呼ばない。任意のプレビューを採用保証として返さない。`current` と `problems` は既存の `reading . calculated` と `troubles` の公開先を整理したもの。`authorityAt` は `authorityOf (calculated r) (refersTo ref)` と同じ時点を問い合わせる。書込許可を予約しない。

### 履歴は範囲を決めてから読む

```haskell
wholeRange :: R s p e st v -> Range s p
ancestorsOf :: NonEmpty (CommitRef s) -> Range s p
excluding :: Set (CommitRef s) -> Range s p -> Range s p
matching :: (Footprint p -> Bool) -> Range s p -> Range s p
foldCommits :: R s p e st v -> Range s p -> (a -> Judged p e v -> a)
            -> a -> IO (Either Misread a)
readEntry :: R s p e st v -> CommitRef s -> IO (Either Misread (Maybe (Entry e)))
readValue :: R s p e st v -> ValueRef -> IO (Either ReadFailure Found)
```

`wholeRange` は除外も含む全履歴。`ancestorsOf` は指定した各点自身を含む祖先の和集合。`excluding` は指定点自身と祖先を差し引き、反復時は除外集合の和を取る。`matching` は論理積。いずれも既存の [Range](../../src/Eyrie/Range.hs) に落ち、順序は変えない。足跡だけでは採否を判定できない。採用分だけなら畳込みで `isAdopted (judgedAs j)` を調べる。抹消可能な値も要る場合だけ `foldWithValues` を使う。本文のない統合は `Right Nothing`、読めない場合は `Left`。現行の空の開始集合を使う高度な呼び手には `rangeFrom :: Set (CommitRef s) -> Range s p` を残し、空を全件とは解釈しない。

### 高度な操作で順序依存を減らす

* 復旧の選択は `withRecordChoosing` に限って二段階にする。この操作では既存の `chosen` が空であることを確認してから選択なしで開き、`contested` だけを利用側に渡す。返された選択が候補の部分写像であることを確かめる。空ならそのまま、選択があれば同じ深さで最初から評価し直す。途中で入力が変わった場合は候補の照合をやり直し、古い選択を適用しない。前後の警告を順に渡す。選択読出しの失敗、候補外、開けない場合を区別し、最初の警告も失敗とともに返す。スコープをまたいで持つのは ID だけ。
* 鍵名は `keyNameAt` で指定した参照の全封筒を確認する。移動、読めないヘッダ、鍵不足、名前の不一致を区別する。`recordKeyNameFor` の Tx からの検索と曖昧さの拒否は OWL に残す。
* 同期は `receiveParcel` の `Done (Received …)` を保つ。`afterDelivery` は受信済みの結果に対し、利用側が鍵を取り込んだ結果を明示して呼ぶ。鍵が増えた場合だけ現行の `importCommits now []` を実行する。受信時と再検査時の `Imported` は別々に返し、同じ ID の採否変更を単純な Map の和で消さない。再検査失敗時も受信済みの結果が残る。

```haskell
withRecordChoosing :: (Eq v, Ord p) => Depth -> Binding p e st v
  -> (Map Principal (Set CommitId) -> IO (Either err (Map Principal CommitId)))
  -> (forall s. Done (R s p e st v) -> IO a)
  -> IO (Either (SelectionFailure err) a)
keyNameAt :: R s p e st v -> CommitRef s -> IO (Either HeaderFailure (Maybe KeyName))
data Delivery = KeysAdded | NoKeysAdded
afterDelivery :: (Eq v, Ord p) => Done (Received s p e st v) -> Delivery
              -> IO (Done (DeliveryResult s p e st v))
data DeliveryResult s p e st v
  = ReceivedOnly (Received s p e st v)
  | Rechecked (Received s p e st v) (Imported s p e st v)
  | RecheckFailed (Received s p e st v) ImportFailure
```

受信と再検査の警告は発生順に外側の `Done` にまとめる。`Rechecked` では後者の記録から続行し、`RecheckFailed` では再送の前に保存状態を確認する。

`SelectionFailure` は控えの取得失敗（`err`）、候補外、入力変更、`OpenFailure` を分ける。`HeaderFailure` は `OfferFailure`、ヘッダ破損、不一致を分け、送れなかった封筒を存在しないと推定しない。

この三つは OWL 固有の状態を受け取らずに既存の手順を表現できる場合だけ採用する。特に二度目の評価で入力の同一性を確認できない実装では、単純な再オープンを一貫した読取りと称さない。選択なしの再読込からやり直すか、変更を明示して停止する。

## 12.5 OWL での書き方の比較

同じ入力を使う抜粋。現行欄は変数名を短縮した。`cfg = bindRecord app keys at`、`evs` は符号化済みの空でない列。`ws` を受け取る側は必ず既存の通知に加える。各行は独立した使用場面である。

| 場面 | 現行 | 提案 | 判断の変化 |
|---|---|---|---|
| 定義 | `Application rules decode control relied erased verify standardDigests (Just fastSpoken)` | `withCodec fastSpoken (application rules owlDefinition)` | 標準方式の組立てを外し、OWL の予測規則・署名検査を維持 |
| 作成 | `withNewRecord app keys at name 0 signer first opened` | `withNewRecord cfg name Founder{registrationIndex=0, foundingSigner=signer} first opened` | 数値と署名者が何を指すか明示。次の封筒は従来どおり先に置く |
| 開始 | `openWithChoices … Map.empty` → `reconsiderRecoveryAt` → 条件付きで再び `openWithChoices` | `withRecordChoosing depth cfg savedSelections opened` | OWL は候補に対する控えを返す。照合と警告の連結を移す |
| 追記 | `append r parent who signer (Draft evs info Map.empty)` | `append r parent who signer (draft evs info)` | 単独署名で内部の Map は不要。連名は下記 |
| 状態 | `reading (calculated r)` と `troubles r` | `current r` と `problems r` | 評価器を import せず、合意と欠落を別々に確認 |
| 履歴 | `(wholeRange r){upTo=Set.singleton top, notIn=Set.singleton base}` | `excluding (Set.singleton base) (ancestorsOf (top :\| []))` | 既存の除外条件を後段で消せない。`foldCommits` と `readEntry` は共通 |
| 権限 | `authorityOf (calculated r) (refersTo top)` | `authorityAt r top` | 参照を生の ID に戻さず、どの枝の権限かを維持 |
| 競合 | `reading (calculated r)` → `Conflicted c` → `resolve r who signer choice` | `current r` → `Conflicted c` → 同じ `resolve` | 捨てる祖先、理由、署名を省略しない。合意時の `mergeHeads` は別操作 |
| 同期 | `recordNow (imported (result got))` → 鍵が増えれば `importCommits now []` | `afterDelivery got delivery` | 空の伝文を渡す知識を除く。受信結果は再検査失敗時にも残る |
| 抹消 | `Draft (removal :\| []) info Map.empty` → 追記 → `finishErasure` | `draft (removal :\| []) info` → 追記 → 必要時に新しい記録で `finishErasure` | 同じ宣言を使う。物理消去の警告を追記の失敗と混同しない |
| 警告 | `OpenLineage (result d) (map StorageNotice (warnings d))` | `completed d (\ws r -> OpenLineage r (map StorageNotice ws))` | 成功値を取り出す場所で警告の行き先が見える |

連名のある `Planning.draftOf` では `traverse` で署名者を集めて `Draft` の表現に渡す代わりに、各要求に対して次の関数を `foldM` する。既に Map 化して重複を消した入力には検査が効かないため、重複の有無を確認したい処理は元の要求列を渡す。

```haskell
addSigner d (enrollee, key) = do
  signer <- maybe (Left (SignerMissing key)) Right (signerOf key)
  first InvalidDraft (cosign enrollee signer d)
```

`InvalidDraft` は OWL の `Unplanned` に追加する変換先。`withCodec :: FastCodec p e -> Application p e st v -> Application p e st v` は高度な設定。控えの選択、鍵の取込、警告の翻訳まで抽象化しない。特に `draftOf` 全体や `OpenLineage` は削除できない。削除対象は内部表現の組立て、`Range` のフィールド更新、選択後の開き直し、ヘッダ列の一致確認、空の取込に限る。

## 12.6 OWL 以外の例　共同で使う通帳

[通帳の定義](../../testing/Eyrie/Testing/Passbook.hs) と [根・入金・失効の例](../../test/Passbooks.hs) を移植する。以下は提案 API の使用例で、`bankRules`、`neededBy`、`verifyBank` 等は元の通帳の同じ処理を切り出したもの。例の `dismissing` も試験用の固定スコープ `Record ()` から任意の `Record s` に一般化する。試験用の `signerFor`、固定鍵、署名の模擬実装は本番に持ち込まない。外部利用例では内部テスト用の `createRecord` や `CommitRef` 構築子は使わない。

```haskell
passbook = withCodec fastActs (application bankRules Definition
  { decodeEvent = decoded
  , controlOf = \case Governing c _ -> Just c; _ -> Nothing
  , reliesOn = neededBy
  , erases = \case Erasing ref -> Set.singleton ref; _ -> Set.empty
  , checkSignature = verifyBank })

start :: Store -> Custody -> RecordName -> Signer -> NonEmpty (Typed Plain)
      -> (forall s. Done (Record s Permission Act Balances Problem) -> IO a)
      -> IO (Either (AppendFailure Permission Problem) a)
start store keys name founder rootEvents visit =
  withNewRecord (bindRecord passbook keys store) name
    (Founder 0 founder) (draft rootEvents Null) visit

deposit r parent me signer amount =
  append r parent me signer (draft (banking (Deposit 0 0 amount) :| []) Null)

history r top base =
  foldCommits r (excluding (Set.singleton base) (ancestorsOf (top :| [])))
    (\n j -> if isAdopted (judgedAs j) then n + 1 else n) (0 :: Int)
```

`visit` は `forall s. Done (Record s Permission Act Balances Problem) -> IO a` のコールバックとして明示的に型を与える。`rootEvents` は `foundingFor` と同じ順に、創設者、共同管理者、両者への鍵の委託、初回入金を並べる。`neededBy` は著者だけでなく承認者の `Approve` も要求する。開始後の操作は次のとおり。

| 目的 | アプリが書く処理 |
|---|---|
| 開き直して残高を表示 | 12.1 の `showBalances`。`Agreed` の先端が複数なら先頭を勝手に親にしない。`position r` から選んだ親で `deposit` し、成功結果の新しい記録を使う |
| 入金を調べる | `history r top base` は採用コミット数で、入金件数とは違う。個別の入金は `locate r id` の成功時に `readEntry r ref` で取得し、`spoken` の `Banking (Deposit …)` を取り出す。採否は `judgedAs` で別に確認する |
| 共同管理者を外す | `authorityAt r top` で `holds me Manage` を確認し、`append r top me signer (draft (dismissing r) Null)`。`dismissing` は対象の `Revoke` と残る者への新鍵の `Entrust` を作る。権限表示だけで許可しない |
| 二つの引出しが両立しない | `Conflicted c` なら `branches c` と `clash c` を提示。`clashing c` が空でも三枝以上の競合はあり得る。本人が選んだ `Choice removed why info cosigners` を `resolve r me signer` に渡す。理由を自動生成しない |
| 別の端末に送る | 登録済みなら `greet r me` の `toSend` を相手に送り、相手は認証した相手 ID とともに `respond remote them me limit bytes send`。`asking` が `ForAttachmentsOnly` なら鍵が届いてから再度挨拶。未登録経路へ拒否時に切り替えない |
| 受け取る | `receiveParcel r me allowed bytes` 成功後に許可した鍵を取り込み `afterDelivery got KeysAdded` または `NoKeysAdded`。`findings`、`unwelcome`、`turnedAway`、`notHeld`、`changed` と警告を表示。鍵保管が失敗した場合も受信済みの結果を報告する |
| メモを抹消する | `noting text` を書いた際の値参照を指定して `append r top me signer (draft (erasing ref :\| []) Null)`。新しい記録の `readValue` で `Erased` と `NotArrived` を分ける。`finishErasure` の警告を保存する |
| 失敗から復帰する | 次の分岐を作成・入金・解決の各結果に適用する。開始時の `OpenFailure`、読取りの `Misread`、受信時の `ShareFailure` は別に扱う |

```haskell
case answer of
  Left HeadsMoved      -> reopenAndDecide
  Left NotAHead        -> askForParent
  Left (Uncertain err) -> reconcileBeforeRetry err
  Left (NotStored err) -> reportStorage err
  Left failure         -> explainFailure failure
  Right done           -> completed done \ws next -> reportWarnings ws >> continue next
```

`Uncertain` は記録が見えていても永続化が不確かな場合。開き直して対象の取引が存在するか照合し、無条件に再送しない。`Unsound` では欠落を調べる。`NoSafeKey` は新鍵の委託、`KeysMissing` は既存鍵の取得、`WrongSigner` は登録と署名者の照合、`NotAdopted` は判定理由の提示に進む。診断に署名文、平文、秘密鍵を含めない。

## 12.7 守る契約と検証

| 境界 | 承認後に先に書く試験 |
|---|---|
| 開いた記録は不変 | 別の保存先と同じ保存先の再開の両方で `CommitRef s` の混用がコンパイルに失敗する。`coerce` でも通らない。古い `Record` の読取り結果は追記で書き換わらない。同じ `s` の古い親でも書込時の検査を通さない |
| ID と権限 | `locate` は存在の確認だけで採用や先端の保証をしない。`Principal` と `ValueRef` は `s` を持たないため、他の記録の値、未登録、失効、鍵不一致を実行時に検査。`Rules.chosen` の選択は履歴の外に置き、候補未着・競合追加・再評価失敗を試す |
| 保存と署名 | [2章](02-format.md) の既存ベクトル、同一入力での署名対象、既存記録の読戻し、鍵配付、連名順、重複・不足・誤署名、未知の版、抹消スロットを比較。乱数を固定できない試験は復号して比較する。保存形式の版を上げない |
| 判定と履歴 | [3章](03-judgement.md) と比較試験で採否、拒否理由、権限、全枝の状態を照合。無作為の DAG に対し旧範囲の集合差と新しい範囲の順序・件数を比較。並行失効、過剰消込、三枝競合、統合本文なしを含む |
| 障害と消去 | [4章](04-storage.md)・[6章](06-opening.md) に沿い、保存前、保存の成否不明、保存後の保守、消去途中それぞれで障害を注入。再追記の有無、警告、欠落、写しの消去、`Whole` が写しを使わないことを確認。過去の読取りで既に渡した平文の回収は約束しない |
| 同期 | [5章](05-exchange.md)・11.10節に沿い、未登録、失効、順序逆転、鍵だけの到着、拒否する付帯物、隔離・容量不足、証言、再検査失敗を含める。通信中は `shed` しない。受信ごとに新しい記録を使い、送受信を終えてから整理する |
| 開発者体験 | パッケージ外の通帳例を公開 API だけでコンパイルし、上の10場面を実行。別記録の参照、`Draft` の直接構築、`Range` の上書きが失敗する負の試験と、同じ環境で正しい例が通る対照を置く。初見の利用者が警告・競合・鍵不足から復帰できるか確認 |

評価指標は、通常の入金に内部モジュール・手組みの署名文・連名用 Map が各0、履歴差分で書き換える内部欄が0、通常の残高照会で `Evaluation` への直接依存が0、再検査後に消える受信結果が0。追加した型は異なる失敗や判断を表すものに限る。単に名前を付け替えた操作を新旧二重に保守しない。

## 12.8 実施順と設計書への影響

1. **今回は設計の承認まで**。[9章](09-plan.md) の E9、OWL の課題管理表、性能・同期の合否は変更しない。E9 の残件数や完了の根拠にこの文書を算入しない。作業中の付帯物と受信上限の変更は基準に含めず、統合後に差分を調べ直す。
2. 承認後、独立した変更として既存の通帳と OWL の振舞いを試験に固定する。まず並行作業と重ならない定義・履歴の合成と利用例から始める。実装時に [1章](01-architecture.md) のモジュール表と7章の契約、Haddock の最初の例を一緒に直す。
3. `Binding`、`Done`、`Draft` を移し、通帳、比較試験、OWL の順に利用側を更新する。`Recording` と `Exchange` の変更は E9 の当該作業が統合された後に行う。8章と11章は、移管した責任と利用側に残る義務を対応させる。要件・保存モデル・判定規則は変更しない。
4. 通常経路が固まってから復旧・鍵名・同期の高度な操作を検証する。再利用の根拠がない補助関数は OWL に残す。公開面の縮小は全利用側を移した同一変更内で完結させる。リリース前のため互換用モジュールや旧形式を読む分岐は作らない。
5. `just lint`、eyrie と比較試験、`just test`、Windows と Ubuntu のビルド、実端末間の同期、既存の再オープン計測を確認する。メモリ・時間は同じ記録・深さ・鍵・実行条件で比較する。E9 の規模目標を満たしたという判定は別に行う。

**承認の対象**は、通常の入口の縮小、明示的な警告処理、純粋な構築と合成、利用者に残す判断、および上の移行順。保存形式の変更、自動の競合解決、署名や権限の既定化、派生状態の新規保存は含まない。
