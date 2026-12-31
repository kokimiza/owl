# 7. API

7.1節から7.3節までのうち、「まだ作っていない」と書いたもの以外は、実装に合わせてある。次の三つは変えない。純粋な計算と入出力を分けること、失敗を型で返すこと、開いた記録が値であること。

## 7.1 利用側が渡すもの

```haskell
data Application permission event state violation = Application
    { ruling         :: Rules permission (Entry event) state violation         -- 3章。step、mayControl、選択
    , decodeEvent    :: Typed ValueRef -> Maybe event                          -- 知らない型・版なら Nothing
    , controlOf      :: event -> Maybe (Control permission)
    , reliesOn       :: Entry event -> Map Principal (Set permission)          -- 頼る主体（著者を含む）と、要る権限。使うなら連名も要る（3.4節）
    , erases         :: event -> Set ValueRef                                  -- 抹消の宣言
    , digests        :: Digests                                                -- 読めるダイジェストの方式と、書くときの方式
    , checkSignature :: event -> SignedMessage -> Signature -> Checked         -- 著者と連名を、登録したイベントの公開鍵で確かめる
    }
```

すべて純粋な関数で、どの入力にも値を返すこと（FR-EYR-065）。`step`には、3.7節の並べ替えの性質も求める。例外を投げたら、開くときは`CallbackThrew`、書くときは`CallbackRaised`を返し、何も書かない。ただし、状態の奥に遅延した例外までは捕まえられない。状態の欄は正格にする。

`decodeEvent`は、抹消できる値を参照で受け取る。中身を渡さない理由は4.5節にある。イベントを書くときは、型の名前と版を付けた文書（`Draft`）を渡す。eyrieがそれを`decodeEvent`で読み直してから採否を決めるので、書いたものと読めるものが食い違わない。連名で署名する主体と、その`Signer`は、追記なら`cosign`、解決なら`Choice`の`agreeing`に渡す。追記では、同じコミットで登録する主体を`EnrolledHere`とイベントの番号で指す。パスキーのように人の操作が要るものは、同じコミットのダイジェストに、著者に続けて署名する。

`digests`には`standardDigests`を渡す。中身は公開しないので、利用側が弱い方式を足すことはできない。試験だけが、二つ目の方式を足す。

`Entry`は、著者（`spokenBy`）、イベント（`spoken`）、付随情報（`about`）、競合を解いた理由（`because`。解決のほかは`Null`）を持つ。

写しを速く読む形は、`copying :: Maybe (FastCodec permission event)`で渡す。なければ、写しを作らない（6.2節）。

`Rules`の`powers`に、`mayControl`・`mayResolve`・`endorsing`・`isWeighty`を渡す（3.5・3.8節）。`mayControl`は、次の関数で権限の状態を読む。値の中身は公開しない。

```haskell
enrolmentOf      :: Principal -> Authority permission -> Maybe (Enrolment permission)
everyEnrolment   :: Authority permission -> Map Principal (Enrolment permission)   -- 失効したものも含む
activePrincipals :: Authority permission -> Map Principal (Set permission)         -- いま持つ権限
lingeringPrincipals :: Authority permission -> Map Principal (Set permission)      -- 登録が採用されていないのに、止められていないもの
isFounded        :: Principal -> Authority permission -> Bool                      -- その登録が採用されているか
introducers      :: Authority permission -> Map Principal Principal                -- 登録ごとの、それを書いた著者
keyHolders       :: Authority permission -> Map KeyName (Set Principal)            -- 鍵を渡した者と、渡された者
```

`step`に渡すものと、`authorityOf`が返すものでは、採用されていないコミットが登録した主体は`activePrincipals`に入らず、`lingeringPrincipals`に入る（FR-EYR-144）。有効な端末やパスキーの一覧は、`activePrincipals`から作る。`mayControl`に渡すものでも、書かれた時点の採否で断られた登録は、同じように分けてある（FR-EYR-146）。境界の外のものを除いて初めて断られた登録だけは、まだ分からないので、有効なものに入る。

入出力を伴うものは、別に渡す。

```haskell
data Custody = Custody
    { findKey       :: KeyName -> IO (Either KeyFailure (Maybe RecordKey))    -- 置き場を読めない／鍵がない
    , findDeviceKey :: IO (Either KeyFailure (Maybe DeviceKey)) }             -- 写しを守る、この端末だけの鍵

data Signer = Signer
    { scheme :: Text
    , sign   :: SignedMessage -> IO (Either KeyFailure ByteString) }
```

外の控えは、`attest`が返したものを利用側が置く（5.6節）。

書くときの鍵は、利用側に尋ねない。履歴から使える鍵の名前を求め（`safeKeys`、3.5節）、`findKey`で引く。使える鍵がなければ`NoSafeKey`を、手元になければ、その名前を`KeysMissing`で返す。

`RecordKey`は`Show`を持たない。失敗の値に、鍵・本文・イベントの中身を入れない（FR-EYR-097）。

`Eyrie.Definition` から `draft` と `cosign` を使う。本文は空にできない。付随情報がなければ `Null` を渡す。

```haskell
import Eyrie
import Eyrie.Definition (draft, cosign)

proposed events approver signer =
    cosign (Enrolled approver) signer (draft events Null)
```

`cosign` を重ねて同じ登録を二度指定すると `Left (DuplicateSigner …)` を返す。ここまでの構築は純粋で、署名は実際の書込み時に求める。

イベントを定義するときは `Eyrie.Definition` を修飾して読み込む。規則とイベントの解釈を渡す。標準のダイジェストを使い、検証済みの写しは明示した場合だけ作る。

```haskell
import Eyrie.Definition qualified as D

ledger = D.application rules D.Definition
    { D.decodeEvent = decode
    , D.controlOf = control
    , D.reliesOn = requiredPermissions
    , D.erases = erasedReferences
    , D.checkSignature = verify
    }
```

通帳の実例では `D.withCodec fastActs` を適用する。符号化を指定する場合は通常の復号と同じイベントを返すことを試験する。

## 7.2 開いた記録

```haskell
bindRecord        :: Application … -> Custody -> Store -> Binding …
withRecord        :: Depth -> Binding …
                  -> (forall s. Done (Record s …) -> IO a) -> IO (Either OpenFailure a)
withNewRecord     :: Binding … -> RecordName -> Founder -> Draft
                  -> (forall s. Done (Record s …) -> IO a) -> IO (Either (AppendFailure …) a)
withAdoptedRecord :: Application … -> Custody -> Store -> RecordName -> CommitId -> [ByteString]
                  -> (forall s. Done (Imported s …) -> IO a) -> IO (Either AdoptFailure a)

data Done a
completed :: Done a -> ([Warning] -> a -> b) -> b

position   :: Record s … -> Set (CommitRef s)             -- 採用された先端
locate     :: Record s … -> CommitId -> Maybe (CommitRef s) -- この記録にあれば、参照にする
refersTo   :: CommitRef s -> CommitId
calculated :: Record … -> Evaluation …                    -- reading、judgements、adoptedHeads、safeKeys などで読む
openedAt   :: Record … -> Depth                           -- 実際に確かめた深さ
readEntry  :: Record s … -> CommitRef s -> IO (Either Misread (Maybe (Entry event)))
troubles   :: Record … -> [Trouble]                       -- 使えないものと、その理由
erasures   :: Record … -> Set ValueRef                    -- 効いている抹消の宣言
notArrived :: Record … -> Set ValueRef                    -- 宣言がないのに、中身がない
readValue  :: Record … -> ValueRef -> IO (Either ReadFailure Found)   -- Present / Erased / NotArrived
```

`readValue`は、宣言があれば、ファイルにまだ値が残っていても`Erased`を返す。

**記録の取り違えは、型が断る（FR-EYR-094）。** `s`は、開くたびに違う型になる目印である。追記の根拠、裏書きの相手、解決で外すもの、読むコミット、範囲の端は`CommitRef s`で受け取るので、別の記録のものを渡すと型検査で止まる。`forall s`のため、記録も参照も、渡した関数の外へ持ち出せない。外へ返すのは、識別子や計算した結果にする。同じ記録を二度開いたときも、目印は別になる。

- 識別子（`CommitId`）は、どの記録のものかを型に持たない。イベントの中に書き、ほかの端末とやり取りするためである。参照にするには、`locate`でこの記録にあることを確かめる。
- 主体（`Principal`）と値の参照（`ValueRef`）には、目印を付けていない。どちらもイベントの中に現れる値だからである。別の記録のものを渡すと、型では止まらず、実行したときに`UnknownAuthor`や`NoSuchValue`などで断る。
- 参照は、足した後の新しい値でも使える。先端でなくなっていれば、`append`は`NotAHead`を返す。
- 目印のない開き方（`openRecord`など）は、パッケージの中だけにある。試験は、ディスクを差し替えて何度も開くので、それを使う。

```haskell
data Reading s state violation
    = Agreed (Position s) state
    | Conflicted (Conflict s state violation)  -- 合わない組、共通の祖先、分岐ごとの状態

data Judgement s violation
    = Adopted
    | Unauthorised (NonEmpty (Refusal …))      -- 書いた時点で、書いてよくなかった
    | BeyondBoundary (NonEmpty (CommitRef s))  -- 原因になった失効や縮小
    | Violates violation
    | DoesNotJoin (Clash s violation)          -- 合わない先端を合わせている
    | MisplacedDrops (Set (CommitRef s))       -- 解決の外す指定が誤っている
    | Groundless (CommitRef s)                 -- 土台になる状態がない
    | Unfounded (NonEmpty Principal)           -- 採用されていないコミットが登録した主体に頼る
```

解決で外したコミットは、採用のままである。外すのは採否ではなく、いまの先端の選択だからで、`setAside`で別に尋ねる。

`reading`は、競合を一つの状態に見せかけない。`Agreed`でなければ、状態を取り出せない（FR-EYR-052）。

### 一度だけ使える主体の選択

`withRecordChoosing depth binding choose visit` は選択のない規則で開き、`choose` に主体ごとの候補を渡す。返すのは選択した主体とコミットの対応だけ。空ならそのまま、選択があれば同じ読取り結果から採否を計算し直す。`Eyrie.Access.selectedUses` で適用した選択を確認する。

候補外は `OutsideCandidates`、控えを読めなければ `SelectionReadFailed`、開けなければ `SelectionOpenFailed`。既に選択を指定した規則は `AlreadySelected` で断る。失敗までに出た警告も返す。選択は履歴に書かない。

### 指定した時点の権限と鍵

`Eyrie.Access` の `authorityAt record ref` は指定したコミットでの権限を返す。追記時に改めて検査する。`keyNameAt record ref` は送れる封筒の鍵名を返す。封筒を渡せない場合は `WithheldEnvelope`、読めない場合は `UnreadableHeader`、鍵名が一致しない場合は `DifferentKeys` を返す。

### 履歴の範囲

`Range s permission` は構築子を隠す。通帳で前回の確認点 `base` から今回の `top` までに増えた採用コミットを数える例。

```haskell
history r top base =
    foldCommits r (excluding (Set.singleton base) (ancestorsOf (top :| [])))
        (\n j -> if isAdopted (judgedAs j) then n + 1 else n) (0 :: Int)
```

`ancestorsOf` は指定点自身を含む。複数の点なら祖先の和集合を取る。`rangeFrom` は集合を受け取り、空なら対象は空。`rangeTips` は指定点を返す。`wholeRange` は除外された記録も含める。`excluding` は指定点とその祖先を差し引き、`matching` は足跡の条件を追加する。繰り返し指定すると除外は和集合、条件は論理積になる。読めなければ `Left Misread` を返す。

`current record` は採用された先端を合わせた状態を返す。競合した場合は枝ごとの状態を返す。`problems record` は読めなかった記録を示す。合意していても別に確認する。`completed done use` は警告の一覧と結果をこの順で `use` に渡す。

## 7.3 変える操作

```haskell
append        :: Record s … -> CommitRef s -> Principal -> Signer -> Draft
              -> IO (Either (AppendFailure …) (Done (Record …)))
isPackDue     :: Record … -> Bool
pack          :: Record … -> IO (Either StoreFailure (Done (Record …)))
mergeHeads    :: Record … -> Principal -> IO (Either (AppendFailure …) (Done (Record …)))
resolve       :: Record s … -> Principal -> Signer -> Choice s -> IO (Either (AppendFailure …) (Done (Record …)))
endorse       :: Record s … -> CommitRef s -> Principal -> Signer -> Draft -> IO (Either (AppendFailure …) (Done (Record …)))
importCommits :: Record … -> [ByteString] -> IO (Either ImportFailure (Done (Imported …)))
greet         :: Record … -> Principal -> IO (Either ShareFailure Greeted)
serves        :: Record … -> Principal -> Bool
respond       :: Record … -> Principal -> Principal -> ParcelLimit -> ByteString -> (ByteString -> IO ()) -> IO (Either ShareFailure (Done ()))
receiveParcel :: Record … -> Principal -> (Attachment -> Bool) -> ByteString -> IO (Either ShareFailure (Done (Received …)))
attest        :: Record … -> Principal -> Signer -> [ByteString] -> IO (Either AttestFailure ByteString)
shed          :: Record … -> Principal -> Int -> IO (Either ShedFailure (Done (Record …)))
finishErasure :: Record … -> IO (Done (Record …))
```

- `append`は、根拠にした先端を引数に取る。採用された先端のどれかでなければならない。競合していても、一つの分岐に追記できる（FR-EYR-051）。
- 返すのは新しい記録の値と、警告の一覧である。古い値も読める。古い値で追記すれば`HeadsMoved`になる（FR-EYR-095）。
- 抹消は、宣言のイベントを`append`すれば続けて行う。`finishErasure`は、警告`ErasureUnfinished`が付いたときに、やり直すためのものである。
- `respond`は、抹消した値を除けない記録と、その子孫だけを渡さず、`ErasureWithheld`で知らせる。
- `respond`に渡す上限（`ParcelLimit`）は、運び手が包む前の、伝文の大きさである。最大のコミットが一つも入らない値は、`mkParcelLimit`が断る。
- 統合、解決、裏書き、取り込みは、5章のとおりである。`mergeHeads`は署名を取らない。だれが作っても同じになるためである。引数の主体は、鍵を選ぶのに使う。
- `endorse`は`append`と別の名前にする。間違って裏書きしないためである（FR-EYR-103）。裏書きしても採用されないもの（規則や権限で断られたもの）には、何も書かずに`NotRestorable`を返す（FR-EYR-145）。

`AppendFailure`の主なものは次のとおりである。

| 値 | 意味と、次にすること |
|---|---|
| `HeadsMoved` | ほかの書き手が進めた。開き直して、判断からやり直す |
| `Unsound`、`FilesLost` | 使えないコミットがある、ファイルがなくなった。直すまで書けない |
| `NotAdopted` | 規則が採用しない。採否の理由が付く |
| `NoSafeKey`、`KeysMissing`、`KeysUnread` | 使ってよい鍵がない、持っていない、置き場を読めない |
| `Uncertain` | 記録されたか確かめられない。開き直して確かめる |
| `NotStored` | 保存先の失敗。何も記録していない |

非同期例外は、そのまま伝える（FR-EYR-066）。

### 鍵を取り込んだ後の再検査

`Eyrie.Sync` の `afterDelivery got delivery` には、受信成功時の `Done (Received …)` と、端末に鍵を取り込んだ結果を渡す。鍵が増えなければ `NoKeysAdded` で `ReceivedOnly` を返す。`KeysAdded` なら保留を再検査する。`Rechecked received again` では両方の採否変更を確認し、`recordNow again` から続ける。`RecheckFailed received failure` の場合は受信済みの結果を確認してから復旧する。警告は発生順に `completed` で受け取る。

## 7.4 使う側から見た例

```haskell
withRecord Compared (bindRecord ledger custody store) \opened ->
    completed opened \warnings record -> do
        reportWarnings warnings
        case problems record of
            p : ps -> reportIncomplete (p : ps)
            [] -> case current record of
                Conflicted conflict -> explainConflict conflict
                Agreed _ state -> showState state
```

試験用の応用は、口座の入出金だけの小さなものにする。登録・失効・消し込み・締めを持ち、OWLに頼らずに3章のすべてを試せるようにする。公開の条件である「OWL以外の、小さな応用」（要件定義書10.4節）を兼ねる。
