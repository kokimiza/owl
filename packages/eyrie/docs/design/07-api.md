# 7. API

名前と型の案である。実装しながら変わりうるが、次の三つは変えない。純粋な計算と入出力を分けること、失敗を型で返すこと、開いた記録が値であること。

## 7.1 利用側が渡すもの

```haskell
data Application permission event state violation = Application
    { rulesVersion  :: RulesVersion                 -- step や mayControl を変えたら上げる
    , encodeEvent   :: event -> Typed Document      -- 型の名前と版を付ける
    , decodeEvent   :: Typed Document -> Either Undecodable event
    , fastCodec     :: Maybe (FastCodec event)      -- 写しを速く読む形（6.2）
    , initialState  :: state
    , step          :: Standpoint -> Commit event -> state -> Either violation state   -- 3.6
    , controlOf     :: event -> Maybe (Control permission)
    , mayControl    :: Authority permission -> Signed permission -> Control permission -> Bool
    , chosen        :: Map Principal CommitId       -- 一度だけ使える主体が二度使われたとき、人が選んだ使用
    , relies        :: Commit event -> Map Principal (Set permission)   -- 頼る主体（著者を含む）と、要る権限
    , erases        :: event -> [ValueRef]               -- 抹消の宣言
    , verify        :: PublicKey -> SignedMessage -> Signature -> Bool
    }
```

すべて純粋な関数で、どの入力にも値を返すこと（FR-EYR-065）。`step`には、3.7節の並べ替えの性質も求める。

`mayControl`は、次の関数で権限の状態を読む。値の中身は公開しない。

```haskell
enrolmentOf      :: Principal -> Authority permission -> Maybe (Enrolment permission)
everyEnrolment   :: Authority permission -> Map Principal (Enrolment permission)   -- 失効したものも含む
activePrincipals :: Authority permission -> Map Principal (Set permission)         -- いま持つ権限
```

入出力を伴うものは、別に渡す。

```haskell
data Custody = Custody
    { recordKey  :: KeyName -> IO (Either KeyFailure (Maybe SecretKey))      -- 鍵がない／置き場を読めない
    , deviceKey  :: IO (Either KeyFailure SecretKey)                          -- 写しのため
    , signAs     :: SignedMessage -> IO (Either KeyFailure Signature)
    , lastSeen   :: Checkpoint                                                -- 外の控えの読み書き
    }
```

書くときの鍵は、利用側に尋ねない。履歴から使える鍵の名前を求め（`safeKeys`、3.5節）、`recordKey`で引く。使える鍵がなければ`NoSafeKey`を、手元になければ、その名前を返す。

`SecretKey`は`Show`を持たない。失敗の値に、鍵・本文・イベントの中身を入れない（FR-EYR-097）。

## 7.2 開いた記録

```haskell
withRecord
    :: Application permission event state violation
    -> Custody -> Store -> Depth
    -> (forall s. Record s permission event state violation -> IO a)
    -> IO (Either OpenFailure a)
```

`s`は記録ごとに違う型になる。ある記録の位置やコミットの参照を、別の記録に渡すと型が合わない（FR-EYR-094）。

```haskell
position   :: Record s … -> Position s
reading    :: Record s … -> Reading s state violation
judgements :: Record s … -> Map (CommitRef s) (Judgement s violation)
health     :: Record s … -> Health            -- Sound / Damaged と、どの深さで確かめたか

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
```

解決で外したコミットは、採用のままである。外すのは採否ではなく、いまの先端の選択だからで、`setAside`で別に尋ねる。

`reading`は、競合を一つの状態に見せかけない。`Agreed`でなければ、状態を取り出せない（FR-EYR-052）。

## 7.3 変える操作

```haskell
append
    :: Record s … -> CommitRef s -> Meta -> NonEmpty event
    -> IO (Either (AppendFailure violation) (Appended s …))

importCommits :: Record s … -> [Envelope] -> IO (Either ImportFailure (Imported s …))
mergeHeads    :: Record s … -> IO (Either (MergeFailure s state violation) (Appended s …))
resolve       :: Record s … -> Resolution s -> Meta -> IO (Either (AppendFailure violation) (Appended s …))
pack          :: Record s … -> IO (Either StoreFailure (Record s …))
finishErasure :: Record s … -> IO (Either StoreFailure (Record s …))
endorse       :: Record s … -> CommitRef s -> Meta -> NonEmpty event -> IO …   -- 除外されたものを親にする
```

- `append`は、根拠にした先端を引数に取る。採用された先端のどれかでなければならない。競合していても、一つの分岐に追記できる（FR-EYR-051）。
- 返すのは新しい記録の値と、警告の一覧である。古い値も読める。古い値で追記すれば`HeadsMoved`になる（FR-EYR-095）。
- `endorse`は`append`と別の名前にする。間違って裏書きしないためである（FR-EYR-103）。

```haskell
data AppendFailure violation
    = HeadsMoved | NotAHead | Refused violation | NotPermitted | TooLarge Int Int
    | RecordDamaged | Uncertain | KeyUnavailable KeyFailure | StoreFailed StoreFailure
    | CallbackFailed
```

`CallbackFailed`は、利用側の関数が例外を投げたことを示す。何も書かない。非同期例外は、そのまま伝える（FR-EYR-066）。

## 7.4 使う側から見た例

```haskell
withRecord ledger custody store Collated \record ->
    case reading record of
        Conflicted conflict -> showChoices conflict
        Agreed at balance
            | [head] <- positionHeads at ->
                append record head now (Withdrawn 60 :| []) >>= either explain done
            | otherwise -> mergeHeads record >>= …
```

試験用の応用は、口座の入出金だけの小さなものにする。登録・失効・消し込み・締めを持ち、OWLに頼らずに3章のすべてを試せるようにする。公開の条件である「OWL以外の、小さな応用」（要件定義書10.4節）を兼ねる。
