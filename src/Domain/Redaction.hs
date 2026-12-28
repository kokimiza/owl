{- | 例外的な削除（設計書 9.15, DEC-022, DEC-031）のドメインの判断。

確定した記録は変えない。原本の削除は、保存義務を評価し直して削除できる場合（6.20.6 canRelease）だけ許し、
削除の宣言（'OriginalRedacted'）と、原本のすべての所在の削除（'LocationRemoved'）を一つの判断として返す。
削除の宣言は評価の結果（妨げる理由がないこと）を持つ。原本の実体の削除は Infrastructure が宣言の後で行う。

自由記述の値（摘要・取引先名・メモなど、'redactableFields'）の抹消は、値が帳簿の記載事項なら、その記録に関わる
最も遅い日の課税期間について帳簿の保存期間が過ぎたと計算できる場合だけ許す（計算できなければ拒否する）。
控え（メモ・注記）は帳簿の記載事項ではないので、理由を記録して消せる。宣言（'ValuesRedacted'）に従って、
値の実体は Infrastructure が各端末で消す（9.15.3）。
-}
module Domain.Redaction
    ( RedactionCommand (..)
    , RedactionEvent (..)
    , RedactionError (..)
    , ValueNature (..)
    , redactableFields
    , RedactableValue (..)
    , RedactedValue (..)
    , RedactionBasis (..)
    , RedactionState
    , emptyRedactions
    , isRedacted
    , isValueRedacted
    , RedactionContext (..)
    , decideRedaction
    , keptOriginal
    , keptValue
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.LegalRule.Ref (LegalRuleRef)
import Domain.Preservation (BooksRetention (..), ReleaseBlocker)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, failure, toEither)
import Domain.Storage (LocationId, StorageEvent (..))


-- | 自由記述の欄の性質。保存期間の評価が要るかを決める。
data ValueNature
    = -- | 帳簿の記載事項になりうる値（摘要・取引先・品目・取込の原文など）
      BookEntry
    | -- | 帳簿の記載事項ではない控え（メモ・注記）
      SideNote
    deriving stock (Data, Eq, Generic, Show)


{- | 抹消できる欄（イベントの中の欄の名前）と、その性質（9.15.1）。金額・日付・勘定科目・識別子・状態と、照合・規則の適用に使う
文字列（科目名・規則の条件など）、訂正や取消の理由（経緯の記録）は含めない。
-}
redactableFields :: Map Text ValueNature
redactableFields =
    Map.fromList
        ( [ (field, BookEntry)
          | field <-
                [ "acquisitionSource"
                , "contract"
                , "contractTitle"
                , "counterpartyKana"
                , "counterpartyName"
                , "counterpartyPaymentTerms"
                , "description"
                , "dfContent"
                , "dfCounterpartyName"
                , "dfIssuer"
                , "dfRecipient"
                , "issueCell"
                , "items"
                , "projectTitle"
                , "rawCells"
                , "recipient"
                , "resourceName"
                , "rowErrorCells"
                , "rowCounterparty"
                , "rowDescription"
                , "rowReference"
                , "serialNumber"
                , "storedArtifactOriginalName"
                ]
          ]
            <> [ (field, SideNote)
               | field <-
                    [ "completedNote"
                    , "contractNote"
                    , "costNote"
                    , "differenceNote"
                    , "draftedSummary"
                    , "issueNote"
                    , "jlMemo"
                    , "liMemo"
                    , "memo"
                    , "reportNote"
                    , "storedLinkNote"
                    , "storedNote"
                    ]
               ]
        )


{- | 抹消する値：記録した Tx・Tx の中の値の番号・欄の名前と、その値の記録に関わる最も遅い日
（同じ記録に触れるすべての Tx の会計日・記録日のうち最も遅いもの。期間の途中で参照された値を早く消さないため）、
値を持つ証憑（証憑の記録なら、その保存義務も評価する）。
-}
data RedactableValue = RedactableValue {
    valueTx :: Id 'KTx
    , valueSlot :: Int
    , valueEvent :: Int
    -- ^ 値を持つイベントの、Tx の中の番号
    , valueField :: Text
    , valueLastDay :: Day
    , valueEvidence :: [Id 'KEvidence]
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 抹消を許した根拠。
data RedactionBasis
    = -- | 帳簿の記載事項ではない控え
      NotBookEntry
    | -- | 帳簿の保存期間が過ぎた（計算に使った規則）
      BooksRetentionExpired [LegalRuleRef]
    deriving stock (Data, Eq, Generic, Show)


data RedactedValue = RedactedValue {
    redactedTx :: Id 'KTx
    , redactedSlot :: Int
    , redactedEvent :: Int
    , redactedField :: Text
    , redactedLastDay :: Day
    -- ^ 宣言したときの、値の記録に関わる最も遅い日。消す前に確かめ直すときのもとにする
    , redactedBasis :: RedactionBasis
    }
    deriving stock (Data, Eq, Generic, Show)


data RedactionCommand
    = -- | 証憑の原本を削除する。保存義務を評価し直す日
      RedactOriginal (Id 'KEvidence) Reason Day
    | -- | 記録した自由記述の値を抹消する。保存期間を評価する日
      RedactValues (NonEmpty RedactableValue) Reason Day
    deriving stock (Data, Eq, Generic, Show)


data RedactionEvent
    = -- | 削除した原本・理由・評価した日・削除した所在
      OriginalRedacted (Id 'KEvidence) (Id 'KArtifact) Reason Day [LocationId]
    | -- | 抹消した値・理由・評価した日
      ValuesRedacted (NonEmpty RedactedValue) Reason Day
    deriving stock (Data, Eq, Generic, Show)


data RedactionError
    = EvidenceNotFound (Id 'KEvidence)
    | AlreadyRedacted (Id 'KEvidence)
    | -- | 保存義務が続く（E-PRS-002 ObligationActive）
      ObligationActive [ReleaseBlocker]
    | -- | 帳簿の保存期間が過ぎていない（値の番号・関わる最も遅い日・状態。E-PRS-002）
      BooksStillRetained Int Day BooksRetention
    | -- | 抹消できない欄（E-RED-001）
      NotRedactable Text
    | -- | 抹消済みの値（E-RED-002）
      ValueAlreadyRedacted (Id 'KTx) Int
    | -- | 消す先の記録が帳簿にない
      ValueTargetUnknown (Id 'KTx)
    deriving stock (Data, Eq, Generic, Show)


-- | 宣言した抹消：原本と、値（Tx と番号）。
data RedactionState = RedactionState {
    originalsRedacted :: !(Set (Id 'KArtifact))
    , valuesRedacted :: !(Set (Id 'KTx, Int))
    }
    deriving stock (Data, Eq, Generic, Show)


emptyRedactions :: RedactionState
emptyRedactions = RedactionState Set.empty Set.empty


isRedacted :: Id 'KArtifact -> RedactionState -> Bool
isRedacted a = Set.member a . originalsRedacted


isValueRedacted :: Id 'KTx -> Int -> RedactionState -> Bool
isValueRedacted tx slot = Set.member (tx, slot) . valuesRedacted


data RedactionContext = RedactionContext {
    artifactOf :: Id 'KEvidence -> Maybe (Id 'KArtifact)
    , hasSeenRedaction :: Id 'KEvidence -> Bool
    -- ^ その原本の抹消の宣言を、一つでも知っているか
    , blockersOn :: Day -> Id 'KEvidence -> [ReleaseBlocker]
    , activeLocationsOf :: Id 'KEvidence -> [LocationId]
    , booksRetentionOn :: Day -> Day -> BooksRetention
    -- ^ 評価する日・値に関わる最も遅い日
    }


{- | 削除の判断（集約横断。保存義務・所在・証憑を一つの判断にする）。
保存義務の評価で妨げる理由が一つでもあれば、何も返さない。
-}
decideRedaction
    :: RedactionContext
    -> RedactionCommand
    -> RedactionState
    -> Either [RedactionError] ([RedactionEvent], [StorageEvent])
decideRedaction context (RedactValues values r today) state =
    (\redacted -> ([ValuesRedacted redacted r today], [])) <$> toEither (traverse judge values)
    where
        judge v =
            check
                (not (isValueRedacted (valueTx v) (valueSlot v) state))
                (ValueAlreadyRedacted (valueTx v) (valueSlot v))
                *> ( RedactedValue (valueTx v) (valueSlot v) (valueEvent v) (valueField v) (valueLastDay v)
                        <$> basisOf context today v
                   )
decideRedaction context (RedactOriginal e r today) state = case artifactOf context e of
    Nothing -> Left [EvidenceNotFound e]
    Just artifact
        | isRedacted artifact state && hasSeenRedaction context e -> Left [AlreadyRedacted e]
        | problems@(_ : _) <- keptOriginal context today e -> Left problems
        | otherwise ->
            let
                locations = activeLocationsOf context e
            in
                Right
                    ( [OriginalRedacted e artifact r today locations]
                    , [LocationRemoved l r today | l <- locations]
                    )


-- | 原本を消せない理由。なければ消せる。
keptOriginal :: RedactionContext -> Day -> Id 'KEvidence -> [RedactionError]
keptOriginal context today e = [ObligationActive blockers | blockers@(_ : _) <- [blockersOn context today e]]


-- | 値を消せない理由。なければ消せる。
keptValue :: RedactionContext -> Day -> RedactableValue -> [RedactionError]
keptValue context today = either id (const []) . toEither . basisOf context today


-- | 値の抹消を許す根拠。
basisOf :: RedactionContext -> Day -> RedactableValue -> Validation [RedactionError] RedactionBasis
basisOf context today v = case Map.lookup (valueField v) redactableFields of
    Nothing -> failure [NotRedactable (valueField v)]
    Just SideNote -> pure NotBookEntry
    Just BookEntry
        | blockers@(_ : _) <- concatMap (blockersOn context today) (valueEvidence v) ->
            failure [ObligationActive blockers]
        | otherwise -> case booksRetentionOn context today (valueLastDay v) of
            BooksReleased refs -> pure (BooksRetentionExpired refs)
            retained -> failure [BooksStillRetained (valueSlot v) (valueLastDay v) retained]


applyEvent :: RedactionState -> RedactionEvent -> RedactionState
applyEvent state = \case
    OriginalRedacted _ artifact _ _ _ ->
        state {originalsRedacted = Set.insert artifact (originalsRedacted state)}
    ValuesRedacted values _ _ ->
        state {
            valuesRedacted =
                foldl' (\s v -> Set.insert (redactedTx v, redactedSlot v) s) (valuesRedacted state) values
            }
