{- | 変更履歴（@owl log@、設計書 6.14.2、FR-HIS-001・FR-HIS-002・FR-DST-006）。

Tx DAG を位相順に並べ、Tx ごとに親・統合や競合の解決であること・記録日時・利用者・作成した端末・
変更内容（イベントの種類）・理由・付いたラベルを示す。識別子を指定すれば、その記録に関わる Tx だけを示す。
統合 Tx と解決 Tx は必ず示し、除外した Tx も示す。会計上の訂正の連鎖（@owl trace@）とは別物である。
-}
module Query.Log
    ( LogEntry (..)
    , TxKind (..)
    , LogError (..)
    , transactionLog
    , eventNames
    , mentionedIds
    )
where

import Data.Char (isAsciiUpper, isHexDigit)
import Data.Data (Data, cast, gmapQ, showConstr, toConstr)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Event (DomainEvent (..), touchedRecordKinds, touchedRecords)
import Domain.Label (LabelEvent (..), LabelName)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..), Kind (KTx), idPrefixes)
import Domain.Shared.Reason (Reason)


-- | Tx の種類。競合の解決 Tx は、除外した Tx と理由を持つ（9.11.7）。
data TxKind
    = OrdinaryTx
    | MergeTx
    | ResolutionTx [Id 'KTx] Text
    deriving stock (Eq, Show)


data LogEntry = LogEntry {
    logTx :: Id 'KTx
    , logParents :: [Id 'KTx]
    , logKind :: TxKind
    , logRecordedAt :: UTCTime
    , logActor :: Actor
    , logPeer :: Maybe UUID
    -- ^ Tx を作成した端末（読み込んだ正本に記録されたもの）
    , logEvents :: [Text]
    -- ^ イベントの種類（記録に残る名前）
    , logReasons :: [Reason]
    , logLabels :: [LabelName]
    , logRecords :: [(Maybe Text, UUID)]
    {- ^ Tx が触れた記録の識別子（Tx 自身は除く）と、その種類の接頭辞（@JE@ など。分からなければ 'Nothing'）。
    @owl log@・@owl explain@ で辿れる（FR-DIF-010）
    -}
    }
    deriving stock (Eq, Show)


data LogError
    = -- | Tx DAG として並べられない
      LogLineage [LineageError]
    | -- | 指定した識別子に当たる記録がない
      UnknownTarget Text
    | -- | 指定した識別子が複数の記録に当たる
      AmbiguousTarget Text
    | -- | 識別子の書式の誤り
      MalformedTarget Text
    deriving stock (Eq, Show)


transactionLog
    :: Map.Map (Id 'KTx) UUID -> Maybe Text -> [(TxHeader, [DomainEvent])] -> Either LogError [LogEntry]
transactionLog authors target history = do
    ordered <- either (Left . LogLineage) (Right . lineageOrder) (linearize (map fst history))
    chosen <- traverse (findTarget history) target
    pure
        [ entry h es
        | h <- ordered
        , let
            es = Map.findWithDefault [] (txId h) events
        , maybe True (concerns h es) chosen
        ]
    where
        events = Map.fromList [(txId h, es) | (h, es) <- history]
        labels =
            Map.fromListWith
                (flip (<>))
                [(tx, [name]) | (_, es) <- history, LabelEvent (LabelAttached name tx) <- es]
        entry h es =
            LogEntry {
                logTx = txId h
                , logParents = txParents (txLink h)
                , logKind = case txLink h of
                    Merges _ _ -> MergeTx
                    Resolves _ _ excluded reason -> ResolutionTx excluded reason
                    _ -> OrdinaryTx
                , logRecordedAt = txRecordedAt h
                , logActor = txActor h
                , logPeer = Map.lookup (txId h) authors
                , logEvents = eventNames es
                , logReasons = concatMap reasonsIn es
                , logLabels = Map.findWithDefault [] (txId h) labels
                , logRecords =
                    let
                        Id own = txId h
                    in
                        [ (Map.lookup kind idPrefixes, u)
                        | (u, kind) <- Map.toList (Map.delete own (foldMap touchedRecordKinds es))
                        ]
                }
        concerns h es u = Id u == txId h || any (Set.member u . touchedRecords) es


-- | 識別子（正式な UUID・@接頭辞-末尾桁@・末尾 6 桁以上の 16 進数）に当たる記録を、Tx と記録が言及する識別子から探す。
findTarget :: [(TxHeader, [DomainEvent])] -> Text -> Either LogError UUID
findTarget history raw = case UUID.fromText (T.toLower raw) of
    Just u -> if u `Set.member` known then Right u else Left (UnknownTarget raw)
    Nothing
        | T.length digits < 6 || not (T.all isHexDigit digits) -> Left (MalformedTarget raw)
        | otherwise -> case [u | u <- Set.toList known, T.toLower digits `T.isSuffixOf` hex u] of
            [] -> Left (UnknownTarget raw)
            [u] -> Right u
            _ -> Left (AmbiguousTarget raw)
    where
        -- 接頭辞（大文字）を除いた桁
        digits = case T.breakOn "-" raw of
            (p, rest) | not (T.null rest) && T.all isAsciiUpper p -> T.drop 1 rest
            _ -> raw
        known = Set.fromList (mentionedIds history)
        hex = T.filter (/= '-') . UUID.toText


-- | 履歴の Tx と、Tx が触れた記録の識別子（@owl log@ に渡せるもの。重複を含みうる）。
mentionedIds :: [(TxHeader, [DomainEvent])] -> [UUID]
mentionedIds history =
    [ u
    | (h, es) <- history
    , let
        Id tx = txId h
    , u <- tx : concatMap (Set.toList . touchedRecords) es
    ]


-- | イベントの名前（変更履歴と、承認の対象の表示に使う）。
eventNames :: [DomainEvent] -> [Text]
eventNames = concatMap eventName


-- | イベントの種類の名前（記録に残る構成子の名前）。
eventName :: DomainEvent -> [Text]
eventName = gmapQ (T.pack . showConstr . toConstr)


-- | イベントが持つ理由。
reasonsIn :: Data d => d -> [Reason]
reasonsIn x = maybe (concat (gmapQ reasonsIn x)) pure (cast x)
