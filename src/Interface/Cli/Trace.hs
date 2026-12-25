-- | 説明系の照会のコマンドの構文（@owl trace@・@owl graph@・@owl explain@、設計書 6.13・11.2）。
module Interface.Cli.Trace
    ( TraceAction (..)
    , GraphFilter (..)
    , noFilter
    , ExplainTarget (..)
    , AsOfInput (..)
    , traceCommand
    , graphCommand
    , explainCommand
    )
where

import Control.Monad (guard)
import Data.Char (isUpper, toLower)
import Data.List (stripPrefix)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength)
import Text.Read (readMaybe)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Shared.DateRange (DateRange, mkDateRange)
import Interface.Cli.Args
import Query.Traceability (Direction (..), NodeKind, RelationKind)


-- | 説明系の照会（設計書 11.2 の trace・graph・explain）。識別子はまだ解決していない文字列。
data TraceAction
    = TraceAction Text Direction
    | -- | 起点・深さ・ノードごとの上限・方向・時点
      GraphAction Text Int Int Direction AsOfInput GraphFilter
    | ExplainAction ExplainTarget
    deriving stock (Eq, Show)


-- | 会計グラフの絞り込み（@--relations@・@--kinds@・@--period@、FR-GRP-005）。'Nothing' は絞り込まない。
data GraphFilter = GraphFilter {
    filterRelations :: Maybe (Set RelationKind)
    , filterKinds :: Maybe (Set NodeKind)
    , filterPeriod :: Maybe DateRange
    }
    deriving stock (Eq, Show)


noFilter :: GraphFilter
noFilter = GraphFilter Nothing Nothing Nothing


data ExplainTarget
    = ExplainEntity Text
    | -- | 科目（コード・名称・AC-…）と会計日時点
      ExplainBalance Text (Maybe Day)
    | -- | 確定報告と表示行キー
      ExplainFigure Text Text
    deriving stock (Eq, Show)


data AsOfInput = AsOfCurrent | AsOfDayInput Day | AsOfTxInput Text
    deriving stock (Eq, Show)


-- | 説明系の照会に共通の読み方。使わないオプションは、引数を読み終えた後で示す（"Interface.Cli" の 'parseInvocation'）。
question :: [String] -> Maybe (FilePath, Args)
question =
    parsedFilled
        ["--up", "--down"]
        []
        ["--depth", "--limit", "--as-of", "--at", "--relations", "--kinds", "--period"]


traceCommand :: [String] -> Maybe (FilePath, TraceAction)
traceCommand args = do
    (book, a) <- question args
    case positional a of
        [target] -> (book,) . TraceAction (T.pack target) <$> directionOf a
        _ -> Nothing


graphCommand :: [String] -> Maybe (FilePath, TraceAction)
graphCommand args = do
    (book, a) <- question args
    target <- case positional a of
        [word] -> Just (T.pack word)
        _ -> Nothing
    direction <- directionOf a
    depth <- numberOr 10 "--depth" a
    limit <- numberOr 50 "--limit" a
    asOf <- asOfOf a
    relations <- traverse (several (kebabTokens "")) (text "--relations" a)
    kinds <- traverse (several (kebabTokens "Node")) (text "--kinds" a)
    period <- traverse periodRange (text "--period" a)
    pure (book, GraphAction target depth limit direction asOf (GraphFilter relations kinds period))
    where
        numberOr fallback name = maybe (Just fallback) readMaybe . lookup name . valued
        -- @a,b,c@ を語の表で読む。一つでも知らない語があれば読めない
        several :: Ord a => [(Text, a)] -> Text -> Maybe (Set a)
        several table = fmap Set.fromList . traverse (`lookup` table) . T.splitOn ","


explainCommand :: [String] -> Maybe (FilePath, TraceAction)
explainCommand args = do
    (book, a) <- question args
    (book,) . ExplainAction <$> case map T.pack (positional a) of
        ["balance", account] -> ExplainBalance account <$> optionalDay "--as-of" a
        ["figure", report, key] -> Just (ExplainFigure report key)
        [target] | target `notElem` ["balance", "figure"] -> Just (ExplainEntity target)
        _ -> Nothing


directionOf :: Args -> Maybe Direction
directionOf a = case (flag "--up" a, flag "--down" a) of
    (True, True) -> Nothing
    (True, False) -> Just Upstream
    (False, True) -> Just Downstream
    (False, False) -> Just Both


asOfOf :: Args -> Maybe AsOfInput
asOfOf a = case (text "--as-of" a, text "--at" a) of
    (Just _, Just _) -> Nothing
    (Just _, Nothing) -> AsOfDayInput <$> day "--as-of" a
    (Nothing, Just tx) -> Just (AsOfTxInput tx)
    (Nothing, Nothing) -> Just AsOfCurrent


-- | @YYYY-MM@ はその月、@YYYY@ はその年。
periodRange :: Text -> Maybe DateRange
periodRange period = case traverse (readMaybe . T.unpack) (T.splitOn "-" period) of
    Just [year, month] -> do
        let
            m = fromInteger month
        guard (month >= 1 && month <= 12)
        mkDateRange (fromGregorian year m 1) (fromGregorian year m (gregorianMonthLength year m))
    Just [year] -> mkDateRange (fromGregorian year 1 1) (fromGregorian year 12 31)
    _ -> Nothing


-- | 列挙の値を、構成子名をケバブケースにした語で選ぶ（@EvidencedBy@ → @evidenced-by@）。末尾の語は除ける。
kebabTokens :: (Bounded a, Enum a, Show a) => String -> [(Text, a)]
kebabTokens suffix = [(T.pack (kebab (dropSuffix (show v))), v) | v <- [minBound .. maxBound]]
    where
        dropSuffix name = case stripPrefix (reverse suffix) (reverse name) of
            Just rest@(_ : _) -> reverse rest
            _ -> name
        kebab = \case
            [] -> []
            c : rest -> toLower c : concatMap (\x -> if isUpper x then ['-', toLower x] else [x]) rest
