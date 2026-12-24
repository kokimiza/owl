{- | 説明の画面（設計書 6.13・11.7、FR-TRC-011・FR-TRC-013）：記録や残高の根拠を示し、関係をたどる。

画面は通った対象の列を持ち、選んだ関係の先へ進み、来た順に戻る。帳簿は変えない。
-}
module Interface.Controller.Traceability.Browse
    ( ExplainKey (..)
    , Trail (..)
    , startTrail
    , moveTrail
    , followTrail
    , backTrail
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)

import Interface.Presenter.Traceability.Explain (ExplainRow (..), ExplainSubject (..))


-- | 説明の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
data ExplainKey
    = ExplainPrevious
    | ExplainNext
    | ExplainPagePrevious
    | ExplainPageNext
    | ExplainFollow
    | ExplainBack
    | ExplainHelp
    | ExplainQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 通った対象と、それぞれで選んでいた行（今の対象が先頭）。
newtype Trail = Trail (NonEmpty (ExplainSubject, Int))
    deriving stock (Eq, Show)


startTrail :: ExplainSubject -> Trail
startTrail subject = Trail ((subject, 0) :| [])


-- | 選ぶ行を動かす（行の範囲に収める）。
moveTrail :: Int -> [ExplainRow] -> Trail -> Trail
moveTrail step rows (Trail ((subject, row) :| rest)) =
    Trail ((subject, max 0 (min (length rows - 1) (row + step))) :| rest)


-- | 選んだ行の先へ進む。先のない行なら、そのまま。
followTrail :: [ExplainRow] -> Trail -> Trail
followTrail rows trail@(Trail (here@(_, row) :| rest)) =
    case listToMaybe (drop row rows) >>= rowTarget of
        Just next -> Trail ((RecordSubject next, 0) :| here : rest)
        Nothing -> trail


-- | 一つ前の対象へ戻る。最初の対象なら 'Nothing'（画面を閉じる）。
backTrail :: Trail -> Maybe Trail
backTrail (Trail (_ :| rest)) = case rest of
    previous : earlier -> Just (Trail (previous :| earlier))
    [] -> Nothing
