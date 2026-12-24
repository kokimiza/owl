{- | 処理時間の計測（設計書 11.7.3、UX-020）。表示のための値で、帳簿に記録せず、同期せず、ログにも出さない。

時計は単調な時計（'getMonotonicTimeNSec'）で、記録日時に使う壁時計とは別物である。
-}
module Infrastructure.Timing
    ( Elapsed (..)
    , timed
    , Stage (..)
    , TimingSink
    , newTimingSink
    , measure
    , drainTimings
    )
where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)

import Data.Map.Strict qualified as Map


-- | かかった時間（ナノ秒）。
newtype Elapsed = Elapsed Word64
    deriving stock (Eq, Ord, Show)


{- | @action@ を実行し、結果を最後まで評価してから時計を止める。遅延評価で計算の一部が
計測の後（表示のとき）に回り、短く見えることを防ぐ。
-}
timed :: NFData a => IO a -> IO (a, Elapsed)
timed action = do
    start <- getMonotonicTimeNSec
    result <- action >>= evaluate . force
    end <- getMonotonicTimeNSec
    pure (result, Elapsed (end - start))


{- | 内訳の段階（設計書 11.7.3）。基盤層が IO の段階ごとに測る。イベントの再生は遅延評価で、
結果を使うまで計算が終わらないので測らない（測っていない部分を推定で埋めない）。
-}
data Stage
    = -- | Canonical Store の読み出し・復号・署名の検証
      Reading
    | -- | 確定した Tx の保存
      Saving
    | -- | 照会の問い合わせ（探索検索）
      Querying
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 操作ごとの受け皿。段階ごとの時間を足し合わせて持つ。
newtype TimingSink = TimingSink (IORef (Map.Map Stage Word64))


newTimingSink :: IO TimingSink
newTimingSink = TimingSink <$> newIORef Map.empty


-- | @action@ の IO を測り、@stage@ の時間に足す。結果は弱頭部正規形まで評価する。
measure :: TimingSink -> Stage -> IO a -> IO a
measure (TimingSink ref) stage action = do
    start <- getMonotonicTimeNSec
    result <- action >>= evaluate
    end <- getMonotonicTimeNSec
    atomicModifyIORef' ref \spent -> (Map.insertWith (+) stage (end - start) spent, ())
    pure result


-- | 溜まった内訳を段階の順で取り出し、受け皿を空にする。
drainTimings :: TimingSink -> IO [(Stage, Elapsed)]
drainTimings (TimingSink ref) =
    atomicModifyIORef' ref \spent -> (Map.empty, [(stage, Elapsed n) | (stage, n) <- Map.toAscList spent])
