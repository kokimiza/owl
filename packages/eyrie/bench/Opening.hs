{- | 開く時間と、使うメモリ（設計書 9.4）。

> eyrie-opening make <置き場所> <件数> <付随情報の文字数>
> eyrie-opening open <置き場所> [listed|whole]

作るときは追記を件数だけ繰り返し、目安に達するたびにまとめる。開くときは、作ったのとは別のプロセスで測る。先に
作ったものの分が、使うメモリに混ざらないようにするためである。
-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (foldM, when)
import Data.List.NonEmpty (NonEmpty (..))
import GHC.Clock (getMonotonicTime)
import GHC.Stats
import System.Environment (getArgs)
import System.Mem (performMajorGC)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Definition (draft)
import Eyrie.Establish (createRecord)
import Eyrie.Open (openRecordTo)
import Eyrie.Record (Done (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Passbook


main :: IO ()
main =
    getArgs >>= \case
        ["make", at, n, size] -> make at (read n) (read size)
        ["open", at] -> open Compared at
        ["open", at, "listed"] -> open Listed at
        ["open", at, "whole"] -> open Whole at
        _ -> fail "make <置き場所> <件数> <文字数>、または open <置き場所>"


make :: FilePath -> Int -> Int -> IO ()
make at n size = do
    name <- theName
    first <-
        createRecord passbook (keysOf name) (localStore at) name 0 (signerFor "founder") (founding' name)
            >>= done "create"
    final <- foldM add first [1 .. n] >>= \r -> pack r >>= done "pack"
    putStrLn ("made " <> show (Map.size (judgements (calculated final))))
    where
        add r i = do
            tidied <- if isPackDue r then pack r >>= done "pack" else pure r
            case Set.toList (position tidied) of
                [h] ->
                    append
                        tidied
                        h
                        (Principal (rootOf tidied) 0)
                        (signerFor "founder")
                        (draft (banking (Deposit (i `mod` 50) 0 1) :| []) (Written (remark i)))
                        >>= done "append"
                _ -> fail "not one head"
        remark i = T.take size (T.replicate size (T.pack (show i <> "、")))


open :: Depth -> FilePath -> IO ()
open depth at = do
    name <- theName
    from <- getMonotonicTime
    r <- openRecordTo depth passbook (keysOf name) (localStore at) >>= done "open"
    to <- getMonotonicTime
    -- 鍵は、使い終えると後始末で消える。それを待ってから量る
    performMajorGC *> threadDelay 100_000 *> performMajorGC
    enabled <- getRTSStatsEnabled
    when enabled do
        s <- getRTSStats
        putStrLn
            ( "live "
                <> mib (gcdetails_live_bytes (gc s))
                <> " MiB, most live "
                <> mib (max_live_bytes s)
                <> " MiB, most held "
                <> mib (max_mem_in_use_bytes s)
                <> " MiB"
            )
    putStrLn
        ( "open "
            <> show (fromIntegral (round ((to - from) * 1000) :: Int) / 1000 :: Double)
            <> " s, commits "
            <> show (Map.size (judgements (calculated r)))
        )
    where
        mib = show . (`div` (1024 * 1024))


theName :: IO RecordName
theName = maybe (fail "name") pure (recordName (BS.replicate 16 7))


keysOf :: RecordName -> Custody
keysOf name = custodyOf name (foldMap pure (sampleRecordKey 1))


done :: Show e => String -> Either e (Done a) -> IO a
done what = either (fail . ((what <> ": ") <>) . show) (pure . result)


founding' :: RecordName -> Draft
founding' name =
    draftOf
        ( governing (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)) "founder"
            :| [ governing (Entrust key (Set.singleton (EnrolledHere 0))) ""
               | Just key <- [sampleRecordKey 1 >>= nameOfKey name]
               ]
        )
