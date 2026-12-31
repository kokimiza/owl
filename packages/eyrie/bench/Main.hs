{- | 追記・まとめる・抹消・開くの費用（設計書 9.4）。

> cabal bench eyrie-cost --benchmark-options="<置き場所> <件数> <メモの文字数>"

置き場所には、空のフォルダを作って使い、終わったら消す。比べるのは、同じ機械で同じ日に測ったものだけとする。
-}
module Main (main) where

import Control.Exception (bracket)
import Data.Foldable (for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import GHC.Clock (getMonotonicTime)
import System.Directory
import System.Environment (getArgs)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Establish (createRecord)
import Eyrie.Open (openRecord)
import Eyrie.Record (Done (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Passbook


main :: IO ()
main = do
    args <- getArgs
    base <- getTemporaryDirectory
    case args of
        [at, n, size] -> run at (read n) (read size)
        _ -> run base 256 1_000


run :: FilePath -> Int -> Int -> IO ()
run at n size = bracket (folder <$ createDirectory folder) removeDirectoryRecursive \_ -> do
    name <- newRecordName
    let
        keys = custodyOf name (foldMap pure (sampleRecordKey 1))
        store = localStore (folder </> "book")
    start' <-
        createRecord passbook keys store name 0 (signerFor "founder") (founding' name) >>= done "create"
    -- 目安に達したらまとめながら書く。履歴の長さで変わらないかを見るため、初めと終わりを分けて示す
    (written, appends) <-
        unzip' <$> repeated n start' \r i -> do
            r' <- if isPackDue r then pack r >>= done "pack" else pure r
            say (noting (T.replicate size (T.pack (show (i `mod` 10))))) r'
    report "append, the first tenth" (take (n `div` 10) appends)
    report "append, the last tenth" (drop (n - n `div` 10) appends)
    (packed, took) <- timed (pack written >>= done "pack")
    report "pack" [took]
    files <- listDirectory (folder </> "book" </> "packs")
    sizes <- traverse (getFileSize . ((folder </> "book" </> "packs") </>)) files
    putStrLn ("packs: " <> show sizes <> " bytes")
    -- 宣言の追記と、値のあるファイルの書き直し
    let
        targets = [ValueRef c 0 | c <- take 20 (Set.toList (allNotes packed))]
    (_, erases') <-
        unzip' <$> repeated (length targets) packed \r i ->
            maybe (pure r) (\target -> say (erasing target) r) (lookup i (zip [1 ..] targets))
    report "append + erase" erases'
    (_, opened) <- timed (openRecord passbook keys store >>= done "open")
    report "open" [opened]
    where
        folder = at </> "eyrie-cost"
        done :: Show e => String -> Either e (Done a) -> IO a
        done what = either (fail . ((what <> ": ") <>) . show) (pure . result)
        say act r = case Set.toList (position r) of
            [h] ->
                append r h (Principal (rootOf r) 0) (signerFor "founder") (draftOf (act :| [])) >>= done "append"
            _ -> fail "not one head"
        allNotes r = Set.delete (rootOf r) (Map.keysSet (judgements (calculated r)))
        unzip' (r, ts) = (r, reverse ts)
        repeated :: Int -> a -> (a -> Int -> IO a) -> IO (a, [Double])
        repeated k from act = go 1 from []
            where
                go i r ts
                    | i > k = pure (r, ts)
                    | otherwise = timed (act r i) >>= \(r', t) -> go (i + 1) r' (t : ts)
        founding' name =
            draftOf
                ( governing (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)) "founder"
                    :| [ governing (Entrust key (Set.singleton (EnrolledHere 0))) ""
                       | Just key <- [sampleRecordKey 1 >>= nameOfKey name]
                       ]
                )


report :: String -> [Double] -> IO ()
report what times = for_ (middle (sort times)) \m ->
    putStrLn
        (what <> ": median " <> ms m <> " ms, max " <> ms (maximum times) <> " ms, n=" <> show (length times))
    where
        middle ts = take 1 (drop (length ts `div` 2) ts)
        ms t = show (fromIntegral (round (t * 10_000) :: Int) / 10 :: Double)


timed :: IO a -> IO (a, Double)
timed act = do
    from <- getMonotonicTime
    a <- act
    to <- getMonotonicTime
    pure (a, to - from)
