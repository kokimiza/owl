{- | 統合を待つ時間を決めるための測定（設計書 9.5）。時計は仮想なので、結果は機械の速さによらない。

> cabal bench eyrie-fleet --benchmark-options="<種の数> <場面の番号>…"
-}
module Main (main) where

import Control.Concurrent
    ( forkIO
    , getNumCapabilities
    , newEmptyMVar
    , newQSem
    , putMVar
    , signalQSem
    , takeMVar
    , waitQSem
    )
import Data.Foldable (for_)
import Data.List (sort)
import Data.Traversable (for)
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Eyrie.Testing.Fleet


main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    let
        chosen = map read (drop 1 args)
        seeds = case args of
            n : _ -> [1 .. read n]
            _ -> [1 .. 20]
    putStrLn
        "situation | policy | records | merges: median, max | settled after ms: median, max | parcels | excluded, tips left: median | not agreed: seeds | problems"
    room <- getNumCapabilities >>= newQSem
    rows <- for
        [ (name, c, p)
        | (at, (name, c)) <- zip [1 :: Int ..] situations
        , null chosen || at `elem` chosen
        , p <- policies
        ]
        \(name, c, p) -> do
            results <- for seeds \seed -> do
                done <- newEmptyMVar
                _ <- forkIO do
                    waitQSem room
                    o <- sail c {policy = p} seed
                    length (show o) `seq` signalQSem room
                    putMVar done o
                pure done
            pure (name, p, results)
    for_ rows \(name, p, waiting) -> do
        outcomes <- traverse takeMVar waiting
        let
            of' f = sort (map f outcomes)
            middle xs = take 1 (drop (length xs `div` 2) xs)
            ends f = foldMap show (middle (of' f)) <> ", " <> show (maximum (of' f))
        putStrLn
            ( name
                <> " | "
                <> show p
                <> " | "
                <> foldMap show (middle (of' written))
                <> " | "
                <> ends merges
                <> " | "
                <> ends quietAfter
                <> " | "
                <> foldMap show (middle (of' exchanged))
                <> " | "
                <> foldMap show (middle (of' excluded))
                <> ", "
                <> foldMap show (middle (of' tipsLeft))
                <> " | "
                <> show [seed | (seed, o) <- zip seeds outcomes, not (agreed o)]
                <> " | "
                <> show (sum (map (length . problems) outcomes))
                <> foldMap ((" " <>) . take 200) (take 1 (concatMap problems outcomes))
            )
    where
        policies =
            [Promptly, WhenWriting]
                <> [ Settling quiet turn
                   | (quiet, turn) <- [(500, 100), (1_000, 250), (2_000, 500), (5_000, 1_000), (10_000, 2_000)]
                   ]
        situations =
            [ ("at once", calm {within = 1_000})
            , ("10 s", calm)
            , ("5 min", calm {within = 300_000})
            ,
                ( "rough"
                , calm {
                    within = 60_000
                    , slowly = 20
                    , latency = (20, 800)
                    , outages = 15
                    , outageLasts = (2_000, 30_000)
                    }
                )
            ,
                ( "rough + revoke + recover"
                , calm {
                    within = 60_000
                    , slowly = 20
                    , latency = (20, 800)
                    , outages = 15
                    , outageLasts = (2_000, 30_000)
                    , dismissal = True
                    , recovery = True
                    }
                )
            ]
