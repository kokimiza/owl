{-# LANGUAGE RecordWildCards #-}

-- | 暗号・記録・再生・符号化のベンチ。
module Bench.Core (coreBenchmarks) where

import Data.Aeson (Value, decode, eitherDecode)
import Data.Maybe (mapMaybe)
import Test.Tasty.Bench

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T

import Bench.Material
import Domain.Event (DomainEvent (..))
import Infrastructure.Codec (TxBody (..), decodeTxBody)
import Infrastructure.Codec.Redactable (FilledBody (..), SaltSeed, fillBody, sealBody)
import Infrastructure.Crypto (open, seal)
import Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, parseAddress, renderAddress)
import Query.History (asRecordedAt)
import Support.History


coreBenchmarks :: Material -> [Benchmark]
coreBenchmarks Material {..} =
    [ bgroup
        "crypto"
        [ bench "seal 4 KiB" (whnfIO (either (const 0) (BS.length . snd) <$> seal cryptoKey aad plaintext))
        , bench "open 4 KiB" (whnf (either (const 0) BS.length . open cryptoKey nonce aad) ciphertext)
        ]
    , bgroup
        "application"
        [ bench "rich history (every use case)" (whnfIO (deepForce . historyState <$> richHistory))
        , bench "closing history (12 months)" (whnfIO (deepForce . historyState <$> closingHistory))
        , bench "record 100 transactions" (whnfIO (deepForce . historyState <$> transactions 100))
        , bench "record 300 transactions" (whnfIO (deepForce . historyState <$> transactions 300))
        ]
    , bgroup
        "replay"
        [ bench "rich" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf rich))
        , bench "300 transactions" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf many))
        ]
    , bgroup
        "codec"
        [ bench "encode rich" (whnf (sum . map LBS.length . encoded) rich)
        , bench
            "decode rich"
            (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded rich))
        , bench
            "separate and restore the redactable values (300 transactions)"
            (whnf (restored seed) (mapMaybe decode (encoded many)))
        , bench "encode 300 transactions" (whnf (sum . map LBS.length . encoded) many)
        , bench
            "decode 300 transactions"
            (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded many))
        ]
    , bgroup
        "ipc"
        [ bench "encode announce" (whnf (BS.length . encodeToEngine) (Announce 42 (BS.replicate 32 7)))
        , bench
            "parse and render IPv6"
            (whnf (fmap (T.length . renderAddress) . parseAddress) "[2001:db8:0:0:1:0:0:1]:4433")
        ]
    ]


-- | 抹消できる値を署名の対象から分け、照合して戻す（9.15.3）。戻した値の数。
restored :: SaltSeed -> [Value] -> Int
restored seed = sum . map (either (const 0) filledSlots . fillBody . sealBody seed)


decodeTx :: LBS.ByteString -> Either String [DomainEvent]
decodeTx bytes = bodyEvents <$> (eitherDecode bytes >>= decodeTxBody)
