{-# LANGUAGE RecordWildCards #-}

-- | 暗号・記録・再生・符号化のベンチ。
module Bench.Core (coreBenchmarks) where

import Data.Aeson (Value, decode, eitherDecode)
import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Data.Word (Word64)
import Test.Tasty.Bench

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Bench.Material
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (Id (..), Kind (KJournal))
import Domain.Shared.IdResolution (displayIdAmong)
import Infrastructure.Codec (TxBody (..), decodeTxBody)
import Infrastructure.Codec.Compact (decodeCompact, encodeCompact)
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
        , bench "write the copy of 300 transactions" (whnf (BS.length . encodeCompact . eventsOf) many)
        , bench
            "read the copy of 300 transactions"
            (whnf (fmap length . decodeCompact @[[DomainEvent]]) (encodeCompact (eventsOf many)))
        ]
    , bgroup
        "identifier"
        [ -- 組分けを使い回さないよう、識別子の一覧の方を引数にする
          bench
            "display one short ID among 100,000"
            (whnf (\ids -> T.length (displayIdAmong ids (entryAt 7))) hundredThousand)
        , bench
            "display all of 10,000 short IDs"
            ( whnf
                (\ids -> let shown = displayIdAmong ids in sum (map (T.length . shown) ids))
                (map entryAt [1 .. 10000])
            )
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


eventsOf :: History -> [[DomainEvent]]
eventsOf = map (toList . snd) . historyTxs


decodeTx :: LBS.ByteString -> Either String [DomainEvent]
decodeTx bytes = bodyEvents <$> (eitherDecode bytes >>= decodeTxBody)


hundredThousand :: [Id 'KJournal]
hundredThousand = map entryAt [1 .. 100000]


-- | @n@ 番目の仕訳の識別子。末尾は実際の UUIDv7 と同じく散らばり、毎回同じ値になる。
entryAt :: Word64 -> Id 'KJournal
entryAt n = Id (UUID.fromWords64 (0x0197000000007000 + n) (n * 0x9E3779B97F4A7C15))
