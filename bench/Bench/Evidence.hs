{-# LANGUAGE RecordWildCards #-}

-- | 証憑・電子取引・保存期間・保存先のベンチ。
module Bench.Evidence (evidenceBenchmarks) where

import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (fromWords)
import Test.Tasty.Bench

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T

import Bench.Material
import Domain.Evidence (hashContent)
import Domain.LegalRule
import Domain.Preservation.Retention
    ( DocumentCategory (..)
    , RetentionInput (..)
    , RetentionResult (..)
    , calculateRetention
    )
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Taxpayer (Filing (..))
import Infrastructure.Storage.S3
    ( S3Config
    , S3Credentials (..)
    , S3Request (..)
    , S3Response (..)
    , mkS3Config
    , parseHttpResponse
    , signRequest
    )
import Infrastructure.Storage.Sealed (openOriginal, sealOriginal)

import Domain.Storage.Discovery qualified as Discovery
import Query.EvidenceSearch qualified as Search


evidenceBenchmarks :: Material -> [Benchmark]
evidenceBenchmarks Material {..} =
    [ bgroup
        "electronic"
        [ bench
            "search a book of 400"
            ( whnf
                ( length
                    . Search.searchEvidence
                        (Search.Search (Just (fromGregorian 2026 1 1)) Nothing Nothing Nothing Nothing)
                )
                searchable
            )
        ]
    , bgroup
        "evidence"
        [bench ("acquire " <> show n) (whnf (deepForce . acquired) n) | n <- evidenceSizes]
    , bgroup
        "retention"
        [ bench
            "every day of a year, every category (bundled rules)"
            ( whnf
                ( \set ->
                    sum
                        [ length (retentionComponents (calculateRetention set (retentionOn year category base)))
                        | category <- [minBound .. maxBound]
                        , base <- [fromGregorian 2026 1 1 .. fromGregorian 2026 12 31]
                        ]
                )
                bundled
            )
        ]
    , bgroup
        "discovery lease"
        [ bench
            "decide among 256 leases"
            ( whnf
                (length . show . Discovery.decideDiscovery benchNow 900 Nothing benchPeer benchScope)
                benchLeases
            )
        , bench
            "narrow 1000 candidates"
            (whnf (length . Discovery.narrowed . Discovery.narrowCandidates benchWanted) benchCandidates)
        ]
    , bgroup
        "storage provider"
        [ bench
            "sign S3 request"
            ( whnf
                (length . show . signRequest benchS3Config benchS3Credentials benchNow)
                benchS3Request
            )
        , bench
            "parse HTTP response 64 KiB"
            (whnf (either (const 0) (BS.length . responseBody) . parseHttpResponse) benchHttpResponse)
        , bench
            "seal original 64 KiB"
            ( whnfIO
                ( fmap
                    (maybe 0 BS.length)
                    ( sealOriginal
                        (1, BA.convert (BS.replicate 32 7))
                        (Id (fromWords 0 0 0 1))
                        (Id (fromWords 0 0 0 2))
                        (BS.replicate 65536 42)
                    )
                )
            )
        , bench
            "open original 64 KiB"
            ( whnfIO
                ( fmap
                    (maybe 0 BS.length)
                    ( openOriginal
                        (\_ -> pure (Just (BA.convert (BS.replicate 32 7))))
                        (Id (fromWords 0 0 0 1))
                        (Id (fromWords 0 0 0 2))
                        benchSealed
                    )
                )
            )
        ]
    ]


retentionOn :: DateRange -> DocumentCategory -> Day -> RetentionInput
retentionOn year category base =
    RetentionInput {
        retentionTaxpayer = IndividualBusiness
        , retentionFiling = BlueReturn
        , retentionCategory = category
        , retentionBaseDay = Just base
        , retentionBusinessYear = year
        , retentionConsumptionTaxPeriod = Nothing
        , retentionDeductionClaimed = Nothing
        , retentionLossYear = Nothing
        , retentionFilingExtension = 0
        }


benchS3Config :: S3Config
benchS3Config = either (error . show) id (mkS3Config "http://127.0.0.1:9000" "us-east-1" "bucket" "owl/")


benchS3Credentials :: S3Credentials
benchS3Credentials = S3Credentials "AKIDEXAMPLE" (BA.convert (BS.replicate 32 9))


benchS3Request :: S3Request
benchS3Request =
    S3Request "PUT" "/bucket/owl/object" [] (BS.replicate 65536 42)


benchHttpResponse :: BC.ByteString
benchHttpResponse =
    "HTTP/1.1 200 OK\r\nContent-Length: 65536\r\n\r\n" <> BS.replicate 65536 42


benchNow :: UTCTime
benchNow = UTCTime (fromGregorian 2026 12 11) 0


benchPeer :: Id 'KPeer
benchPeer = Id (fromWords 1 1 1 1)


benchScope :: Discovery.LeaseScope
benchScope =
    Discovery.LeaseScope
        (Id (fromWords 1 2 3 4))
        (Id (fromWords 5 6 7 8))
        (Id (fromWords 9 10 11 12))


benchLeases :: [Discovery.DiscoveryLease]
benchLeases =
    [ lease
    | i <- [1 .. 256 :: Int]
    , Just lease <-
        [ Discovery.mkDiscoveryLease
            benchScope
            (Id (fromWords 2 2 2 (fromIntegral i)))
            (fromIntegral i)
            benchNow
            (UTCTime (fromGregorian 2026 12 11) 3600)
        ]
    ]


benchWanted :: Discovery.WantedOriginal
benchWanted =
    Discovery.WantedOriginal
        (Just 4096)
        (Just "application/pdf")
        (Just "abcd")
        (hashContent "bench original")


benchCandidates :: [Discovery.Candidate]
benchCandidates =
    [ Discovery.Candidate
        ("file-" <> T.show i)
        (Just (fromIntegral i))
        (Just "application/pdf")
        (Just "abcd")
        Nothing
        (i == 4096)
        True
    | i <- [1 .. 1000 :: Int]
    ]
