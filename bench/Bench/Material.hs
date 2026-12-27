{-# LANGUAGE RecordWildCards #-}

-- | ベンチが共有する材料（履歴・規則・鍵）。計測の前に評価し終える。
module Bench.Material
    ( Material (..)
    , prepareMaterial
    , deepForce
    , forced
    , transactions
    , acquired
    , uuidOf
    , rules
    , rulesIn
    , ruleIdOf
    , accountIdOf
    , encodeTx
    )
where

import Control.Exception (evaluate)
import Data.Data (Data, gmapQ)
import Data.Foldable (toList, traverse_)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID, fromWords)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Book (BookState, TxHeader (..), bookChart, bookLedger, emptyBookState)
import Domain.Event (DomainEvent (..))
import Domain.Evidence (hashContent)
import Domain.Ledger.JournalEntry (LedgerState)
import Domain.LegalRule
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Occasion (Occasion (..))
import Infrastructure.Codec (canonicalJson, encodeTxBody)
import Infrastructure.Codec.Redactable (SaltSeed, newSaltSeed)
import Infrastructure.Crypto (seal)
import Infrastructure.Storage.Sealed (sealOriginal)
import Query.History (RecordedAt (..))
import Query.Traceability (NodeKind (..), NodeRef, TraceProjection, projectionNodes, summaryKind)
import Support.AppFixtures (createRequest, purchase)
import Support.History
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (calendarYear)

import Domain.Book.Account qualified as Account
import Domain.Book.State qualified as BookState
import Domain.Evidence qualified as Evidence


data Material = Material {
    cryptoKey :: BA.ScrubbedBytes
    , plaintext :: BS.ByteString
    , aad :: BS.ByteString
    , nonce :: BS.ByteString
    , ciphertext :: BS.ByteString
    , benchSealed :: BS.ByteString
    , rich :: History
    , closing :: History
    , many :: History
    , bundled :: RuleSet
    , seed :: SaltSeed
    , year :: DateRange
    , txsOf :: History -> [(TxHeader, [DomainEvent])]
    , journalRoot :: TraceProjection -> Maybe NodeRef
    , encoded :: History -> [LBS.ByteString]
    , latest :: RecordedAt
    , ledgerOf :: History -> LedgerState
    , evidenceSizes :: [Int]
    , searchable :: BookState
    -- ^ 電子取引の証憑 400 件がある帳簿
    }


prepareMaterial :: IO Material
prepareMaterial = do
    let
        cryptoKey = BA.convert (BS.replicate 32 7)
        plaintext = BS.replicate 4096 42
        aad = "owl/benchmark"
    (nonce, ciphertext) <- seal cryptoKey aad plaintext >>= either fail pure
    benchSealed <-
        sealOriginal
            (1, BA.convert (BS.replicate 32 7))
            (Id (fromWords 0 0 0 1))
            (Id (fromWords 0 0 0 2))
            (BS.replicate 65536 42)
            >>= maybe (fail "seal") pure
    rich <- forced =<< richHistory
    closing <- forced =<< closingHistory
    many <- forced =<< transactions 300
    bundled <- bundledRules
    seed <- newSaltSeed
    year <- calendarYear 2026
    let
        txsOf h = [(header, toList events) | (header, events) <- historyTxs h]
        journalRoot projection =
            case [ ref | (ref, summary) <- Map.toList (projectionNodes projection), summaryKind summary == JournalNode
                 ] of
                ref : _ -> Just (ref :: NodeRef)
                [] -> Nothing
        encoded h = map (uncurry encodeTx) (txsOf h)
        latest = AtTime (UTCTime (fromGregorian 2100 1 1) 0)
        ledgerOf = bookLedger . historyState
        evidenceSizes = [100, 400]
    let
        searchable = foldl' BookState.applyEvent emptyBookState (EvidenceEvent <$> snd (acquisitions 400))
    _ <- evaluate (deepForce searchable)
    pure Material {..}


-- | 結果を最後まで評価する。帳簿の型はどれも 'Data' を導出しているので、'NFData' を足さずに済む。
deepForce :: Data a => a -> ()
deepForce x = x `seq` foldr seq () (gmapQ deepForce x)


{- | 計測の前に履歴を最後まで評価する。しないと、最初にその履歴を使うベンチの最初の数回が
遅延評価の残り（状態の再生など）を払い、どのベンチが先に走るかで計測が大きくぶれる。
-}
forced :: History -> IO History
forced h = do
    _ <- evaluate (deepForce (historyState h))
    _ <- evaluate (deepForce [(header, toList events) | (header, events) <- historyTxs h])
    pure h


-- | 取引を @n@ 件記録した帳簿の履歴。
transactions :: Int -> IO History
transactions n = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    traverse_
        (\i -> commit r ("transaction " <> show i) \e s -> recordTransaction e s purchase)
        [1 .. n]


-- | 内容の違う証憑を @n@ 件取得した状態（重複の検査は件数に比例する）。
acquired :: Int -> Evidence.EvidenceState
acquired = fst . acquisitions


-- | その状態と、取得のイベント。
acquisitions :: Int -> (Evidence.EvidenceState, [Evidence.EvidenceEvent])
acquisitions n = concat <$> mapAccumL step Evidence.emptyEvidenceState [1 .. n]
    where
        step s i =
            either
                (const (s, []))
                (\es -> (foldl' Evidence.applyEvent s es, toList es))
                (Evidence.decide ctx (command i) s)
        ctx = Evidence.EvidenceContext (const False) (\_ _ -> Nothing) emptyCounterparties Recording
        command i =
            Evidence.AcquireEvidence
                (Id (uuidOf i))
                Evidence.EvidenceInput {
                    Evidence.eiArtifact = Id (uuidOf (i + n))
                    , Evidence.eiHash = hashContent (BC.pack (show i))
                    , Evidence.eiSize = 1024
                    , Evidence.eiMediaType = "application/pdf"
                    , Evidence.eiOriginalName = "invoice.pdf"
                    , Evidence.eiAcquisition =
                        Evidence.Acquisition
                            Evidence.WebDownload
                            (UTCTime (fromGregorian 2027 1 1) 0)
                            (declaredUser "owner")
                            Nothing
                            Nothing
                    , Evidence.eiKind = Evidence.Invoice
                    , Evidence.eiCounterparty = Nothing
                    , Evidence.eiNote = Nothing
                    }


uuidOf :: Int -> UUID
uuidOf i = fromWords 0 0 0 (fromIntegral i)


-- | 規則 @n@ 件それぞれに 2 つの版がある組（架空のデータ）。
rules :: Int -> RuleSet
rules n = rulesIn "bench" [1 .. n]


-- | 番号 @is@ の規則それぞれに 2 つの版がある、版 @v@ の組。
rulesIn :: T.Text -> [Int] -> RuleSet
rulesIn setVersion is =
    either (error . show) id
        $ mkRuleSet (fromMaybe (error "set version") (mkRuleSetVersion setVersion))
        $ concat
            [ [ rule i 1 (fromGregorian 2026 10 1) (Just (fromGregorian 2027 9 30))
              , rule i 2 (fromGregorian 2027 10 1) Nothing
              ]
            | i <- is
            ]
    where
        rule i v from until' =
            LegalRule {
                ruleId = ruleIdOf i
                , ruleVersion = fromMaybe (error "version") (mkRuleVersion v)
                , ruleName = Nothing
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) from until'
                , preconditions = []
                , value = Percentage 0.2
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "bench"
                        "https://www.nta.go.jp/bench"
                        (fromGregorian 2025 4 1)
                        "1"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }


ruleIdOf :: Int -> RuleId
ruleIdOf i = fromMaybe (error "rule id") (mkRuleId (T.pack ("bench.rule-" <> show i)))


-- | 科目コードの識別子（標準勘定科目にあるもの）。
accountIdOf :: T.Text -> History -> Account.AccountId
accountIdOf code h =
    maybe
        (error "account")
        Account.accountId
        (Account.findAccountByCode code (bookChart (historyState h)))


-- | 親の TxDigest は親の ID から作る（Codec だけを測る）。
encodeTx :: TxHeader -> [DomainEvent] -> LBS.ByteString
encodeTx header events =
    either
        (const "")
        canonicalJson
        (encodeTxBody (\(Id u) -> Just (sha256Text (T.pack (show u)))) UUID.nil (Epoch 1) header events)
