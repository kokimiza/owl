-- | Evidence のテストに共通の材料。
module Domain.Evidence.Fixture
    ( evd
    , lnk
    , fact
    , hashOf
    , art
    , acquired
    , input
    , fields
    , ctx
    , supplier
    , retired
    , exceptionRule
    , draftExceptionRule
    , exceptionId
    , ruleVer
    , stateFrom
    , run
    , registered
    , expectEvidence
    )
where

import Data.Maybe (fromMaybe)
import Data.Time.Clock (UTCTime (..))

import Data.Text qualified as T

import Domain.Evidence
import Domain.LegalRule.Ref
    ( LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleId
    , RuleVersion
    , mkRuleId
    , mkRuleVersion
    )
import Domain.Master.Counterparty (CounterpartyCommand (..), CounterpartyId)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Ref
import Support.Fixtures


evd :: Int -> EvidenceId
evd n = mkId (400000 + n)


lnk :: Int -> LinkId
lnk n = mkId (410000 + n)


fact :: Int -> EntityRef
fact n = RefFact (mkId (420000 + n))


hashOf :: Char -> ContentHash
hashOf c = either (error . show) id (mkContentHash (T.replicate 64 (T.singleton c)))


art :: Char -> ArtifactId
art c = mkId (430000 + fromEnum c)


acquired :: Acquisition
acquired =
    Acquisition {
        acquisitionMethod = WebDownload
        , acquiredAt = UTCTime (day 2027 1 10) 3600
        , acquiredBy = declaredUser "owner"
        , acquisitionSource = Just "https://vendor.example/invoices"
        , acquisitionScan = Nothing
        }


input :: Char -> EvidenceInput
input c =
    EvidenceInput {
        eiArtifact = art c
        , eiHash = hashOf c
        , eiSize = 1024
        , eiMediaType = "application/pdf"
        , eiOriginalName = "invoice.pdf"
        , eiAcquisition = acquired
        , eiKind = Invoice
        , eiCounterparty = Nothing
        , eiNote = Nothing
        }


-- | 取引年月日・金額・取引先だけを書いた記載事項。
fields :: Integer -> DocumentFields
fields amount =
    noDocumentFields {
        dfTransactionDate = Just (day 2027 1 10)
        , dfAmount = Just (yen amount)
        , dfCounterpartyName = Just "機材商事"
        }


-- | 存在する対象は fact 1〜9 のみ。帳簿は規則 test.exception の第 1 版（確認済み）と第 2 版（下書き）を採用している。
ctx :: EvidenceContext
ctx =
    EvidenceContext {
        subjectExists = (`elem` map fact [1 .. 9])
        , adoptedRuleRef = adopted
        , evidenceCounterparties =
            counterpartiesFrom
                [ RegisterCounterparty supplier supplierInput
                , RegisterCounterparty retired supplierInput
                , DeactivateCounterparty retired why
                ]
        , evidenceOccasion = Recording
        }
    where
        adopted i v = lookup (i, v) [((ruleIdOf r, versionOf r), r) | r <- [exceptionRule, draftExceptionRule]]
        ruleIdOf (LegalRuleRef i _ _) = i
        versionOf (LegalRuleRef _ v _) = v


supplier, retired :: CounterpartyId
supplier = mkId 41
retired = mkId 42


exceptionRule, draftExceptionRule :: LegalRuleRef
exceptionRule = LegalRuleRef exceptionId (ruleVer 1) PrimarySourceChecked
draftExceptionRule = LegalRuleRef exceptionId (ruleVer 2) Draft


exceptionId :: RuleId
exceptionId = fromMaybe (error "fixture rule id") (mkRuleId "test.exception")


ruleVer :: Int -> RuleVersion
ruleVer n = fromMaybe (error "fixture rule version") (mkRuleVersion n)


stateFrom :: [EvidenceCommand] -> EvidenceState
stateFrom = foldl' step emptyEvidenceState
    where
        step s c = either (error . ("fixture rejected: " <>) . show) (foldl' applyEvent s) (decide ctx c s)


run :: [EvidenceCommand] -> EvidenceCommand -> Either [EvidenceError] [EvidenceEvent]
run given c = decide ctx c (stateFrom given)


registered :: [EvidenceCommand]
registered = [AcquireEvidence (evd 1) (input 'a'), AcquireEvidence (evd 2) (input 'b')]


expectEvidence :: EvidenceId -> EvidenceState -> IO Evidence
expectEvidence i s = maybe (fail ("evidence not found: " <> show i)) pure (findEvidence i s)
