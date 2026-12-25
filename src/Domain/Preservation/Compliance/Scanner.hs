-- | スキャナ保存の要件と書類の区分（設計書 6.20.9、FR-SCN-001）。
module Domain.Preservation.Compliance.Scanner
    ( ScannerDocumentClass (..)
    , scannerDocumentClass
    , scanner
    , isBackedByMeasure
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Evidence (AcquisitionMethod (..), DocumentKind (..), ScanColor (..), ScanInfo (..))
import Domain.LegalRule
    ( Condition (..)
    , LegalRule (..)
    , LegalRuleRef
    , RuleSet
    , RuleValue (..)
    , ruleRef
    )
import Domain.Preservation.Compliance.Assessment
import Domain.Preservation.Compliance.Finding
import Domain.Preservation.Compliance.Shared
import Domain.Preservation.Measure (TamperMeasure (..))
import Domain.Preservation.Practice


-- * スキャナ保存（設計書 6.20.9, FR-SCN-001・002）


-- | スキャナ保存の書類の区分。重要書類は資金・物の流れに直結する書類、一般書類はそれ以外で国税庁長官が定めるもの。
data ScannerDocumentClass = ImportantDocument | GeneralDocument
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 書類の業務上の種類から区分を決める（国税庁の案内の例による）。

重要書類の例：契約書・納品書・請求書・領収書。一般書類の例：見積書・注文書・検収書。
自由記述の種類は決められないので 'Nothing'（評価は要確認）。
-}
scannerDocumentClass :: DocumentKind -> Maybe ScannerDocumentClass
scannerDocumentClass = \case
    Invoice -> Just ImportantDocument
    Receipt -> Just ImportantDocument
    CreditNote -> Just ImportantDocument
    DebitNote -> Just ImportantDocument
    DeliveryNote -> Just ImportantDocument
    Contract -> Just ImportantDocument
    BankStatement -> Just ImportantDocument
    CardStatement -> Just ImportantDocument
    PaymentNotice -> Just ImportantDocument
    PurchaseOrder -> Just GeneralDocument
    OtherBusinessDocument _ -> Nothing


{- | スキャナ保存の要件（施行規則 2 条 6 項・7 項）。電子取引データの要件で代用しない。

入力期間・タイムスタンプ又は入力確認・訂正削除の履歴・相互関連性（重要書類）・
事務手続書類の備付け（一般書類）・見読性・システム概要書は、規則の前提への
利用者の申告で評価する。訂正削除の履歴・タイムスタンプの保存措置の記録があれば、
申告がなくてもその前提を満たしたものとして扱う（明示的に否と答えた場合は否を優先する）。
解像度・階調の下限は規則のデータから読む。
-}
scanner :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding])
scanner set input =
    ( obligationRefs input <> classRefs <> resolutionRefs <> gradationRefs
    , Satisfied ClassifiedRequirement
        : obligationFindings input
            <> [originalFinding input]
            <> classFindings
            <> [resolutionFinding]
            <> [gradationFinding]
            <> [searchFinding]
    )
    where
        documentClass = ciDocumentKind input >>= scannerDocumentClass
        (classRefs, classFindings) = case documentClass of
            Nothing -> ([], [Undetermined ScannerClassRequirement DocumentClassUnknown])
            Just cls -> case selectFor (Just ScannedPaper) set input (ruleFor cls) of
                Left problem -> ([], [Undetermined (RuleRequirement (ruleFor cls)) problem])
                Right rule -> case value rule of
                    Flag True ->
                        ( [ruleRef rule]
                        , Satisfied ScannerClassRequirement : conditionsOf (isBackedByMeasure input) input rule
                        )
                    _ ->
                        ([ruleRef rule], [Undetermined (RuleRequirement (ruleFor cls)) (UnexpectedRuleValue (ruleFor cls))])
        ruleFor = \case
            ImportantDocument -> scannerImportantRule
            GeneralDocument -> scannerGeneralRule
        (resolutionRefs, resolutionFinding) = minimumFinding scannerResolutionRule ScannerResolutionRequirement $
            \required scan -> case scanResolutionDpi scan of
                Nothing -> Undetermined ScannerResolutionRequirement (ScanValueUnknown "resolution-dpi")
                Just dpi
                    | dpi >= required -> Satisfied ScannerResolutionRequirement
                    | otherwise -> Unsatisfied ScannerResolutionRequirement (ResolutionTooLow dpi required)
        (gradationRefs, gradationFinding) = minimumFinding scannerGradationRule ScannerGradationRequirement $
            \required scan -> case (scanGradationLevels scan, scanColor scan, documentClass) of
                (Nothing, _, _) -> Undetermined ScannerGradationRequirement (ScanValueUnknown "gradation-levels")
                (_, Nothing, _) -> Undetermined ScannerGradationRequirement (ScanValueUnknown "color")
                (_, _, Nothing) -> Undetermined ScannerGradationRequirement DocumentClassUnknown
                (Just levels, Just color, Just cls)
                    | levels < required -> Unsatisfied ScannerGradationRequirement (GradationTooLow levels required)
                    | cls == ImportantDocument && color /= ColorScan ->
                        Unsatisfied ScannerGradationRequirement ColorScanRequired
                    | otherwise -> Satisfied ScannerGradationRequirement
        minimumFinding i requirement check = case selectFor (Just ScannedPaper) set input i of
            Left problem -> ([], Undetermined requirement problem)
            Right rule -> case value rule of
                MinimumCount required -> case ciScan input of
                    Nothing -> ([ruleRef rule], Undetermined requirement ScanInfoMissing)
                    Just scan -> ([ruleRef rule], check required scan)
                _ -> ([ruleRef rule], Undetermined requirement (UnexpectedRuleValue i))
        searchFinding
            | hasSearchIndex input = Satisfied SearchRequirement
            | otherwise = Unsatisfied SearchRequirement NoSearchCapability


-- | 保存措置の記録で裏付けられる前提。申告がなくても満たす。
isBackedByMeasure :: ComplianceInput -> Condition -> Bool
isBackedByMeasure input c
    | c == Condition "scanner.correction-history" = CorrectionHistorySystem `elem` measures
    | c == Condition "scanner.timestamp-or-input-confirmation" =
        any (`elem` measures) [TimestampApplied, TimestampReceived]
    | otherwise = False
    where
        measures = tamperMeasures (ciRecords input)
