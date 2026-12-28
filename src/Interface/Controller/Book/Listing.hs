{- | 記録を読むコマンドの入口（設計書 11.2）：一覧・検索・未確定の確認・残高・報告・法定保存・保存先。

帳簿を開き、識別子を解決し、読み取りモデルを照会して示す。帳簿を変えず、業務規則を持たない。
端末の Tx が分岐して待っているときは、表示がこの端末の側のものであることを添える。
-}
module Interface.Controller.Book.Listing
    ( runListing
    )
where

import Data.Maybe (isNothing)
import Data.Time.LocalTime (getZonedTime)
import Data.UUID.Types (UUID)

import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Cli.Status (StatusText (NoBook), statusText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli.Listing
import Interface.Controller.Book.Listing.Classification
import Interface.Controller.Book.Listing.Common
import Interface.Controller.Book.Listing.Contract
import Interface.Controller.Book.Listing.Planned
import Interface.Controller.Book.Listing.Preservation
import Interface.Controller.Book.Listing.Record
import Interface.Controller.Book.Listing.Report
import Interface.Controller.Book.Listing.Taxpayer
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Controller.Sandbox.Working (bannerOf, framed, markedAs)
import Interface.Presenter.Book.Listing
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Export.Export
    ( presentExportFileError
    , presentExportWarnings
    , presentExportWritten
    )
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


runListing :: Language -> KeyStore -> UUID -> FilePath -> Listing -> IO Outcome
runListing lang keys peer root wanted =
    openWorkingBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [statusText lang NoBook]) 4)
            | otherwise -> framed lang book do
                now <- getZonedTime
                noted book <$> answer (Inquiry lang now book) book root wanted
    where
        noted book (Outcome (Notice tone body) code) =
            Outcome (Notice tone (body <> [listingText lang DivergedNote | openedDiverged book])) code


answer :: Inquiry -> OpenBook -> FilePath -> Listing -> IO Outcome
answer inquiry book root = \case
    EvidenceLocations wanted -> answered <$> evidenceLocations inquiry wanted
    LoanSchedule wanted asOf (ScheduleFile out) -> writing out (loanDocument inquiry wanted asOf)
    ApportionmentOf wanted chosen asOf (Just out) -> writing out (apportionmentFile inquiry wanted chosen asOf)
    Records query -> pureAnswer (records inquiry query)
    OneRecord kinds wanted -> pureAnswer (oneRecord inquiry kinds wanted)
    ReviewList -> pureAnswer (reviewList inquiry)
    UnresolvedObservations -> showing (unresolvedObservations inquiry)
    MatchesFor wanted -> pureAnswer (matchesFor inquiry wanted)
    KnownFacts day -> showing (knownFacts inquiry day)
    MasterRows wanted -> showing (presentMasterTable lang today (tabOf wanted) state)
    AccountRows element -> showing (presentAccounts lang today element state)
    Subaccounts wanted -> pureAnswer (presentSubaccounts lang today state <$> accountNamed inquiry wanted)
    AccountBalance wanted asOf scope -> pureAnswer (accountBalance inquiry wanted asOf scope)
    OpenItems query -> pureAnswer (openItems inquiry query)
    Statements query -> pureAnswer (statement inquiry query)
    LineageOf wanted -> pureAnswer (lineageOf inquiry wanted)
    SubsequentTo wanted -> pureAnswer (subsequentTo inquiry wanted)
    FiscalPeriods -> showing (presentPeriods lang state)
    ClosingCheck wanted -> pureAnswer (closingCheck inquiry wanted)
    TaxAssessments -> showing (taxAssessmentList inquiry)
    TaxReturns -> showing (taxReturnList inquiry)
    TaxAssessmentOf wanted -> pureAnswer (taxAssessmentOf inquiry wanted)
    TaxpayerNow -> showing (presentTaxpayer lang state)
    TaxpayerHistory -> showing (presentTaxpayerHistory lang state)
    LoanSchedules asOf wanted -> pureAnswer (loanSchedules inquiry asOf wanted)
    LoanSchedule wanted asOf detail -> pureAnswer (loanSchedule inquiry wanted asOf detail)
    Apportionments asOf wanted -> pureAnswer (apportionments inquiry asOf wanted)
    ApportionmentOf wanted chosen asOf Nothing -> pureAnswer (apportionmentOf inquiry wanted chosen asOf)
    DimensionList -> showing (dimensionList inquiry)
    DimensionTotals axis query -> pureAnswer (dimensionTotals inquiry axis query)
    DepartmentTree asOf -> showing (departmentTree inquiry asOf)
    DepartmentTotals breakdown query -> pureAnswer (departmentTotals inquiry breakdown query)
    RecurringList asOf -> pureAnswer (recurringList inquiry asOf)
    RecurringOf wanted asOf -> pureAnswer (recurringOf inquiry wanted asOf)
    CashForecast asOf setting detail -> pureAnswer (cashForecast inquiry asOf setting detail)
    ReversalList asOf -> pureAnswer (reversalList inquiry asOf)
    DepreciationSchedule wanted -> pureAnswer (depreciationSchedule inquiry wanted)
    PreservationStatus wanted name -> pureAnswer (preservationStatus inquiry wanted name)
    RetentionList wanted -> pureAnswer (retentionList inquiry wanted)
    LegalRules wanted -> pureAnswer (legalRules inquiry wanted)
    StorageDetail wanted -> pureAnswer (storageDetail inquiry wanted)
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry
        today = inquiryDay inquiry
        shown body = Outcome (Notice Succeeded body) 0
        answered = either (Outcome . Notice Failed <*> const 1) shown
        pureAnswer = pure . answered
        showing = pure . shown
        tabOf = \case
            OfficeTable -> OfficesTab
            CounterpartyTable -> CounterpartiesTab
            TemplateTable -> TemplatesTab
        -- 文書と、書き出したときに添える注意
        writing out = \case
            Left problems -> pureAnswer (Left problems)
            Right (document, notes) -> do
                written <- writeExport root out (renderExport (bannerOf lang book) (markedAs book document))
                pure case written of
                    Left err -> Outcome (Notice Failed [presentExportFileError lang err]) 4
                    Right () ->
                        shown (presentExportWritten lang out document : presentExportWarnings lang document <> notes)
