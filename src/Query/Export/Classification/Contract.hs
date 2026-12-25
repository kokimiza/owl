-- | 契約の、型と欄の扱い。
module Query.Export.Classification.Contract
    ( contractFields
    )
where

import Query.Export.Classification.Field


contractFields :: [TypeFields]
contractFields =
    [ shown
        "Domain.Contract.Agreement.AgreedTerms"
        [ "agreedAmendments"
        , "agreedTerms"
        , "counterpartySchedules"
        ]
    , shown
        "Domain.Contract.Apportionment.Apportionment"
        [ "apportionmentNumber"
        , "apportionmentStatus"
        , "apportionmentTerms"
        ]
    , shown
        "Domain.Contract.Apportionment.ApportionmentBasis"
        [ "ByCalendarMonth"
        , "ByContractMonth"
        , "ByDay"
        ]
    , shown "Domain.Contract.Apportionment.ApportionmentSide" ["PaidInAdvance", "ReceivedInAdvance"]
    , shown
        "Domain.Contract.Apportionment.ApportionmentStatus"
        [ "Apportioning"
        , "ApportionmentRetracted"
        , "EndedEarly"
        ]
    , shown
        "Domain.Contract.Apportionment.ApportionmentTerms"
        [ "apportionedTotal"
        , "apportionmentBasis"
        , "apportionmentRounding"
        , "apportionmentSide"
        , "servicePeriod"
        ]
    , shown "Domain.Contract.Apportionment.FirstMonth" ["CountFirstMonth", "SkipFirstMonth"]
    , shown "Domain.Contract.Purpose.SettlementPurpose" ["Fees", "Interest", "Principal"]
    , shown
        "Domain.Contract.Schedule.Line.LineKey"
        [ "Installment"
        , "OpeningInterest"
        , "PrepaymentLine"
        ]
    , shown
        "Domain.Contract.Settlement.AllocationBasis"
        [ "AgreedByParties"
        , "AgreedInContract"
        , "StatutoryOrder"
        ]
    , shown
        "Domain.Contract.Settlement.Settlement"
        [ "settledBy"
        , "settledLine"
        , "settlementBasis"
        , "settlementParts"
        ]
    , shown "Domain.Contract.Settlement.SettlementPart" ["partAmount", "partLine", "partPurpose"]
    , shown "Domain.Contract.Schedule.Terms.Amendment" ["PrincipalPrepaid", "TermsAmended"]
    , shown
        "Domain.Contract.Schedule.Terms.BoundaryDays"
        [ "ExcludeBothDays"
        , "ExcludeFirstDay"
        , "ExcludeLastDay"
        , "IncludeBothDays"
        ]
    , shown "Domain.Contract.Schedule.Terms.DailyBasis" ["Over365", "OverActualYear"]
    , shown "Domain.Contract.Schedule.Terms.DayCount" ["Daily", "Monthly"]
    , shown
        "Domain.Contract.Schedule.Terms.DueDateRule"
        [ "cycleInMonths"
        , "dueDay"
        , "firstDueOn"
        , "holidayRule"
        , "numberOfDues"
        ]
    , shown "Domain.Contract.Schedule.Terms.DueDay" ["EndOfMonth", "SameDayOfMonth"]
    , shown "Domain.Contract.Schedule.Terms.FinancingSide" ["Borrowed", "Lent"]
    , shown
        "Domain.Contract.Schedule.Terms.FinancingTerms"
        [ "dueDates"
        , "interest"
        , "opening"
        , "rates"
        , "repayment"
        , "side"
        ]
    , shown
        "Domain.Contract.Schedule.Terms.HolidayRule"
        [ "KeepDueDate"
        , "NextBusinessDay"
        , "NextBusinessDayInMonth"
        , "PreviousBusinessDay"
        ]
    , shown "Domain.Contract.Schedule.Terms.InterestConvention" ["dayCount", "rounding", "timing"]
    , shown "Domain.Contract.Schedule.Terms.InterestTiming" ["InAdvance", "InArrears"]
    , shown "Domain.Contract.Schedule.Terms.MovedDates" ["CountToMovedDate", "CountToOriginalDate"]
    , shown "Domain.Contract.Schedule.Terms.OpeningPrincipal" ["AtInception", "CarriedIn"]
    , shown
        "Domain.Contract.Schedule.Terms.Prepayment"
        [ "prepaidAmount"
        , "prepaymentEffect"
        , "prepaymentInterest"
        ]
    , shown "Domain.Contract.Schedule.Terms.PrepaymentEffect" ["KeepPayment", "ReducePayment"]
    , shown "Domain.Contract.Schedule.Terms.PrepaymentInterest" ["PayOnNextDue", "PayWithPrepayment"]
    , shown "Domain.Contract.Agreement.RecordedAmendment" ["amendmentReason", "recordedAmendment"]
    , shown
        "Domain.Contract.Schedule.Terms.RepaymentMethod"
        [ "Bullet"
        , "LevelPayment"
        , "LevelPrincipal"
        ]
    , shown
        "Domain.Contract.Schedule.Terms.TermsChange"
        [ "ChangeDueDates"
        , "ChangeInterest"
        , "ChangeRate"
        , "ChangeRepayment"
        ]
    , shown "Domain.Contract.Content.BillingCycle" ["BillingCycle"]
    , shown
        "Domain.Contract.Record.Contract"
        [ "contractApportionments"
        , "contractContent"
        , "contractEvidence"
        , "contractId"
        , "contractSettlements"
        , "contractTerms"
        , "terminatedOn"
        ]
    , shown
        "Domain.Contract.Content.ContractInput"
        [ "contractCounterparty"
        , "contractEndsOn"
        , "contractKind"
        , "contractNote"
        , "contractNoticeDays"
        , "contractPayment"
        , "contractRenewal"
        , "contractStartsOn"
        , "contractTitle"
        ]
    , shown
        "Domain.Contract.Content.ContractKind"
        [ "InsuranceContract"
        , "LeaseContract"
        , "LoanContract"
        , "OtherContract"
        , "ServiceContract"
        , "SubscriptionContract"
        ]
    , shown "Domain.Contract.State.ContractState" ["ContractState"]
    , shown
        "Domain.Contract.CounterpartySchedule.CounterpartySchedule"
        [ "scheduleEvidence"
        , "scheduleMadeOn"
        , "statedPayments"
        ]
    , shown
        "Domain.Contract.CounterpartySchedule.RecordedSchedule"
        [ "amendmentsBefore"
        , "recordedNumber"
        , "recordedSchedule"
        , "withdrawnFor"
        ]
    , shown
        "Domain.Contract.CounterpartySchedule.StatedPayment"
        [ "statedDueOn"
        , "statedInterest"
        , "statedNumber"
        , "statedPrincipal"
        , "statedRemaining"
        ]
    , shown
        "Domain.Contract.Content.PaymentTerms"
        [ "firstPaymentOn"
        , "paymentAmount"
        , "paymentCycle"
        ]
    , shown "Domain.Contract.Content.RenewalTerms" ["AutoRenewal", "ManualRenewal", "NoRenewal"]
    ]
