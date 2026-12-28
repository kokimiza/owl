# 付録D エラーコード

形式：`E-<コンテキスト>-<3桁>`。コードは一度公開したら意味を変えない。`E-STO`・`E-CRY`・`E-SYN`・`E-IPC`・`E-NET`・`E-STP` は `InfrastructureError`、それ以外は `DomainError` または CLI の引数エラーである（3.6）。以下は代表例であり、全件は詳細設計で定める。

| コード | 名称 | 対応する不変条件・要件 |
| --- | --- | --- |
| E-SHR-001 | UnsupportedCurrency / UnsupportedCurrencyCode | DR-003 |
| E-SHR-002 | AmbiguousId / AmbiguousReference | 5.2 |
| E-SHR-003 | UnknownId / EntryNotFound / UnknownReference | INV-003 |
| E-SHR-004 | WrongReferenceKind（ID の種類が欄と違う） | 5.2 |
| E-SHR-005 | MalformedReference | 5.2 |
| E-SHR-006 | TooShortReference | 5.2 |
| E-SHR-007 | NonPositiveAmount | 5.1 |
| E-SHR-008 | InvalidContentHash | 7 |
| E-SHR-009 | InvalidDateRange | 5.1 |
| E-SHR-010 | DuplicateAnswer（同じ前提への二つ以上の回答） | FR-RUL-003 |
| E-SHR-011 | DayWithoutFiscalYear（翌期を求める日が、どの会計年度にもない） | FR-MGT-004 |
| E-ACC-001 | DuplicateAccountCode | A1 |
| E-ACC-002 | NotPostable / AggregateAccountOnLine | A3 |
| E-ACC-003 | AttributeLocked | A5 |
| E-ACC-004 | AccountInUse | A6 |
| E-ACC-005 | DuplicateSubaccountCode | A8 |
| E-ACC-006 | SubaccountAccountMismatch / UnknownSubaccountCode | A9 |
| E-ACC-007 | RequiredSubaccountMissing | A9 |
| E-MST-001 | InvalidPrimaryOffice | MS1 |
| E-MST-002 | InvalidOfficeDates | MS2 |
| E-MST-003 | UnknownCounterparty | J13, MS4 |
| E-MST-004 | InactiveMasterReference / InactiveCounterparty | MS4 |
| E-MST-005 | InvalidRegistrationNumber | MS7 |
| E-MST-006 | AmbiguousCounterpartyName（同名の有効な取引先が複数） | MS4 |
| E-MST-007 | DuplicateOfficeId / DuplicateCounterpartyId / DuplicateJournalTemplateId | 5.2 |
| E-MST-008 | OfficeNotFound / CounterpartyNotFound / JournalTemplateNotFound | MS4, MS8 |
| E-MST-009 | BlankOfficeName / BlankCounterpartyName / BlankJournalTemplateName | FR-MST-001, FR-MST-004, FR-MST-005 |
| E-MST-010 | BlankAddressLine / BlankCounterpartyKana / BlankCounterpartyPaymentTerms / BlankJournalTemplateDescription / BlankSearchTerm | FR-MST-001, FR-MST-004, FR-MST-005 |
| E-MST-011 | DuplicateCounterpartyRole / DuplicateSearchTerm | FR-MST-004, FR-MST-005 |
| E-MST-012 | CounterpartyUnchanged / JournalTemplateUnchanged | FR-MST-008 |
| E-MST-013 | CounterpartyAlreadyInactive / JournalTemplateAlreadyInactive / OfficeAlreadyClosed | FR-MST-008, MS2 |
| E-MST-014 | CounterpartyAlreadyActive / JournalTemplateAlreadyActive | FR-MST-008 |
| E-MST-015 | NoDebitTemplateLine / NoCreditTemplateLine | MS8 |
| E-MST-016 | UnbalancedTemplate | MS8 |
| E-MST-017 | UnknownAccountOnTemplateLine | MS8 |
| E-MST-018 | AggregateAccountOnTemplateLine | MS8 |
| E-MST-019 | InactiveAccountOnTemplateLine / InactiveSubaccountOnTemplateLine | MS8 |
| E-MST-020 | SubaccountMismatchOnTemplateLine | MS8 |
| E-MST-021 | RequiredSubaccountMissingOnTemplateLine | MS8 |
| E-MST-022 | CounterpartyUnavailableOnTemplateLine | MS8 |
| E-MST-023 | JournalTemplateInactive | MS8 |
| E-MST-024 | MissingAmountOnTemplateLine | MS8 |
| E-MST-025 | UnknownAmountLine | MS8 |
| E-MST-026 | DuplicateAmountLine | MS8 |
| E-MGT-001 | RequiredAxisMissing | MG2 |
| E-MGT-002 | DimensionValueNotEffective / DimensionValueUnavailable（会計日に有効でない・使用停止） | MG3 |
| E-MGT-003 | DepartmentNotLeaf / DepartmentClosed / DepartmentUnavailableOnLine | MG7 |
| E-MGT-004 | HierarchyCycle | MG6 |
| E-MGT-005 | OccurrenceAlreadyDrafted | MG9 |
| E-MGT-006 | ReversalAlreadyDrafted | MG11 |
| E-MGT-007 | AllocationAlreadyDrafted（P2） | MG15 |
| E-MGT-008 | InvalidAllocationBasis（基準の合計が 0・負の基準） | MG14 |
| E-MGT-009 | SandboxNotIssuable（仮想帳簿の報告の確定・承認・交付） | MG17 |
| E-MGT-010 | InvalidForecastSpec（試行回数・期間・乱数の種の欠落） | 6.24.7.7 |
| E-MGT-011 | AxisNotUsedOnLine（使わない軸の値がある） | MG2 |
| E-MGT-012 | OfficeUnavailableOnLine（会計日に使えない事業所） | MG3 |
| E-MGT-013 | UnknownDepartment（コード・名前に合う部門がない） | MG3 |
| E-MGT-014 | AmbiguousDepartment（同名の部門が複数） | MG3 |
| E-MGT-015 | ReversalPlanMissing | MG11 |
| E-MGT-016 | ReversalEntryNotFound | MG11 |
| E-MGT-017 | ReversalEntryNotPosted | MG11 |
| E-MGT-018 | ReversalAlreadyWithdrawn | MG13 |
| E-MGT-019 | ReversalNotDue | MG12 |
| E-MGT-020 | ReversalPeriodNotOpen | MG12 |
| E-MGT-021 | BlankDimensionName | FR-MGT-001 |
| E-MGT-022 | DimensionAlreadyInactive | FR-MGT-001 |
| E-MGT-023 | BlankDimensionValueCode | FR-MGT-001 |
| E-MGT-024 | BlankDimensionValueName | FR-MGT-001 |
| E-MGT-025 | DuplicateDimensionValueCode | FR-MGT-001 |
| E-MGT-026 | InvalidDimensionValueDates | MG3 |
| E-MGT-027 | BlankDepartmentCode | FR-MGT-002 |
| E-MGT-028 | BlankDepartmentName | FR-MGT-002 |
| E-MGT-029 | DuplicateDepartmentCode | FR-MGT-002 |
| E-MGT-030 | DepartmentAlreadyClosed | FR-MGT-002 |
| E-MGT-031 | InvalidDepartmentDates | FR-MGT-002 |
| E-MGT-032 | HierarchyDuplicateDepartment | MG6 |
| E-MGT-033 | HierarchyVersionExists | FR-MGT-002 |
| E-MGT-034 | ReassignEntryNotPosted | MG4 |
| E-MGT-035 | ReassignLineNotFound | MG4 |
| E-MGT-036 | ReassignTagsUnchanged | MG4 |
| E-MGT-037 | InvalidLineTags | MG3 |
| E-MGT-038 | AxisRequirementUnchanged | MG2 |
| E-MGT-039 | RepeatedAxis | FR-MGT-001 |
| E-MGT-040 | SandboxCanonicalOnly（仮想帳簿での締め・Membership・利用者の構成・値の抹消） | MG16, MG17 |
| E-MGT-041 | SandboxTxNotNext（仮想帳簿の末端に続かない Tx） | MG16 |
| E-MGT-042 | BlankSandboxName | FR-MGT-008 |
| E-MGT-043 | SandboxMissing（この端末にない仮想帳簿） | FR-MGT-008 |
| E-RCR-001 | BlankRecurringDescription | FR-MGT-003 |
| E-RCR-002 | InvalidRecurringDates | FR-MGT-003 |
| E-RCR-003 | InvalidSchedule | FR-MGT-003 |
| E-RCR-004 | RecurringOneSided | FR-MGT-003 |
| E-RCR-005 | RecurringAmountsUnbalanced | FR-MGT-003 |
| E-RCR-006 | RecurringLineUnknown | FR-MGT-003 |
| E-RCR-007 | RecurringLineDuplicated | FR-MGT-003 |
| E-RCR-008 | MissingTemplateAmount | FR-MGT-003 |
| E-RCR-009 | TemplateUnavailable | FR-MGT-003 |
| E-RCR-010 | RecurringNotFound | FR-MGT-003 |
| E-RCR-011 | RecurringAlreadyStopped | FR-MGT-003 |
| E-RCR-012 | OccurrenceAfterStop | FR-MGT-003 |
| E-RCR-013 | NotOccurrenceDay | FR-MGT-003 |
| E-RCR-014 | DuplicateRecurringId | FR-MGT-003 |
| E-PRD-001 | OverlappingFiscalYear | PR1 |
| E-PRD-002 | DateOutsideFiscalYears / OutsideFiscalYears | PR3 |
| E-EVD-001 | DuplicateEvidence | E1 |
| E-IMP-001 | AlreadyImported | FR-IMP-005 |
| E-IMP-002 | ProfileMismatch（必須列の欠落等） | FR-IMP-004 |
| E-MAT-001 | TargetRetracted | I2 |
| E-EVT-001 | ConfirmedFactImmutable | F1 |
| E-EVT-002 | ReasonRequired / EmptyReason | F6 |
| E-POL-001 | RetroactivePolicy | PO2 |
| E-DEC-001 | ManualDecisionRequired | D5 |
| E-DEC-002 | DecisionNotConfirmed / AlreadySuperseded | D2 |
| E-DEC-003 | DecisionNotFound | 5.2 |
| E-DEC-004 | DecisionNotProposed | D7 |
| E-DEC-005 | DecisionSubjectUnavailable | D6 |
| E-DEC-006 | DecisionReasonRequired | D5, D8 |
| E-DEC-007 | InvalidDecisionOutcome | D3, D8 |
| E-DEC-008 | MissingJournalTarget | D3 |
| E-DEC-009 | UnexpectedJournalTarget | D3 |
| E-DEC-010 | DecisionBasisChanged | D4, D7 |
| E-DEC-012 | DuplicateDecisionId | 5.2 |
| E-JNL-001 | Unbalanced | J1 |
| E-JNL-002 | CurrencyMismatch | J3 |
| E-JNL-003 | UnknownAccount / UnknownAccountOnLine / UnknownAccountCode | J4 |
| E-JNL-004 | InactiveAccount / InactiveAccountOnLine | J4 |
| E-JNL-005 | PeriodClosed | J5 |
| E-JNL-006 | DuplicatePostingKey | J7 |
| E-JNL-007 | AlreadyReversed | J8 |
| E-JNL-008 | HasActiveClearings | J10 |
| E-JNL-009 | PossibleDuplicate | 6.8.3 |
| E-JNL-010 | DuplicateEntryId | 6.8 |
| E-JNL-011 | NotDraft | 6.8 |
| E-JNL-012 | LineNotFound | 6.8 |
| E-JNL-013 | ReversalOnlyViaReverse | J8 |
| E-JNL-014 | OriginKindMismatch | 6.8 |
| E-JNL-015 | NoDebitLine | J2 |
| E-JNL-016 | NoCreditLine | J2 |
| E-JNL-017 | InactiveSubaccount / InactiveSubaccountOnLine | A9 |
| E-JNL-018 | OpeningNotOnFirstDay | 6.8 |
| E-JNL-019 | OpeningExists | 6.8 |
| E-JNL-020 | NotPosted | J8 |
| E-JNL-021 | CannotReverseReversal | J8 |
| E-JNL-022 | ReversalBeforeOriginal | J8 |
| E-JNL-023 | HasActiveAdjustments | J10 |
| E-JNL-024 | CannotAmendAdjustment | 6.17 |
| E-JNL-025 | AmendmentBeforeOriginal | 6.17 |
| E-JNL-026 | AmendmentOnlyViaCommand | 6.17 |
| E-JNL-027 | CorrectionGroupMismatch | 6.17 |
| E-JNL-028 | NoEffectiveChange | 6.17 |
| E-JNL-029 | ReversalPlanNotAfterEntry | MG12 |
| E-JNL-030 | HasScheduledReversal | MG13 |
| E-JNL-031 | ScheduledReversalObsolete | MG13 |
| E-JNL-032 | ScheduledReversalDiffers | MG12 |
| E-JNL-033 | NotPossibleDuplicates | 6.8.3 |
| E-JNL-034 | AlreadyDistinguished | 6.8.3 |
| E-CLR-001 | OverClearing | C2 |
| E-CLR-002 | AccountOrRoleMismatch | C1 |
| E-CLR-003 | AppliedBeforeOrigin | C3 |
| E-CLR-004 | AppliedInClosedPeriod | C4 |
| E-CLR-005 | AlreadyCancelled | C5 |
| E-CLR-006 | InvalidClearingLine（消込の対象にできない明細の指定） | C1 |
| E-CLR-007 | ClearingRequiresPosted（下書きの仕訳と同時の消込） | C1 |
| E-REC-001 | AlreadyPaired | R1 |
| E-AST-001 | NotCapitalized | AS1 |
| E-AST-002 | NotAvailableForUse | AS2 |
| E-AST-003 | AlreadyDisposed | AS6 |
| E-CTR-001 | DuplicateContractId | 5.2 |
| E-CTR-002 | ContractNotFound | 5.2 |
| E-CTR-003 | BlankContractTitle | CT1 |
| E-CTR-004 | ContractCounterpartyNotFound | CT3 |
| E-CTR-005 | InvalidContractDates | CT1, CT4 |
| E-CTR-006 | InvalidNoticeDays | CT1 |
| E-CTR-007 | InvalidRenewalMonths | CT2 |
| E-CTR-008 | InvalidPaymentTerms | CT2 |
| E-CTR-009 | ContractAlreadyTerminated | CT4, 6.34.2 |
| E-CTR-010 | ContractEvidenceNotFound | CT5 |
| E-CTR-011 | ContractEvidenceAlreadyLinked | CT5 |
| E-CTR-012 | ContractEvidenceNotLinked | CT5 |
| E-CTR-013 | TermsAlreadyAgreed | 6.34.2 |
| E-CTR-014 | TermsNotAgreed | 6.34.2 |
| E-CTR-015 | PaymentStatedTwice | 6.34.2 |
| E-CTR-016 | ConventionFromAnotherCounterparty | DEC-045 |
| E-SCH-001 | NegativeRate | FR-SCH-001 |
| E-SCH-002 | RatesNotInOrder | FR-SCH-001 |
| E-SCH-003 | NoRateAtOpening | FR-SCH-001 |
| E-SCH-004 | InvalidCycle | FR-SCH-001 |
| E-SCH-005 | InvalidNumberOfDues | FR-SCH-001 |
| E-SCH-006 | FirstDueNotAfterOpening | FR-SCH-001 |
| E-SCH-007 | FirstDueNotAtMonthEnd | FR-SCH-001 |
| E-SCH-008 | LevelPaymentInAdvance | 6.34.4 |
| E-SCH-009 | AmendmentBeforeOpening | PS3 |
| E-SCH-010 | AmendmentOutOfOrder | PS3 |
| E-SCH-011 | NewDueBeforeAmendment | PS3 |
| E-SCH-012 | AdvanceInterestAlreadyPaid | 6.34.4 |
| E-SCH-013 | PrepaymentExceedsPrincipal | PS1 |
| E-SCH-014 | NoPaymentToReduce | FR-SCH-005 |
| E-SCH-015 | NothingLeftToAmend | PS1 |
| E-SCH-016 | PrincipalNotReduced | PS4 |
| E-SCH-017 | AmendmentRepeated | PS3 |
| E-STL-001 | NoSuchPayment | FR-SCH-006 |
| E-STL-002 | SettlingJournalNotFound | FR-SCH-006 |
| E-STL-003 | SettlingJournalCancelled | FR-SCH-006 |
| E-STL-004 | AlreadyMatched | FR-SCH-006 |
| E-STL-005 | SettlementNotMatched | FR-SCH-006 |
| E-STL-006 | SettlingLineNotFound | FR-SCH-006 |
| E-STL-007 | SettlingLineOnWrongSide | FR-SCH-006 |
| E-STL-008 | SettlingLineExceeded | PS6 |
| E-STL-009 | OrderNotFollowed | FR-SCH-006 |
| E-STL-010 | NoStatutoryOrder | FR-SCH-006 |
| E-STL-011 | MoreThanOwed | FR-SCH-006 |
| E-STL-012 | NothingOwed | FR-SCH-006 |
| E-STL-013 | CandidateAlreadyMade | PS5 |
| E-STL-014 | PartsNotObvious | FR-SCH-006 |
| E-STL-015 | PaidBeforeOpening | FR-SCH-006 |
| E-STL-016 | NoAccountFor | FR-SCH-006 |
| E-STL-017 | NoInterestToAccrue | 6.34.4 |
| E-APT-001 | NotWholeCalendarMonths | FR-SCH-008 |
| E-APT-002 | NotWholeContractMonths | FR-SCH-008 |
| E-APT-003 | StartsOnFirstOfMonth | FR-SCH-008 |
| E-APT-004 | NoSuchApportionment | FR-SCH-008 |
| E-APT-005 | ApportionmentNotRunning | FR-SCH-008 |
| E-APT-006 | EndOutsidePeriod | FR-SCH-008 |
| E-APT-007 | InvalidRefund | FR-SCH-008 |
| E-CPS-001 | StatedAmountNegative | FR-SCH-003 |
| E-CPS-002 | StatedOutOfOrder | FR-SCH-003 |
| E-CPS-003 | StatedOutsidePlan | FR-SCH-003 |
| E-CPS-004 | NoSuchCounterpartySchedule | FR-SCH-003 |
| E-CPS-005 | CounterpartyScheduleAlreadyWithdrawn | FR-SCH-003 |
| E-CLS-001 | CloseBlocked | FR-CLS-011 |
| E-CLS-002 | Unacknowledged | FR-CLS-012 |
| E-CLS-003 | AlreadyClosed | FR-CLS-015 |
| E-CLS-004 | PreviousPeriodOpen | 6.11.2 |
| E-CLS-005 | ReopenOrder | CL2 |
| E-CLS-006 | ReopensFiledPeriod（申告済みの期間の締めを、--already-filed を付けずに再開しようとした） | FR-AMD-004 |
| E-CHG-001 | ChangeCategoryRequired（確定判断の改訂に変更区分がない） | FR-CHG-001, C1 |
| E-CHG-002 | AssessmentConclusionRequired | FR-CHG-002, FR-CHG-003 |
| E-CHG-003 | ErrorAssessmentUnavailable | FR-CHG-001, C3 |
| E-CHG-004 | PolicyChangeMismatch | FR-CHG-001, C4 |
| E-CHG-005 | EstimateChangeOnKind | FR-CHG-001, C5 |
| E-CHG-006 | AmendmentRequiresPosting | FR-CHG-001, C2 |
| E-CHG-007 | PeriodEffectsWithoutRestatement | FR-CHG-005 |
| E-CHG-008 | UnknownEffectYear | FR-CHG-005 |
| E-CHG-009 | EffectYearNotPrior | FR-CHG-005 |
| E-CHG-010 | UnknownEffectAccount | FR-CHG-005 |
| E-CHG-011 | UnbalancedPeriodEffects | RS1 |
| E-CHG-012 | PeriodEffectsDisagreeWithPostings | RS2 |
| E-CHG-013 | EffectBeforeImpracticable | RS3 |
| E-RPT-001 | ReportImmutable | RV1 |
| E-RPT-002 | NotApproved（承認前の交付） | RV3 |
| E-RPT-003 | AlreadyIssued（交付済みの版の差し替え） | RV4 |
| E-TXP-001 | OverlappingTaxPeriod | TP1 |
| E-TXP-002 | ProfileMissing / TaxPeriodNotFound（課税期間の属性がない） | TP3 |
| E-TXP-003 | InconsistentBusinessStatus（事業をしていない個人の課税期間に、事業者だけの属性がある。または、その逆） | FR-TXP-006 |
| E-TXP-004 | TaxpayerTypeChanged（個人と法人を課税期間で切り替えた） | 6.29.1 |
| E-TAX-001 | InvalidTaxAmount（税額が負） | FR-TAX-002 |
| E-TAX-002 | InvalidTaxRate（税率が 0% から 100% の間でない） | FR-TAX-002 |
| E-TAX-003 | AssessmentAlreadySuperseded（置き換え済みの判定の再評価） | FR-TAX-014 |
| E-TAX-004 | ContradictsCategory（区分と税率・税額の矛盾） | FR-TAX-002 |
| E-TAX-005 | TaxRateOnUntaxed（税額を伴わない明細に税率を指定した） | FR-TAX-002 |
| E-TAX-006 | RegistrationCheckedInFuture（相手方の登録を確かめた日が、記録する日より後にある） | FR-JNL-015 |
| E-TAX-007 | TaxRateNotInRules（その区分の規則のどの版にもない税率） | FR-TAX-002 |
| E-TAX-008 | InconsistentLineTax（明細の消費税の記録が、それ自身と矛盾する） | FR-JNL-015 |
| E-TAX-009 | InitialReturnExists（同じ税目・同じ期間の最初の申告が、すでにある） | WH5 |
| E-TAX-010 | ReturnPeriodNotRecorded（申告の期間が、課税期間として記録されていない） | FR-AMD-004 |
| E-TAX-011 | ReturnAlreadyWithdrawn（取り下げた申告への訂正と、二度目の取下げ） | FR-AMD-004 |
| E-TAX-012 | ReturnHasAmendment（訂正した申告が残っている申告の取下げ） | WH3 |
| E-RUL-001 | RuleGap（規則なし・重複・下書きのみ。判定は NeedsReview） | FR-RUL-003 |
| E-RUL-002 | MissingVerification（確認日のない PrimarySourceChecked） | FR-RUL-003 |
| E-RUL-003 | UnknownCondition（規則にない前提への回答） | FR-RUL-003 |
| E-PRS-001 | UnclassifiedEvidence | FR-PRS-001 |
| E-PRS-002 | ObligationActive（保存義務の残る所在・値の削除） | FR-PRS-007, ST3 |
| E-PRS-002 | BooksStillRetained（帳簿の保存期間が過ぎていない・計算できない値の抹消） | FR-RET-004, 9.15.3 |
| E-PRS-003 | ClassificationUnchanged | FR-PRS-001 |
| E-PRS-004 | NotStatutory | FR-PRS-007 |
| E-PRS-005 | ObligationAlreadyReleased | FR-RET-004 |
| E-PRS-006 | RetentionUnchanged | FR-RET-003 |
| E-PRS-007 | RuleSetNotAdopted | FR-RUL-003 |
| E-PRS-008 | RegulationEvidenceNotFound | FR-ETX-002 |
| E-STG-001 | DuplicateStorageIdentity | ST6 |
| — | OriginalAlreadyRedacted（抹消を宣言した原本の所在の登録） | FR-RET-004, 9.15.4 |
| E-STG-002 | CredentialInIdentity | ST1, FR-STG-007 |
| E-MEM-001 | LastOwner | MB1 |
| E-MEM-002 | NotPermitted（ManageMembership がない） | MB2 |
| E-MEM-003 | AlreadyRevoked | MB3 |
| E-MEM-004 | InvitationInvalid（使用済み・期限切れ・試行回数の超過） | 9.10.3 |
| E-ACT-001 | ApprovalMissing（本人確認を求める操作に承認がない） | AU5 |
| E-ACT-002 | ApprovalUnavailable（ネットワーク・Bluetooth・未対応の OS・中断・タイムアウト。理由を区別して示す） | AU5, 6.25.10 |
| E-ACT-003 | ApprovalInvalid（別の Tx への承認・client data・RP ID・UP・UV・署名） | AU3 |
| E-ACT-004 | UnknownActor / RetiredActor | AU4 |
| E-ACT-005 | RevokedCredential / UnknownCredential | AU4 |
| E-ACT-006 | ApproverNotPermitted（求める役割がない） | AU5 |
| E-ACT-007 | LastOwnerCredential（最後の Owner・最後のパスキー、パスキーを持つ Owner のいない方針の変更） | AU1, AU2 |
| E-ACT-008 | AlreadyRetired / AlreadyRevoked | AU8 |
| E-ACT-009 | SessionInvalid（別の端末・祖先にない・サインアウト後・期限外のセッション） | AU10 |
| E-ACT-010 | InvitationInvalid（使用済み・期限切れ・取り消し済み・招待の鍵の署名の不一致・対象の変更） | AU9 |
| E-ACT-011 | CredentialProofInvalid（足すパスキーの所有の証明がない・同じ Tx の公開鍵で検証できない・別の用途の署名） | AU12 |
| E-ACT-012 | CredentialAdditionNotAuthorized（すでにパスキーを持つ利用者への、権限のない追加） | AU13 |
| E-RED-001 | NotRedactable（抹消できない欄） | 9.15 |
| E-RED-002 | AlreadyRedacted / ValueAlreadyRedacted | 9.15 |
| E-HIS-001 | UnknownRef | 6.14.1 |
| E-STO-001 | Locked | 9.5 |
| E-STO-002 | Stale（判断に使った末端が古い） | 9.5 |
| E-STO-003 | UnsupportedFormat | DR-043 |
| E-STO-004 | Diverged（帳簿全体に効く操作の拒否） | FR-DST-009 |
| E-STO-005 | WriteFailed（容量不足等） | NFR-REL-002 |
| E-STO-006 | ManifestMismatch（更新拒否） | FR-VER-006, CHK-INT-04 |
| E-STO-006 | ValueMissing（抹消を宣言していない値の欠落。更新拒否） | 9.15.3, CHK-INT-04 |
| E-STO-007 | RestoreTargetNotEmpty | NFR-BKP-005 |
| E-STO-008 | TooLargeToSync（暗号化した後の大きさが、他の端末へ送れる上限を超える） | 9.11.5 |
| E-CRY-001 | KeyStoreUnavailable | 9.8.2 |
| E-CRY-002 | KeyNotFound（鍵の版がない。鍵の更新の Tx だけが届き、新しい鍵がまだない間の記録の拒否を含む） | 9.8 |
| E-CRY-003 | DecryptFailed | NFR-SEC-016 |
| E-CRY-004 | UnknownAlgorithm | CR5 |
| E-SYN-001 | ForeignRepository | 9.11.6 |
| E-SYN-002 | InvalidSignature | 9.3.5 |
| E-SYN-003 | RevokedPeer / Unauthorized | 9.3.5, FR-MEM-003 |
| E-SYN-004 | InvalidMerge | 9.3.5 |
| E-SYN-005 | StaleManifest | 9.4.3 |
| E-SYN-006 | Equivocation | 9.3.4 |
| E-IPC-001 | EngineNotRunning | 9.9 |
| E-IPC-002 | ConnectionRejected（接続元・トークン・版の不一致） | 9.9.3 |
| E-NET-001 | PeerUnreachable | 9.10 |
| E-NET-002 | AuthenticationFailed | 9.10.2 |
| E-STP-001 | ProviderUnreachable | 9.12.1 |
| E-STP-002 | UnsupportedOperation | ST2 |
| E-STP-003 | HashMismatch（原本の取込・取得） | 9.12.2, 9.11.8 |
| E-CLI-001 | InvalidArgument | 11.6 |
| E-CLI-002 | ConfirmationRequired | UX-011 |

---

以上
