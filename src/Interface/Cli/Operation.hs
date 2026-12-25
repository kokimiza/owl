{- | 記録の操作のコマンドの構文（設計書 11.2）：締め・期間・固定資産・報告・消込・照合。

引数をリクエスト DTO に詰めるだけで、識別子の解決と業務規則はユースケースが行う。
構文に合わなければ 'Nothing'（呼び出し側が使い方を示す）。
-}
module Interface.Cli.Operation
    ( module Interface.Cli.Operation.Type
    , closeOperation
    , periodOperation
    , assetOperation
    , reportOperation
    , taxOperation
    , recurringOperation
    , dimensionOperation
    , departmentOperation
    , reversalOperation
    , clearOperation
    , reconcileOperation
    , taxpayerOperation
    , eventOperation
    , matchOperation
    , evidenceOperation
    , evidenceOperations
    , journalOperation
    , openingOperation
    , postOperation
    , reverseOperation
    , decideOperation
    , assessOperation
    , addOperation
    , importOperation
    , factEditOperation
    , decisionOperation
    , assessmentOperation
    , policyOperation
    , amendReportOperation
    , documentFieldsOperation
    , bookSettingOperation
    , transactionOption
    , accountOperation
    , masterOperation
    , amendOperation
    , complianceOperation
    )
where

import Interface.Cli.Operation.Amend
import Interface.Cli.Operation.Asset
import Interface.Cli.Operation.Classification
import Interface.Cli.Operation.Clearing
import Interface.Cli.Operation.Compliance
import Interface.Cli.Operation.Decision
import Interface.Cli.Operation.Evidence
import Interface.Cli.Operation.Fact
import Interface.Cli.Operation.Import
import Interface.Cli.Operation.Journal
import Interface.Cli.Operation.Master
import Interface.Cli.Operation.Period
import Interface.Cli.Operation.Recurring
import Interface.Cli.Operation.Report
import Interface.Cli.Operation.Tax
import Interface.Cli.Operation.Type

