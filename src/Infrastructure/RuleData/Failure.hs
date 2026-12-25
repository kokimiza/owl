-- | 規則のデータを読めない理由（設計書 6.19）。
module Infrastructure.RuleData.Failure
    ( RuleDataError (..)
    )
where

import Data.Text (Text)

import Domain.LegalRule (RuleError, RuleId, RuleVersion)


data RuleDataError
    = RuleDataUnreadable FilePath Text
    | RuleFileInvalid FilePath [String]
    | -- | ファイル名（@<rule-id>\@<version>.toml@）と内容の規則・版が合わない
      RuleFileNameMismatch FilePath RuleId RuleVersion
    | RuleSetInvalid [RuleError]
    deriving stock (Eq, Show)
