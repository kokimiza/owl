-- | 科目表の判断の失敗（設計書 6.1.2）。
module Domain.Book.Account.Error
    ( AccountError (..)
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Book.Account.Entity
import Domain.Management.Tags (Axis)


data AccountError
    = DuplicateAccountId AccountId
    | DuplicateCode AccountCode
    | EmptyCode
    | EmptyName
    | RootExists AccountType
    | MissingAccountType
    | AccountTypeOnlyForRoot
    | RootMustBeAggregate
    | ParentNotFound AccountId
    | ParentIsPostable AccountId
    | ParentInactive AccountId
    | FlagRequiresPostable
    | AccountNotFound AccountId
    | CannotMoveRoot
    | AccountTypeMismatch AccountType AccountType
    | CycleDetected
    | AlreadyUnderParent
    | NonZeroBalance AccountId
    | OpenItemsRemain AccountId
    | HasActiveChildren AccountId
    | CannotDeactivateRoot
    | AlreadyInactive AccountId
    | AlreadyActive AccountId
    | AccountInactive AccountId
    | DuplicateSubaccountId SubaccountId
    | DuplicateSubaccountCode AccountId AccountCode
    | EmptySubaccountCode
    | EmptySubaccountName
    | SubaccountOnAggregate AccountId
    | SubaccountNotFound AccountId SubaccountId
    | SubaccountAlreadyInactive SubaccountId
    | SubaccountAlreadyActive SubaccountId
    | RequiredWithoutSubaccounts AccountId
    | SubaccountRequirementUnchanged AccountId
    | AxisRequirementUnchanged AccountId Axis
    deriving stock (Data, Eq, Generic, Show)
