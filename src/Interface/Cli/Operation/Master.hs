-- | 勘定科目とマスタの構文。
module Interface.Cli.Operation.Master
    ( accountOperation
    , masterOperation
    )
where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountRequest (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountRequest (..))
import Application.Port.Chart.MoveAccount (MoveAccountRequest (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountRequest (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountRequest (..))
import Application.Port.Chart.RenameAccount (RenameAccountRequest (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementRequest (..))
import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateRequest (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyRequest (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateRequest (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeRequest (..))
import Application.Port.Master.CloseOffice (CloseOfficeRequest (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyRequest (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateRequest (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyRequest (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateRequest (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateRequest (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeRequest (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeRequest (..))
import Application.Port.Resolve.Input
    ( CounterpartyRequest (..)
    , JournalTemplateRequest (..)
    , OfficeRequest (..)
    )
import Domain.Master.Counterparty (CounterpartyRole (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


{- | @owl account add CODE NAME --parent CODE [--summary] [--contra] [--open-item] [--reconcilable]@ と、
@rename CODE NEW-CODE NEW-NAME | move CODE PARENT | deactivate CODE | reactivate CODE@、
@subaccount add ACC SUB NAME | change ACC SUB NEW-SUB NEW-NAME | deactivate ACC SUB | reactivate ACC SUB@、
@subaccount-requirement ACC required|optional@。追加のほかは @--reason@ を要する（FR-ACC-*、FR-MST-003）。
-}
accountOperation :: [String] -> Maybe (FilePath, Operation)
accountOperation args = do
    (book, a) <-
        parsed ["--summary", "--contra", "--open-item", "--reconcilable"] [] ["--parent", "--reason"] args
    let
        because make = make <$> required "--reason" a
    fmap (book,) $ case map T.pack (positional a) of
        ["add", code', name] ->
            ( \parent ->
                OnChart . AddAccountOp $
                    AddAccountRequest {
                        aaCode = code'
                        , aaName = name
                        , aaParent = parent
                        , aaPostable = not (flag "--summary" a)
                        , aaContra = flag "--contra" a
                        , aaOpenItem = flag "--open-item" a
                        , aaReconcilable = flag "--reconcilable" a
                        }
            )
                <$> required "--parent" a
        ["rename", code', new, name] -> because (OnChart . RenameAccountOp . RenameAccountRequest code' new name)
        ["move", code', parent] -> because (OnChart . MoveAccountOp . MoveAccountRequest code' parent)
        ["deactivate", code'] -> because (OnChart . DeactivateAccountOp . DeactivateAccountRequest code')
        ["reactivate", code'] -> because (OnChart . ReactivateAccountOp . ReactivateAccountRequest code')
        ["subaccount", "add", account, sub, name] -> Just (OnChart (AddSubaccountOp (AddSubaccountRequest account sub name)))
        ["subaccount", "change", account, sub, new, name] ->
            because (OnChart . ChangeSubaccountOp . ChangeSubaccountRequest account sub new name)
        ["subaccount", "deactivate", account, sub] ->
            because (OnChart . DeactivateSubaccountOp . DeactivateSubaccountRequest account sub)
        ["subaccount", "reactivate", account, sub] ->
            because (OnChart . ReactivateSubaccountOp . ReactivateSubaccountRequest account sub)
        ["subaccount-requirement", account, "required"] ->
            because (OnChart . SetSubaccountRequirementOp . SetSubaccountRequirementRequest account True)
        ["subaccount-requirement", account, "optional"] ->
            because (OnChart . SetSubaccountRequirementOp . SetSubaccountRequirementRequest account False)
        _ -> Nothing


{- | @owl master office|counterparty|template@ の登録・変更・使用の停止と再開（FR-MST-001、004、005）。

* 拠点：@add|change OFF --name --address --opened-on [--postal]@、@set-primary OFF@、@close OFF --date [--successor OFF]@
* 取引先：@add|change CP --name [--kana] [--registration] [--terms] [--invoice-checked D] --role customer|supplier|other …@
* 仕訳辞書：@add|change TPL --name --desc [--term]… --line 科目[:補助]:dr|cr[:金額[:取引先]]…@、
  @apply TPL --date [--desc] [--amount 明細番号=金額]…@（下書きだけを作る。MS8）

@change@ は内容の全部を指定する。@add@ のほかは @--reason@ を要する。
-}
masterOperation :: [String] -> Maybe (FilePath, Operation)
masterOperation = \case
    "office" : args -> do
        (book, a) <-
            parsed
                []
                []
                ["--name", "--address", "--postal", "--opened-on", "--reason", "--date", "--successor"]
                args
        let
            because make = make <$> required "--reason" a
            office =
                OfficeRequest
                    <$> required "--name" a
                    <*> pure (text "--postal" a)
                    <*> required "--address" a
                    <*> day "--opened-on" a
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> OnMaster . RegisterOfficeOp . RegisterOfficeRequest <$> office
            ["change", key] -> office >>= \o -> because (OnMaster . ChangeOfficeOp . ChangeOfficeRequest key o)
            ["set-primary", key] -> because (OnMaster . SetPrimaryOfficeOp . SetPrimaryOfficeRequest key)
            ["close", key] ->
                day "--date" a
                    >>= \on -> because (OnMaster . CloseOfficeOp . CloseOfficeRequest key on (text "--successor" a))
            _ -> Nothing
    "counterparty" : args -> do
        (book, a) <-
            parsed
                []
                ["--role"]
                ["--name", "--kana", "--registration", "--terms", "--invoice-checked", "--reason"]
                args
        let
            because make = make <$> required "--reason" a
            role = (`lookup` [("customer", Customer), ("supplier", Supplier), ("other", Other)])
            party =
                CounterpartyRequest
                    <$> required "--name" a
                    <*> pure (text "--kana" a)
                    <*> pure (text "--registration" a)
                    <*> pure (text "--terms" a)
                    <*> optionalDay "--invoice-checked" a
                    <*> (traverse role (many "--role" a) >>= NE.nonEmpty)
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> OnMaster . RegisterCounterpartyOp . RegisterCounterpartyRequest <$> party
            ["change", key] -> party >>= \p -> because (OnMaster . ChangeCounterpartyOp . ChangeCounterpartyRequest key p)
            ["deactivate", key] -> because (OnMaster . DeactivateCounterpartyOp . DeactivateCounterpartyRequest key)
            ["reactivate", key] -> because (OnMaster . ReactivateCounterpartyOp . ReactivateCounterpartyRequest key)
            _ -> Nothing
    "template" : args -> do
        (book, a) <-
            parsed [] ["--term", "--line", "--amount"] ["--name", "--desc", "--date", "--reason"] args
        let
            because make = make <$> required "--reason" a
            template =
                JournalTemplateRequest
                    <$> required "--name" a
                    <*> pure (many "--term" a)
                    <*> required "--desc" a
                    <*> (traverse templateLineOf (many "--line" a) >>= NE.nonEmpty)
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> OnMaster . RegisterJournalTemplateOp . RegisterJournalTemplateRequest <$> template
            ["change", key] ->
                template >>= \t -> because (OnMaster . ChangeJournalTemplateOp . ChangeJournalTemplateRequest key t)
            ["deactivate", key] -> because (OnMaster . DeactivateJournalTemplateOp . DeactivateJournalTemplateRequest key)
            ["reactivate", key] -> because (OnMaster . ReactivateJournalTemplateOp . ReactivateJournalTemplateRequest key)
            ["apply", key] -> do
                on <- day "--date" a
                amounts <- traverse lineAmountOf (many "--amount" a)
                because
                    (OnMaster . ApplyJournalTemplateOp . ApplyJournalTemplateRequest key on (text "--desc" a) amounts)
            _ -> Nothing
    _ -> Nothing
