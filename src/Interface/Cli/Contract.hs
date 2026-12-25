-- | 契約台帳のコマンドの構文（@owl contract@、設計書 6.26・6.34）。
module Interface.Cli.Contract
    ( ContractAction (..)
    , contractCommand
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Contract.Input (ContractContentInput (..))
import Domain.Contract (ContractKind (..), RenewalTerms (..), regularPayment)
import Domain.Shared.Money (functionalMoney)
import Interface.Cli.Apportionment (ApportionmentAction, apportionmentCommand)
import Interface.Cli.Args
import Interface.Cli.Loan (Attempt, LoanAction, loanCommand)


-- | 契約台帳の操作（設計書 6.26）。識別子はまだ解決していない文字列。
data ContractAction
    = ListContractsAction
    | ShowContractAction Text
    | AddContractAction ContractContentInput
    | -- | 契約・新しい内容・変更の理由
      ChangeContractAction Text ContractContentInput Text
    | -- | 契約・解約日・解約の理由
      TerminateContractAction Text Day Text
    | -- | 契約・証憑・紐付けの理由
      LinkContractEvidenceAction Text Text Text
    | -- | 契約・証憑・解除の理由
      UnlinkContractEvidenceAction Text Text Text
    | -- | 返済の条件の登録・変更・繰上返済（設計書 6.34）
      LoanTermsAction Attempt LoanAction
    | -- | 前払・前受の期間配分の登録・途中の終わり・取消（設計書 6.34.4）
      ApportionmentTermsAction Attempt ApportionmentAction
    deriving stock (Eq, Show)


contractCommand :: [String] -> Maybe (FilePath, ContractAction)
contractCommand args = case apportionment <|> loan of
    Just reading -> reading
    Nothing -> ledgerCommand args
    where
        apportionment = fmap (fmap (uncurry ApportionmentTermsAction)) <$> apportionmentCommand args
        loan = fmap (fmap (uncurry LoanTermsAction)) <$> loanCommand args


ledgerCommand :: [String] -> Maybe (FilePath, ContractAction)
ledgerCommand args = do
    (book, a) <- parsedFilled [] [] (["--on", "--reason"] <> contentOptions) args
    (book,) <$> case map T.pack (positional a) of
        ["list"] -> ListContractsAction <$ only [] a
        ["show", contract] -> ShowContractAction contract <$ only [] a
        ["add"] -> only contentOptions a *> (AddContractAction <$> contentOf a)
        ["change", contract] -> do
            only ("--reason" : contentOptions) a
            ChangeContractAction contract <$> contentOf a <*> required "--reason" a
        ["terminate", contract] -> do
            only ["--on", "--reason"] a
            TerminateContractAction contract <$> day "--on" a <*> required "--reason" a
        ["link-evidence", contract, evidence] ->
            only ["--reason"] a *> (LinkContractEvidenceAction contract evidence <$> required "--reason" a)
        ["unlink-evidence", contract, evidence] ->
            only ["--reason"] a *> (UnlinkContractEvidenceAction contract evidence <$> required "--reason" a)
        _ -> Nothing


contentOptions :: [String]
contentOptions =
    [ "--title"
    , "--kind"
    , "--counterparty"
    , "--from"
    , "--to"
    , "--renewal"
    , "--renewal-months"
    , "--notice-days"
    , "--amount"
    , "--cycle-months"
    , "--first-payment"
    , "--note"
    ]


contentOf :: Args -> Maybe ContractContentInput
contentOf a = do
    title <- required "--title" a
    kind <- maybe (Just OtherContract) (`lookup` kindWords) (text "--kind" a)
    from <- day "--from" a
    to <- optionalDay "--to" a
    renewal <- case text "--renewal" a of
        Nothing -> Just NoRenewal
        Just "none" -> Just NoRenewal
        Just "manual" -> Just ManualRenewal
        Just "auto" -> AutoRenewal <$> number "--renewal-months" a
        Just _ -> Nothing
    noticeDays <- maybe (Just 0) readMaybe (lookup "--notice-days" (valued a))
    amount <- traverse readMaybe (lookup "--amount" (valued a))
    months <- traverse readMaybe (lookup "--cycle-months" (valued a))
    first <- optionalDay "--first-payment" a
    -- 周期と初回は、支払いの条件。金額がなければ条件にならないので受け付けない
    guard (not (isNothing amount) || (isNothing months && isNothing first))
    pure
        ContractContentInput {
            cciTitle = title
            , cciKind = kind
            , cciCounterparty = text "--counterparty" a
            , cciStartsOn = from
            , cciEndsOn = to
            , cciRenewal = renewal
            , cciNoticeDays = noticeDays
            , cciPayment = (\value -> regularPayment from (functionalMoney value) months first) <$> amount
            , cciNote = text "--note" a
            }


kindWords :: [(Text, ContractKind)]
kindWords =
    [ ("lease", LeaseContract)
    , ("subscription", SubscriptionContract)
    , ("insurance", InsuranceContract)
    , ("loan", LoanContract)
    , ("service", ServiceContract)
    , ("other", OtherContract)
    ]
