{- | プレゼンター：入力欄・ユースケース・保存の失敗。帳簿が変わっていないことと、
失敗ごとにコード・何が起きたか・なぜ・どう直すかを示す（11.5, UX-012）。

科目はコードと名前、記録は短縮 ID で示し、摘要・取引先名・証憑の内容は出さない（NFR-SEC-007）。
個別の文言がない規則は、付録 D のコードと対応する不変条件・要件を示す（付録 D にない規則は名前だけ）。同じ説明は一度だけ示す。
-}
module Interface.Presenter.Failure
    ( presentFieldErrors
    , presentFailure
    , FailureLabels
    , labelsFor
    , plainLabels
    , errorName
    , passkeyReason
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data, gmapQ, showConstr, toConstr)
import Data.List (isSuffixOf)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Command.Error (AppError (..))
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookError (..), BookState, bookChart, bookLedger, bookManagement)
import Domain.Management (departmentCode, departmentContent, departmentName, findDepartment)
import Domain.Sandbox (SandboxError (..))
import Domain.Shared.Id (displayId)
import Domain.TaxReturn (taxReturnInputOf)
import Infrastructure.OpenBook
    ( ApprovalFailure (..)
    , Failure (..)
    , PasskeyFailure
    , PasskeyProblem (..)
    , StoreError (..)
    , StoreReason (..)
    , passkeyProblem
    )
import Interface.Catalog.Cli.Sandbox
    ( SandboxText (BlankName, CanonicalOnly, Missing, MissingFix, NotIssuable, NotNext)
    , sandboxText
    )
import Interface.Catalog.Failure
import Interface.Catalog.Failure.Classification (classificationExplanation, requirementExplanation)
import Interface.Catalog.Failure.Contract (contractExplanation)
import Interface.Catalog.Failure.Decision (decisionExplanation)
import Interface.Catalog.Failure.Journal (journalExplanation)
import Interface.Catalog.Failure.Management (managementExplanation)
import Interface.Catalog.Failure.Master (masterExplanation)
import Interface.Catalog.Failure.Reason (storeReasonText)
import Interface.Catalog.Failure.Request (requestExplanation)
import Interface.Catalog.Failure.Rule (codeOfRule)
import Interface.Catalog.Failure.Tax
    ( filedPeriodExplanation
    , returnExplanation
    , taxExplanation
    , unknownConditionExplanation
    )
import Interface.Catalog.Form (fieldErrorText)
import Interface.Catalog.Language (Language)
import Interface.Controller.Form (FieldError (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Preservation qualified as Preservation
import Domain.Taxpayer qualified as Taxpayer


-- | 読めない欄ごとに、欄の名前（@label@ が画面の言語で引く）と受け付ける入力を示す。
presentFieldErrors :: Language -> (f -> Text) -> [FieldError f] -> Notice
presentFieldErrors lang label = Notice Failed . map (\(FieldError key problem) -> fieldErrorText lang (label key) problem)


-- | 帳簿の科目表と仕訳から、説明に使う表示を作る。
labelsFor :: BookState -> FailureLabels
labelsFor state =
    FailureLabels {
        accountLabel = \a -> maybe (displayId a) named (Account.findAccount a chart)
        , subaccountLabel = \s ->
            case [ sub
                 | account <- Account.findAllAccounts chart
                 , Just sub <- [Account.findSubaccount (Account.accountId account) s chart]
                 ] of
                sub : _ -> namedAccount (Account.subaccountCode sub) (Account.subaccountName sub)
                [] -> displayId s
        , entryLabel = displayEntryIn (bookLedger state)
        , departmentLabel = \i ->
            maybe
                (displayId i)
                ((namedAccount <$> departmentCode <*> departmentName) . departmentContent)
                (findDepartment i (bookManagement state))
        }
    where
        chart = bookChart state
        named account = namedAccount (Account.code account) (Account.name account)


-- | 帳簿を開けていないときの表示（短縮 ID だけ）。
plainLabels :: FailureLabels
plainLabels = FailureLabels displayId displayId displayId displayId


presentFailure :: Language -> FailureLabels -> Failure -> Notice
presentFailure lang labels =
    Notice Failed . \case
        Refused e -> refused e
        NotSaved e -> notSaved e
        Diverged -> [say DivergedMessage, say MergeFirst]
        SandboxRefused e -> [sandboxRefusal lang e]
        Unapproved NoApprover -> [say NoApproverMessage]
        Unapproved DraftChanged -> [say DraftChangedMessage]
        Unapproved (PresenceFailed e) -> [say UnapprovedMessage, say (passkeyReason e)]
    where
        say = failureText lang
        refused = \case
            InvalidRequest es -> say RequestUnreadable : explained (map (Right . requestExplanation lang) es)
            Rejected es -> (say BookRefused : explained (map bookExplanation es)) <> [say CorrectAndRetry]
            TransactionRejected e ->
                maybe
                    [say (TransactionNotApplied (errorName e))]
                    (explanationLines lang)
                    (ruleExplanation lang (errorName e))
            NothingToRecord -> [say NothingToRecordMessage]
        explained = concatMap (either (pure . (detailIndent <>)) (explanationLines lang)) . nubOrd
        -- 説明の文言がある規則は説明を、ない規則は名前を返す
        bookExplanation = \case
            BookJournalError e -> Right (journal e)
            BookDecisionError (Decision.DecisionPostingError e) -> Right (journal e)
            other ->
                maybe
                    (Left (errorName other))
                    Right
                    (contextExplanation other <|> ruleExplanation lang (errorName other))
        contextExplanation = \case
            BookContractError e -> contractExplanation lang ruleName ruleName ruleName ruleName ruleName e
            BookDecisionError e -> decisionExplanation lang labels (ruleName e) e
            BookManagementError e ->
                managementExplanation lang labels (ruleName e) e
                    <|> classificationExplanation lang labels (ruleName e) e
            BookAccountError e -> requirementExplanation lang labels (ruleName e) e
            BookTaxError e -> taxExplanation lang (ruleName e) e
            BookTaxReturnError e -> returnExplanation lang displayId (ruleName e) e
            e@(ReopensFiledPeriod returns) ->
                filedPeriodExplanation lang (ruleName e) (map taxReturnInputOf (NE.toList returns))
            BookTaxpayerError e@(Taxpayer.UnknownCondition c) -> unknownConditionExplanation lang (ruleName e) c
            BookPreservationError e@(Preservation.UnknownCondition c) -> unknownConditionExplanation lang (ruleName e) c
            other -> masterExplanation lang labels (ruleName other) other
        journal = journalExplanation lang labels
        -- 上限を超えたことが伝わるよう、大きさは切り上げる
        megabytes bytes = (bytes + 1024 * 1024 - 1) `div` (1024 * 1024)
        notSaved = \case
            Locked _ _ -> [say LockedMessage, say UnlockHint]
            Stale _ _ -> [say StaleMessage, say ReopenToSeeLatest]
            AlreadyStored _ -> [say AlreadyStoredMessage]
            TooLargeToSync size limit -> [say (TooLargeRecord (megabytes size) (megabytes limit)), say SplitRecord]
            Unreadable path _ -> [say (CorruptFile (T.pack path)), say RestoreFromBackup]
            LegacyActorChange -> [say LegacyActorChangeMessage]
            RecordKeysAbsent names -> map (say . RecordKeyMissing) names <> [say KeyMissingHint]
            KeyAbsent path -> [say (KeyMissing (T.pack path)), say KeyMissingHint]
            UnsupportedFormat path n -> [say (NewerFormat (T.pack path) n)]
            MissingIdentity path -> [say (IdentityMissing (T.pack path)), say RestoreFromBackup]
            BookExists path -> [say (BookAlreadyThere (T.pack path)), say ChooseAnotherFolder]
            Equivocation tx -> [say (TwoContents (displayId tx)), say RestoreFromBackup]
            Unhealthy problems ->
                [ say (IntegrityFailed (T.intercalate listSeparator (map errorName problems)))
                , say RestoreFromBackup
                ]
            SandboxMissing i -> [sandboxText lang (Missing (displayId i)), sandboxText lang MissingFix]
            StoreLineage es -> [say (NotOneHistory (T.intercalate listSeparator (map errorName es)))]
            StoreReplay e -> [say (CannotReplay (errorName e))]
            StoreFailed KeyStoreUnavailableReason ->
                [say KeyStoreUnavailableMessage, say KeyStoreHint]
            -- 読めなかった（書込の失敗ではない）ので、フォルダの権限と空き容量の案内は出さない
            StoreFailed ChangedWhileReading -> [storeReasonText lang ChangedWhileReading]
            StoreFailed reason -> [say (WriteFailed (storeReasonText lang reason)), say CheckFolder]


-- | 仮想帳簿ではできないことと、その規則のコード（MG17）。
sandboxRefusal :: Language -> SandboxError -> Text
sandboxRefusal lang e =
    sandboxText lang $
        ($ codeOfRule e) case e of
            SandboxNotIssuable -> NotIssuable
            SandboxCanonicalOnly -> CanonicalOnly
            SandboxTxNotNext -> NotNext
            BlankSandboxName -> BlankName


-- | 本人確認ができなかった理由（FR-ACT-006：中断・拒否・時間切れ・通信の失敗を区別する）。
passkeyReason :: PasskeyFailure -> FailureMessage
passkeyReason failure = case passkeyProblem failure of
    PasskeyTimedOut -> PasskeyTimedOutMessage
    PasskeyDeclined -> PasskeyDeclinedMessage
    PasskeyUnsupported -> PasskeyUnsupportedMessage
    PasskeyConnectionLost -> PasskeyConnectionMessage
    PasskeyRejected -> PasskeyRejectedMessage
    PasskeyNotShown -> PasskeyDisplayMessage
    PasskeyCancelledHere -> PasskeyCancelledMessage


{- | 規則の名前（構成子）だけを示す。包む構成子（@…Error@）は中身の名前まで辿る。
値（識別子・金額・摘要）は出さない（NFR-SEC-007）。詳しい値は、識別子で記録を照会して確かめる。
-}
errorName :: Data a => a -> Text
errorName = T.intercalate nameSeparator . namePath


-- | 包む構成子を除いた、拒否した規則の名前。
ruleName :: Data a => a -> Text
ruleName = maybe T.empty NE.last . NE.nonEmpty . namePath


namePath :: Data d => d -> [Text]
namePath x =
    T.pack name : case gmapQ namePath x of
        [inner] | wrapperSuffix `isSuffixOf` name -> inner
        _ -> []
    where
        name = showConstr (toConstr x)
