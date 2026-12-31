{-# LANGUAGE TemplateHaskell #-}

{- | 文言：入力欄・ユースケース・保存の失敗。何が起きたか・帳簿が変わっていないこと・どう直すかを示す。
文言の正本は @messages/failure/@ の JSON 定義（キーは構成子名）。

規則の名前（構成子）は言語によらずそのまま示す（照会や問い合わせで同じ名前を使えるように）。
-}
module Interface.Catalog.Failure
    ( FailureMessage (..)
    , failureText
    , Explanation (..)
    , explanationLines
    , ruleExplanation
    , namedAccount
    , FailureLabels (..)
    , nameSeparator
    , listSeparator
    , detailIndent
    , wrapperSuffix
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Ledger.JournalEntry (EntryId)
import Domain.Management.Tags (DepartmentId)
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 失敗の説明（11.5, UX-012）：コード・何が起きたか（どの情報か）・なぜ・どう直すか。
data Explanation = Explanation {
    explanationCode :: Text
    , explanationWhat :: Text
    , explanationWhy :: Text
    , explanationFix :: Text
    }
    deriving stock (Eq, Ord, Show)


-- | 失敗の説明で記録を示す表示（科目はコードと名前、記録は帳簿の中で一意な短縮 ID）。
data FailureLabels = FailureLabels {
    accountLabel :: AccountId -> Text
    , subaccountLabel :: SubaccountId -> Text
    , entryLabel :: EntryId -> Text
    , departmentLabel :: DepartmentId -> Text
    }


data FailureMessage
    = RequestUnreadable
    | BookRefused
    | CorrectAndRetry
    | TransactionNotApplied Text
    | NothingToRecordMessage
    | DivergedMessage
    | MergeFirst
    | LockedMessage
    | StaleMessage
    | ReopenToSeeLatest
    | AlreadyStoredMessage
    | -- | 大きさ・上限（MB。端数は切り上げ・切り捨て）
      TooLargeRecord Int Int
    | SplitRecord
    | UnlockHint
    | CorruptFile Text
    | NewerFormat Text Int
    | IdentityMissing Text
    | BookAlreadyThere Text
    | ChooseAnotherFolder
    | TwoContents Text
    | IntegrityFailed Text
    | RestoreFromBackup
    | NotOneHistory Text
    | CannotReplay Text
    | WriteFailed Text
    | CheckFolder
    | KeyStoreUnavailableMessage
    | KeyStoreHint
    | LegacyActorChangeMessage
    | RecordKeyMissing Text
    | KeyMissing Text
    | KeyMissingHint
    | WhyLabel
    | FixLabel
    | RuleWhy Text Text
    | RuleFix
    | UnapprovedMessage
    | PasskeyTimedOutMessage
    | PasskeyDeclinedMessage
    | PasskeyUnsupportedMessage
    | PasskeyConnectionMessage
    | PasskeyRejectedMessage
    | PasskeyDisplayMessage
    | PasskeyCancelledMessage
    | NoApproverMessage
    | DraftChangedMessage
    deriving stock (Eq, Show)


failureText :: Language -> FailureMessage -> Text
failureText lang = \case
    RequestUnreadable -> requestUnreadable loc
    BookRefused -> bookRefused loc
    CorrectAndRetry -> correctAndRetry loc
    TransactionNotApplied name -> transactionNotApplied loc name
    NothingToRecordMessage -> nothingToRecordMessage loc
    DivergedMessage -> divergedMessage loc
    MergeFirst -> mergeFirst loc
    LockedMessage -> lockedMessage loc
    StaleMessage -> staleMessage loc
    ReopenToSeeLatest -> reopenToSeeLatest loc
    AlreadyStoredMessage -> alreadyStoredMessage loc
    TooLargeRecord size limit -> tooLargeRecord loc limit size
    SplitRecord -> splitRecord loc
    UnlockHint -> unlockHint loc
    CorruptFile path -> corruptFile loc path
    NewerFormat path n -> newerFormat loc path n
    IdentityMissing path -> identityMissing loc path
    BookAlreadyThere path -> bookAlreadyThere loc path
    ChooseAnotherFolder -> chooseAnotherFolder loc
    TwoContents tx -> twoContents loc tx
    IntegrityFailed names -> integrityFailed loc names
    RestoreFromBackup -> restoreFromBackup loc
    NotOneHistory names -> notOneHistory loc names
    CannotReplay name -> cannotReplay loc name
    WriteFailed reason -> writeFailed loc reason
    CheckFolder -> checkFolder loc
    KeyStoreUnavailableMessage -> keyStoreUnavailableMessage loc
    KeyStoreHint -> keyStoreHint loc
    LegacyActorChangeMessage -> legacyActorChange loc
    RecordKeyMissing name -> recordKeyMissing loc name
    KeyMissing path -> keyMissing loc path
    KeyMissingHint -> keyMissingHint loc
    WhyLabel -> whyLabel loc
    FixLabel -> fixLabel loc
    -- 生成した関数のパラメータは名前の順（basis・name）
    RuleWhy name basis -> ruleWhy loc basis name
    RuleFix -> ruleFix loc
    UnapprovedMessage -> unapprovedMessage loc
    PasskeyTimedOutMessage -> passkeyTimedOutMessage loc
    PasskeyDeclinedMessage -> passkeyDeclinedMessage loc
    PasskeyUnsupportedMessage -> passkeyUnsupportedMessage loc
    PasskeyConnectionMessage -> passkeyConnectionMessage loc
    PasskeyRejectedMessage -> passkeyRejectedMessage loc
    PasskeyDisplayMessage -> passkeyDisplayMessage loc
    PasskeyCancelledMessage -> passkeyCancelledMessage loc
    NoApproverMessage -> noApproverMessage loc
    DraftChangedMessage -> draftChangedMessage loc
    where
        loc = localeOf lang


-- | 説明の行：1 行目にコードと何が起きたか、続けて理由と直し方。
explanationLines :: Language -> Explanation -> [Text]
explanationLines lang (Explanation code what why fix) =
    [ "[" <> code <> "] " <> what
    , detailIndent <> failureText lang WhyLabel <> why
    , detailIndent <> failureText lang FixLabel <> fix
    ]


{- | 説明の文言を個別に持たない規則の説明：付録 D のコードと、対応する不変条件・要件を示す。
@name@ は包む構成子からの経路（@BookAssetError / AssetUnknown@）。付録 D にない規則は 'Nothing'。
-}
ruleExplanation :: Language -> Text -> Maybe Explanation
ruleExplanation lang name = do
    (code, basis) <- findRuleCode rule
    pure (Explanation code name (failureText lang (RuleWhy rule basis)) (failureText lang RuleFix))
    where
        rule = snd (T.breakOnEnd nameSeparator name)


-- | 科目のコードと名前。
namedAccount :: Text -> Text -> Text
namedAccount code name = code <> " " <> name


-- | 包む規則の名前と中身の名前の区切り。
nameSeparator :: Text
nameSeparator = " / "


listSeparator :: Text
listSeparator = ", "


-- | 詳細の行の字下げ。
detailIndent :: Text
detailIndent = "  "


-- | 中身の規則を包む構成子の名前の末尾（@…Error@）。
wrapperSuffix :: String
wrapperSuffix = "Error"
