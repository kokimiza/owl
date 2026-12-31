{- | 起動の引数（設計書 11.2・11.7.1）。

* @owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]… [帳簿のフォルダ]@：画面を開く
* @owl check [--book DIR]@：正本を読み込み、照合の結果を示す（9.4.2・9.6）
* @owl unlock --force [--book DIR]@：中断で残った書込のロックを解除する（9.5.3）
* @owl backup DEST [--book DIR]@：バックアップ（9.14）
* @owl backup verify PATH@：バックアップの照合（鍵は要らない）
* @owl restore BACKUP DIR@：空のフォルダへの復元と検証

* @owl serve [--listen ADDR] [--dial ADDR]… [--book DIR]@：同期のプロセスとして、止めるまで動く（9.9.1）
* @owl peer invite [--listen ADDR] [--address ADDR] [--role owner|bookkeeper|viewer] [--book DIR]@：端末の招待（6.22.4）
* @owl peer join コード [--book DIR]@：招待コードで参加する（帳簿の複製があること）
* @owl peer list|show [端末] [--book DIR]@：構成員の表示
* @owl peer role 端末 役割 [--book DIR]@：役割の変更
* @owl peer revoke 端末 --reason 理由 [--book DIR]@：端末の失効と鍵の更新
* @owl sync start [同じ引数] | stop [--book DIR] | status [--book DIR]@：同期のプロセスの起動・停止・確認
* @owl sync conflicts [--book DIR]@：分岐の競合の確認（9.11.7）
* @owl sync resolve --keep 系列 --reason 理由 [--book DIR]@：残す系列を選んで競合を解決する
* @owl sync quarantine [--discard ID [--force]] [--book DIR]@：隔離中のデータの確認と破棄（9.11.6）
* @owl evidence fetch ID [--from 端末] [--dial ADDR]… [--disk DIR] [--book DIR]@：原本の明示的な取得（9.11.8）
* @owl explore TEXT [--limit N] [--book DIR]@：探索検索（近似。要件定義 8.31）。既定の件数は 10
* @owl trace ID [--up | --down] [--book DIR]@：由来と訂正の連鎖（設計書 6.13、FR-TRC-011）
* @owl graph ID [--depth N] [--limit N] [--up | --down] [--as-of DATE | --at TX] [--book DIR]@：会計グラフ（FR-GRP-*）
* @owl explain ID | balance ACCOUNT [--as-of DATE] | figure REPORT FIGURE-KEY [--book DIR]@：根拠付きの説明（FR-TRC-013・014・020）
* @owl export journal [--format csv|json] | report [REPORT] [--format csv|json|text] | trace [ID] [--format json] | all [--format json] | inspection [--format json|text] | hledger [--format hledger] | advisor [書類] [--format csv|json|text] [--out NEW_FILE] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP] [--book DIR]@：外部形式への出力（設計書 10.4・6.19.6・6.20.8、FR-EXP-*・FR-INS-005・FR-INT-001・FR-RUL-007）。inspection・hledger・advisor は科目・取引先で絞れない。advisor の書類は blue-return・income-expense・consumption-tax・corporate-statements・account-breakdown・business-overview（省略時は課税期間の属性から決める）。--out がなければ標準出力

通信の選択は値として返すだけで、hushway の起動は起動する側（@app/Main.hs@）が基盤層に任せる。
-}
module Interface.Cli
    ( Invocation (..)
    , Subject (..)
    , usualSubject
    , PasskeyResetInput (..)
    , OriginalAction (..)
    , RedactionAction (..)
    , PeerAction (..)
    , ActorAction (..)
    , SecretText (..)
    , Service (..)
    , serviceOptions
    , Launch (..)
    , NetworkChoice (..)
    , LaunchError (..)
    , Misuse (..)
    , Command (..)
    , TraceAction (..)
    , GraphFilter (..)
    , noFilter
    , ContractAction (..)
    , DeadlinesAction (..)
    , ExportKindInput (..)
    , ExportAction (..)
    , ExplainTarget (..)
    , HistoryAction (..)
    , SandboxAction (..)
    , AsOfInput (..)
    , parseCommand
    , parseInvocation
    , defaultExploreLimit
    , parseLaunch
    )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Interface.Cli.Actor
import Interface.Cli.Args (Args (positional, valued), bookOnly, parsed, parsedFilled)
import Interface.Cli.Command
import Interface.Cli.Contract
import Interface.Cli.Deadline
import Interface.Cli.Export
import Interface.Cli.History
import Interface.Cli.Invocation
import Interface.Cli.Launch
import Interface.Cli.Listing (listing)
import Interface.Cli.Operation
import Interface.Cli.Original
import Interface.Cli.Peer
import Interface.Cli.Sandbox
import Interface.Cli.Secret
import Interface.Cli.Trace

import Interface.Cli.Args qualified as Args


{- | 主体の指定と、コマンドを読む。主体は、帳簿に記録する操作にだけ指定できる
（記録しない操作で黙って捨てない。UX-012）。
-}
parseCommand :: [String] -> Either LaunchError (Subject, Invocation)
parseCommand args = do
    (subject, given, rest) <- split usualSubject [] args
    invocation <- parseInvocation rest
    case given of
        option : _ | not (recordsUnderSubject invocation) -> Left (UnusedOption option)
        _ -> Right (subject, invocation)
    where
        split subject given = \case
            option@"--approve" : rest
                | subjectApprove subject -> Left (DuplicateOption option)
                | otherwise -> split subject {subjectApprove = True} (option : given) rest
            option@"--actor" : rest -> case rest of
                _ | isJust (subjectActor subject) -> Left (DuplicateOption option)
                value : more
                    | not ("--" `isPrefixOf` value)
                    , any (not . isSpace) value ->
                        split subject {subjectActor = Just (T.pack value)} (option : given) more
                _ -> Left (MissingValue option)
            word : rest -> fmap (word :) <$> split subject given rest
            [] -> Right (subject, given, [])


-- | 利用者の操作として帳簿に記録するコマンドか。
recordsUnderSubject :: Invocation -> Bool
recordsUnderSubject = \case
    Operate _ _ -> True
    Contracts _ action -> case action of
        ListContractsAction -> False
        ShowContractAction _ -> False
        _ -> True
    Deadlines _ action -> case action of
        ListDeadlinesAction {} -> False
        _ -> True
    HistoryBook _ (LabelAttachAction _ _) -> True
    RedactBook _ (RedactValuesAction {}) -> True
    Originals _ _ action -> case action of
        SearchElectronic _ -> False
        ListStorage -> False
        _ -> True
    FetchEvidence {} -> True
    Peers _ action -> case action of
        JoinPeerAction _ -> False
        ListPeersAction -> False
        ShowPeerAction _ -> False
        _ -> True
    Actors _ action -> case action of
        SetupActorAction {} -> False
        JoinActorAction _ _ -> False
        ListInvitationsAction -> False
        ListActorsAction -> False
        ShowActorAction _ -> False
        _ -> True
    RotateKeysBook _ -> True
    ResolveSync {} -> True
    _ -> False


{- | 引数を読み、どのオプションも結果に効いていることを確かめる（UX-001・UX-012）。

オプションを読む部品は、似たコマンドの間で受け付ける名前の一覧を共有している。そのため、あるコマンドが使わない
オプション（例：@trace@ の @--depth@）も受け付けてしまい、入力した値が黙って消える。コマンドごとに一覧を
持ち直す代わりに、読み終えた後で、オプションを一つずつ外した・値を差し替えた引数を読み直し、
どれでも同じ結果になるオプションを「使われていない」として拒む。既定と同じ値（@--depth 10@）は、
値を差し替えると結果が変わるので拒まない。

オプションの後ろの語は、値のこともフラグの後の位置引数のこともある。どちらの読み方でも確かめ、どちらかで
使われていなければ拒む：値として（オプションと値を外す・値を差し替える）と、フラグとして（オプションだけを外す）。
二度指定して一方が使われていないなら、使われていないのではなく重複として示す。
-}
parseInvocation :: [String] -> Either LaunchError Invocation
parseInvocation args = do
    invocation <- parseArguments args
    case [option | (i, option) <- zip [0 ..] args, "--" `isPrefixOf` option, unused invocation i] of
        option : _
            | length (filter (== option) args) > 1 -> Left (DuplicateOption option)
            | otherwise -> Left (UnusedOption option)
        [] -> Right invocation
    where
        unused invocation i = any (all ((== Right invocation) . parseArguments)) (readings i)
        -- 読み方ごとの、オプションが効いていなければ同じ結果になるはずの引数
        readings :: Int -> [[[String]]]
        readings i = case splitAt i args of
            (before, option : value : after)
                | not ("--" `isPrefixOf` value) ->
                    [ [before <> after, before <> (option : unusedMarker : after)]
                    , [before <> (value : after)]
                    ]
            (before, _ : after) -> [[before <> after]]
            (before, []) -> [[before]]
        -- 値の差し替えに使う、利用者が入力しない値
        unusedMarker = "\0"


parseArguments :: [String] -> Either LaunchError Invocation
parseArguments = \case
    ["--help"] -> Right ShowHelp
    ["-h"] -> Right ShowHelp
    ["help"] -> Right ShowHelp
    args@(word : _)
        | Just reading <- listing args ->
            usage (readingCommand word) (uncurry ReadBook <$> reading)
    "compliance" : args@(sub : _)
        | sub /= "export" -> operate Compliance (complianceOperation args)
    "evidence" : "fetch" : args -> usage Evidence (fetchCommand args)
    "evidence" : args@("confirm-fields" : _) -> operate Evidence (documentFieldsOperation args)
    "evidence" : sub : rest | sub `elem` evidenceOperations -> operate Evidence (evidenceOperation (sub : rest))
    "evidence" : args -> original Evidence args
    "storage" : args -> original Storage args
    "compliance" : args -> original Compliance args
    "redact" : args
        | "--original" `elem` args -> original Redact args
        | otherwise -> usage Redact (uncurry RedactBook <$> redactionCommand args)
    "init" : rest -> usage Init do
        -- 名指しできるのは作る場所だけで、開く帳簿（@--book@）は指定できない
        (_, a) <-
            parsed
                []
                []
                ["--name", "--entity", "--fy-start", "--office-name", "--office-address", "--office-opened-on"]
                rest
        case positional a of
            [dir] | "--book" `notElem` map fst (valued a) -> Just (InitBook dir (valued a))
            _ -> Nothing
    "migrate" : rest -> usage Migrate do
        (book, a) <- parsed ["--dry-run"] [] ["--to"] rest
        guard (null (positional a) && Args.text "--to" a == Just "2")
        pure (MigrateBook book (Args.flag "--dry-run" a))
    "status" : rest -> usage Status do
        (book, a) <- parsed [] [] ["--period"] rest
        guard (null (positional a))
        pure (StatusBook book (Args.text "--period" a))
    "doctor" : rest -> usage Doctor (DoctorBook <$> bookOnly rest)
    "peer" : "recover" : "--choices" : rest -> usage Recover (flip RecoveryChoices Nothing <$> bookOnly rest)
    "peer" : "recover" : "--choose" : choice : rest -> usage Recover do
        guard (not (null choice))
        book <- bookOnly rest
        pure (RecoveryChoices book (Just (T.pack choice)))
    "peer" : "recover" : rest -> usage Recover do
        (book, a) <- parsed [] [] ["--reset-passkey", "--label"] rest
        guard (null (positional a))
        guard (isJust (Args.text "--reset-passkey" a) || isNothing (Args.text "--label" a))
        pure
            (RecoverBook book ((`PasskeyResetInput` Args.text "--label" a) <$> Args.text "--reset-passkey" a))
    "peer" : "rotate-keys" : rest -> usage RotateKeys (RotateKeysBook <$> bookOnly rest)
    "peer" : rest -> usage Peer (uncurry Peers <$> peerCommand rest)
    "actor" : rest -> usage Actor (uncurry Actors <$> actorCommand rest)
    "signin" : rest -> usage SignIn (uncurry SignInBook <$> signInCommand rest)
    "signout" : rest -> usage SignIn (SignOutBook <$> bookOnly rest)
    "whoami" : rest -> usage SignIn (WhoAmIBook <$> bookOnly rest)
    "check" : rest -> usage Check (CheckBook <$> bookOnly rest)
    "unlock" : rest -> usage Unlock do
        (book, a) <- parsed ["--force"] [] [] rest
        UnlockBook book <$ guard (null (positional a) && Args.flag "--force" a)
    ["backup", "verify", path] -> Right (VerifyBackup path)
    "backup" : rest -> usage Backup do
        (book, a) <- parsed [] [] [] rest
        case positional a of
            [to] -> Just (BackupBook book to)
            _ -> Nothing
    ["restore", from, to] -> Right (RestoreBook from to)
    "restore" : _ -> Left (CommandUsage Restore)
    "serve" : rest -> usage Serve (ServeBook <$> serviceCommand rest)
    "sync" : rest -> usage Sync (syncCommand rest)
    "explore" : rest -> usage Explore do
        (book, a) <- parsed [] [] ["--limit"] rest
        limit <- maybe (Just defaultExploreLimit) (readMaybe . T.unpack) (Args.text "--limit" a)
        case positional a of
            [sought] -> Just (ExploreBook book (T.pack sought) limit)
            _ -> Nothing
    "trace" : rest -> usage Trace (uncurry ExplainBook <$> traceCommand rest)
    "graph" : rest -> usage Graph (uncurry ExplainBook <$> graphCommand rest)
    "explain" : rest -> usage Explain (uncurry ExplainBook <$> explainCommand rest)
    -- 任意の識別子の詳細（UX-014）は、その記録の説明と同じ照会で示す
    "show" : rest -> usage ShowCommand do
        found@(_, ExplainAction (ExplainEntity _)) <- explainCommand rest
        Just (uncurry ExplainBook found)
    "log" : rest -> usage Log (uncurry HistoryBook <$> logCommand rest)
    "label" : rest -> usage Label (uncurry HistoryBook <$> labelCommand rest)
    "diff" : rest -> usage Diff (uncurry HistoryBook <$> diffCommand rest)
    "sandbox" : rest -> usage Sandbox (uncurry Sandboxes <$> sandboxCommand rest)
    "export" : rest -> usage Export (uncurry ExportBook <$> exportCommand rest)
    "contract" : rest -> usage Contract (uncurry Contracts <$> contractCommand rest)
    "deadlines" : rest -> usage DeadlinesCommand (uncurry Deadlines <$> deadlinesCommand rest)
    "close" : rest -> operate Close (closeOperation rest)
    "period" : rest -> operate Period (periodOperation rest)
    "asset" : rest -> operate AssetCommand (assetOperation rest)
    "report" : rest@(op : _) | op `elem` ["restate", "retro", "reclassify"] -> operate Report (amendReportOperation rest)
    "report" : rest -> operate Report (reportOperation rest)
    "clear" : rest -> operate Clear (clearOperation rest)
    "reconcile" : rest -> operate Reconcile (reconcileOperation rest)
    "taxpayer" : rest -> operate TaxpayerCommand (taxpayerOperation rest)
    "tax" : rest -> operate TaxCommand (taxOperation rest)
    "dim" : rest -> operate Dim (dimensionOperation rest)
    "dept" : rest -> operate Dept (departmentOperation rest)
    "recurring" : rest -> operate Recurring (recurringOperation rest)
    "reversal" : rest -> operate Reversal (reversalOperation rest)
    "event" : rest@(op : _) | op `elem` ["edit", "revise"] -> operate Event (factEditOperation rest)
    "event" : rest -> operate Event (eventOperation rest)
    "match" : rest -> operate Match (matchOperation rest)
    "journal" : rest -> operate Journal (journalOperation rest)
    "opening" : rest -> operate Opening (openingOperation rest)
    "post" : rest -> operate Post (postOperation rest)
    "reverse" : rest -> operate Reverse (reverseOperation rest)
    "decide" : rest@(op : _) | op `elem` ["new", "supersede"] -> operate Decide (decisionOperation rest)
    "decide" : rest -> operate Decide (decideOperation rest)
    "assess" : rest@(op : _) | op `elem` ["error", "materiality", "supersede"] -> operate Assess (assessmentOperation rest)
    "assess" : rest -> operate Assess (assessOperation rest)
    "policy" : rest -> operate PolicyCommand (policyOperation rest)
    "account" : rest -> operate AccountCommand (accountOperation rest)
    "master" : rest -> operate Master (masterOperation rest)
    "amend" : rest -> operate Amend (amendOperation rest)
    "book" : rest -> operate BookCommand (bookSettingOperation rest)
    "add" : rest -> operate Add (addOperation rest)
    "import" : rest -> operate Import (importOperation rest)
    args -> OpenTui <$> parseLaunch args
    where
        operate command = usage command . fmap (uncurry Operate)
        original command =
            usage command . fmap (\(book, disk, action) -> Originals book disk action) . originalCommand command
        -- 読むコマンドの構文が違うときに、使い方を示すコマンド
        readingCommand = \case
            "find" -> Find
            "review" -> Review
            "account" -> AccountCommand
            "master" -> Master
            "period" -> Period
            "taxpayer" -> TaxpayerCommand
            "tax" -> TaxCommand
            "policy" -> PolicyCommand
            "evidence" -> Evidence
            "import" -> Import
            "event" -> Event
            "close" -> Close
            "journal" -> Journal
            "reconcile" -> Reconcile
            "asset" -> AssetCommand
            "match" -> Match
            "report" -> Report
            "compliance" -> Compliance
            "storage" -> Storage
            "schedule" -> Schedule
            "dim" -> Dim
            "dept" -> Dept
            "recurring" -> Recurring
            "reversal" -> Reversal
            "forecast" -> Forecast
            _ -> Items


-- | 構文に合わなければ、そのコマンドの使い方を示す。
usage :: Command -> Maybe a -> Either LaunchError a
usage command = maybe (Left (CommandUsage command)) Right


-- | 同期のプロセスと、分岐の競合・隔離の操作（9.9.1・9.11）。
syncCommand :: [String] -> Maybe Invocation
syncCommand = \case
    "start" : rest -> StartSync <$> serviceCommand rest
    "stop" : rest -> StopSync <$> bookOnly rest
    "status" : rest -> ShowSync <$> bookOnly rest
    "conflicts" : rest -> SyncConflicts <$> bookOnly rest
    "resolve" : rest -> do
        (book, a) <- parsedFilled [] [] ["--keep", "--reason"] rest
        guard (null (positional a))
        ResolveSync book <$> Args.text "--keep" a <*> Args.required "--reason" a
    "quarantine" : rest -> do
        (book, a) <- parsedFilled ["--force"] [] ["--discard"] rest
        let
            discard = Args.text "--discard" a
        guard (null (positional a))
        guard (not (Args.flag "--force" a) || isJust discard)
        pure (SyncQuarantine book discard (Args.flag "--force" a))
    _ -> Nothing


fetchCommand :: [String] -> Maybe Invocation
fetchCommand args = do
    (book, a) <- parsedFilled [] ["--dial"] ["--disk", "--from"] args
    case positional a of
        [evidence]
            | not (null evidence) ->
                Just
                    ( FetchEvidence
                        book
                        (lookup "--disk" (valued a))
                        (T.pack evidence)
                        (Args.text "--from" a)
                        (Args.many "--dial" a)
                    )
        _ -> Nothing


-- | 探索検索の候補の件数の既定。
defaultExploreLimit :: Int
defaultExploreLimit = 10
