{- | 起動の引数（設計書 11.2・11.7.1）。

* @owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]… [帳簿のフォルダ]@：画面を開く
* @owl check [--book DIR]@：正本を読み込み、照合の結果を示す（9.4.2・9.6）
* @owl unlock --force [--book DIR]@：中断で残った書込のロックを解除する（9.5.3）
* @owl backup DEST [--book DIR] [--with-originals]@：バックアップ（9.14）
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

通信の選択は値として返すだけで、hushway の起動は起動する側（@app/Main.hs@）が基盤層に任せる。
-}
module Interface.Cli
    ( Invocation (..)
    , OriginalAction (..)
    , PeerAction (..)
    , SecretText (..)
    , Service (..)
    , serviceOptions
    , Launch (..)
    , NetworkChoice (..)
    , LaunchError (..)
    , Command (..)
    , parseInvocation
    , defaultExploreLimit
    , parseLaunch
    )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (isPrefixOf, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Membership (MemberRole (..))
import Query.EvidenceSearch (Search (..))

import Domain.Storage qualified as S


data Invocation
    = OpenTui Launch
    | Originals FilePath (Maybe FilePath) OriginalAction
    | InitBook FilePath [(String, String)]
    | MigrateBook FilePath Bool
    | RecoverBook FilePath
    | RotateKeysBook FilePath
    | CheckBook FilePath
    | UnlockBook FilePath
    | -- | 帳簿・書き先（この下に @.owlbak@ を作る）・原本を含めるか
      BackupBook FilePath FilePath Bool
    | VerifyBackup FilePath
    | -- | バックアップ・復元先
      RestoreBook FilePath FilePath
    | -- | 同期のプロセスの本体
      ServeBook Service
    | StartSync Service
    | StopSync FilePath
    | ShowSync FilePath
    | SyncConflicts FilePath
    | -- | 帳簿・残す系列の末端・解決の理由
      ResolveSync FilePath Text Text
    | -- | 帳簿・捨てる Quarantine の ID・Equivocation の証拠も捨てるか
      SyncQuarantine FilePath (Maybe Text) Bool
    | -- | 帳簿・保存先・証憑・取得先の端末・接続する相手
      FetchEvidence FilePath (Maybe FilePath) Text (Maybe Text) [Text]
    | -- | 帳簿・探す言葉・候補の件数の上限（範囲は探索検索のクエリが確かめる）
      ExploreBook FilePath Text Int
    | -- | 帳簿・端末の操作
      Peers FilePath PeerAction
    deriving stock (Eq, Show)


-- | 招待コード。中身を表示しない（設計書 11.5）。
newtype SecretText = SecretText {secretText :: Text}
    deriving stock Eq


instance Show SecretText where
    show _ = "<招待コード>"


data PeerAction
    = -- | 待ち受けるアドレス・コードに書くアドレス・役割
      InvitePeerAction (Maybe Text) (Maybe Text) MemberRole
    | JoinPeerAction SecretText
    | ListPeersAction
    | ShowPeerAction (Maybe Text)
    | ChangePeerRoleAction Text MemberRole
    | -- | 端末・失効の理由
      RevokePeerAction Text Text
    deriving stock (Eq, Show)


-- | 使い方を示すサブコマンド。
data Command
    = Check
    | Unlock
    | Backup
    | Restore
    | Init
    | Migrate
    | Recover
    | RotateKeys
    | Evidence
    | Storage
    | Compliance
    | Cache
    | Serve
    | Sync
    | Explore
    | Peer
    deriving stock (Bounded, Enum, Eq, Show)


data OriginalAction
    = AddElectronic FilePath Day Integer Text
    | SearchElectronic Search
    | VerifyElectronic (Maybe Text) (Maybe Text)
    | AddStorage S.ProviderType FilePath
    | ListStorage
    | RebuildIndex
    | ExportElectronic Day Day FilePath
    deriving stock (Eq, Show)


originalCommand :: Command -> [String] -> Either LaunchError Invocation
originalCommand cmd args = maybe (Left (CommandUsage cmd)) Right do
    (keys, make, rest) <- case (cmd, args) of
        (Evidence, "add" : file : options)
            | not ("--" `isPrefixOf` file) ->
                Just (["--disk", "--date", "--amount", "--counterparty", "--electronic"], add file, options)
        (Evidence, "search" : options) ->
            Just (["--date", "--from", "--to", "--amount", "--min", "--max", "--counterparty"], search, options)
        (Storage, "verify" : options) -> Just (["--disk", "--evidence", "--storage"], verify, options)
        (Storage, "add" : kind : dir : options) | not ("--" `isPrefixOf` dir) -> do
            storage <- lookup kind [("local", S.LocalFilesystem), ("external", S.ExternalDisk)]
            Just ([], const (Just (AddStorage storage dir)), options)
        (Storage, "list" : options) -> Just ([], const (Just ListStorage), options)
        (Compliance, "export" : options) -> Just (["--disk", "--from", "--to", "--out"], export, options)
        (Cache, "rebuild" : options) -> Just ([], const (Just RebuildIndex), options)
        _ -> Nothing
    options <- pairs ("--book" : keys) rest
    Originals (fromMaybe "." (lookup "--book" options)) (lookup "--disk" options) <$> make options
    where
        pairs _ [] = Just []
        pairs allowed (k : xs) = do
            guard (k `elem` allowed)
            (value, rest) <- case (k, xs) of
                ("--electronic", _) -> Just ("yes", xs)
                (_, v : vs) | not ("--" `isPrefixOf` v), not (null v) -> Just (v, vs)
                _ -> Nothing
            ((k, value) :) <$> pairs (filter (/= k) allowed) rest
        add file opts = do
            guard (isJust (lookup "--electronic" opts))
            name <- T.strip . T.pack <$> lookup "--counterparty" opts
            guard (not (T.null name))
            AddElectronic file
                <$> (lookup "--date" opts >>= readMaybe)
                <*> (lookup "--amount" opts >>= readMaybe)
                <*> pure name
        verify opts =
            Just (VerifyElectronic (T.pack <$> lookup "--evidence" opts) (T.pack <$> lookup "--storage" opts))
        export opts = do
            start <- lookup "--from" opts >>= readMaybe
            end <- lookup "--to" opts >>= readMaybe
            guard (start <= end)
            ExportElectronic start end <$> lookup "--out" opts
        search opts = do
            (start, end) <- bounds "--date" "--from" "--to" opts
            (low, high) <- bounds "--amount" "--min" "--max" opts
            pure (SearchElectronic (Search start end low high (T.pack <$> lookup "--counterparty" opts)))
        bounds
            :: (Ord a, Read a) => String -> String -> String -> [(String, String)] -> Maybe (Maybe a, Maybe a)
        bounds exact lower upper opts = do
            value <- traverse readMaybe (lookup exact opts)
            lo <- traverse readMaybe (lookup lower opts)
            hi <- traverse readMaybe (lookup upper opts)
            guard (all (\x -> all (x <=) hi) lo)
            case value of
                Nothing -> pure (lo, hi)
                Just _ -> (value, value) <$ guard (isNothing lo && isNothing hi)


-- | 同期のプロセスの帳簿・待ち受けるアドレス・接続する相手（まだ読んでいない文字列）。
data Service = Service {
    serviceBook :: FilePath
    , serviceListen :: Text
    , serviceDial :: [Text]
    }
    deriving stock (Eq, Show)


-- | 帳簿のほかの引数。起動するプロセスに渡す（'parseInvocation' で読み戻せる）。
serviceOptions :: Service -> [String]
serviceOptions service =
    ["--listen", T.unpack (serviceListen service)]
        <> concat [["--dial", T.unpack peer] | peer <- serviceDial service]


data Launch = Launch {
    launchBook :: FilePath
    , launchNetwork :: NetworkChoice
    }
    deriving stock (Eq, Show)


data NetworkChoice
    = NetworkOff
    | NetworkDemo
    | -- | 待ち受けるアドレスと、接続する相手のアドレス（まだ読んでいない文字列）
      NetworkLive Text [Text]
    deriving stock (Eq, Show)


data LaunchError
    = UnknownOption String
    | MissingValue String
    | ExtraArgument String
    | ConflictingOptions
    | BadAddress Text
    | -- | サブコマンドの引数が足りない・多すぎる・組み合わせられない
      CommandUsage Command
    deriving stock (Eq, Show)


parseInvocation :: [String] -> Either LaunchError Invocation
parseInvocation = \case
    "evidence" : "fetch" : args -> fetchCommand args
    "evidence" : args -> originalCommand Evidence args
    "storage" : args -> originalCommand Storage args
    "compliance" : args -> originalCommand Compliance args
    "cache" : args -> originalCommand Cache args
    "init" : dir : rest | not ("--" `isPrefixOf` dir) -> InitBook dir <$> initOptions rest
    "init" : _ -> Left (CommandUsage Init)
    "migrate" : "--to" : "2" : rest -> case partition (== "--dry-run") rest of
        (dry, flags) | length dry <= 1 -> flip MigrateBook (not (null dry)) <$> bookOnly Migrate flags
        _ -> Left (CommandUsage Migrate)
    "migrate" : _ -> Left (CommandUsage Migrate)
    "peer" : "recover" : rest -> RecoverBook <$> bookOnly Recover rest
    "peer" : "rotate-keys" : rest -> RotateKeysBook <$> bookOnly RotateKeys rest
    "peer" : rest -> peerCommand rest
    "check" : rest -> CheckBook <$> bookOnly Check rest
    "unlock" : rest -> case partition (== "--force") rest of
        ([_], others) -> UnlockBook <$> bookOnly Unlock others
        _ -> Left (CommandUsage Unlock)
    ["backup", "verify", path] -> Right (VerifyBackup path)
    "backup" : rest -> backup Nothing Nothing False rest
    ["restore", from, to] -> Right (RestoreBook from to)
    "restore" : _ -> Left (CommandUsage Restore)
    "serve" : rest -> ServeBook <$> service Serve rest
    "sync" : "start" : rest -> StartSync <$> service Sync rest
    "sync" : "stop" : rest -> StopSync <$> bookOnly Sync rest
    "sync" : "status" : rest -> ShowSync <$> bookOnly Sync rest
    "sync" : "conflicts" : rest -> SyncConflicts <$> bookOnly Sync rest
    "sync" : "resolve" : rest -> syncResolve rest
    "sync" : "quarantine" : rest -> syncQuarantine rest
    "sync" : _ -> Left (CommandUsage Sync)
    "explore" : rest -> explore Nothing Nothing Nothing rest
    args -> OpenTui <$> parseLaunch args
    where
        service command args = maybe (Left (CommandUsage command)) Right do
            options <- valued args
            let
                given name = [v | (k, v) <- options, k == name]
            guard (length (given "--book") <= 1 && length (given "--listen") <= 1)
            pure
                ( Service
                    (fromMaybe "." (lookup "--book" options))
                    (maybe defaultListen T.pack (lookup "--listen" options))
                    (map T.pack (given "--dial"))
                )
        valued = \case
            [] -> Just []
            option : value : rest
                | option `elem` ["--book", "--listen", "--dial"]
                , not ("--" `isPrefixOf` value) ->
                    ((option, value) :) <$> valued rest
            _ -> Nothing
        initOptions [] = Right []
        initOptions (option : value : rest)
            | option
                `elem` [ "--name"
                       , "--entity"
                       , "--fy-start"
                       , "--chart"
                       , "--policy"
                       , "--office-name"
                       , "--office-address"
                       , "--office-opened-on"
                       ]
            , not ("--" `isPrefixOf` value) = do
                more <- initOptions rest
                if option `elem` map fst more then Left (CommandUsage Init) else Right ((option, value) : more)
        initOptions _ = Left (CommandUsage Init)
        peerCommand args = maybe (Left (CommandUsage Peer)) Right do
            (positional, options) <- peerArgs args
            let
                book = fromMaybe "." (lookup "--book" options)
                roleOf word = lookup word [("owner", Owner), ("bookkeeper", Bookkeeper), ("viewer", Viewer)]
            case positional of
                ["invite"] -> do
                    guard (all (`elem` ["--book", "--listen", "--address", "--role"]) (map fst options))
                    role <- maybe (Just Bookkeeper) roleOf (lookup "--role" options)
                    pure
                        ( Peers
                            book
                            ( InvitePeerAction
                                (T.pack <$> lookup "--listen" options)
                                (T.pack <$> lookup "--address" options)
                                role
                            )
                        )
                ["join", code] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (JoinPeerAction (SecretText (T.pack code))))
                ["list"] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book ListPeersAction)
                ["show"] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (ShowPeerAction Nothing))
                ["show", peer] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (ShowPeerAction (Just (T.pack peer))))
                ["role", peer, word] -> do
                    guard (all (== "--book") (map fst options))
                    role <- roleOf word
                    pure (Peers book (ChangePeerRoleAction (T.pack peer) role))
                ["revoke", peer] -> do
                    guard (all (`elem` ["--book", "--reason"]) (map fst options))
                    reason <- lookup "--reason" options
                    guard (not (null reason))
                    pure (Peers book (RevokePeerAction (T.pack peer) (T.pack reason)))
                _ -> Nothing
        peerArgs = go [] []
            where
                go positional options = \case
                    [] -> Just (reverse positional, reverse options)
                    option : value : rest
                        | option `elem` ["--book", "--listen", "--address", "--role", "--reason"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst options ->
                            go positional ((option, value) : options) rest
                    value : rest
                        | not ("--" `isPrefixOf` value) -> go (value : positional) options rest
                    _ -> Nothing
        syncResolve args = maybe (Left (CommandUsage Sync)) Right do
            options <- valuedOptions ["--book", "--keep", "--reason"] args
            keep <- lookup "--keep" options
            reason <- lookup "--reason" options
            guard (any (not . isSpace) reason)
            pure (ResolveSync (fromMaybe "." (lookup "--book" options)) (T.pack keep) (T.pack reason))
        syncQuarantine args = maybe (Left (CommandUsage Sync)) Right do
            let
                (forces, rest) = partition (== "--force") args
            guard (length forces <= 1)
            options <- valuedOptions ["--book", "--discard"] rest
            guard (null forces || isJust (lookup "--discard" options))
            pure
                ( SyncQuarantine
                    (fromMaybe "." (lookup "--book" options))
                    (T.pack <$> lookup "--discard" options)
                    (not (null forces))
                )
        fetchCommand args = maybe (Left (CommandUsage Evidence)) Right do
            (evidence, options) <- case args of
                evidence : rest
                    | not ("--" `isPrefixOf` evidence)
                    , not (null evidence) ->
                        (evidence,) <$> fetchOptions rest
                _ -> Nothing
            pure
                ( FetchEvidence
                    (fromMaybe "." (lookup "--book" options))
                    (lookup "--disk" options)
                    (T.pack evidence)
                    (T.pack <$> lookup "--from" options)
                    [T.pack dial | (key, dial) <- options, key == "--dial"]
                )
        fetchOptions = go []
            where
                go acc = \case
                    [] -> Just (reverse acc)
                    option : value : rest
                        | option `elem` ["--book", "--disk", "--from", "--dial"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option == "--dial" || option `notElem` map fst acc ->
                            go ((option, value) : acc) rest
                    _ -> Nothing
        valuedOptions allowed = go []
            where
                go acc = \case
                    [] -> Just (reverse acc)
                    option : value : rest
                        | option `elem` allowed
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst acc ->
                            go ((option, value) : acc) rest
                    _ -> Nothing
        bookOnly command = \case
            [] -> Right "."
            ["--book", dir] -> Right dir
            _ -> Left (CommandUsage command)
        explore book text limit = \case
            [] -> case text of
                Just t -> Right (ExploreBook (fromMaybe "." book) t (fromMaybe defaultExploreLimit limit))
                Nothing -> Left (CommandUsage Explore)
            "--book" : dir : rest | Nothing <- book -> explore (Just dir) text limit rest
            "--limit" : n : rest | Nothing <- limit, Just l <- readMaybe n -> explore book text (Just l) rest
            t : rest | Nothing <- text, not ("--" `isPrefixOf` t) -> explore book (Just (T.pack t)) limit rest
            _ -> Left (CommandUsage Explore)
        backup book dest originals = \case
            [] -> case dest of
                Just d -> Right (BackupBook (fromMaybe "." book) d originals)
                Nothing -> Left (CommandUsage Backup)
            "--book" : dir : rest | Nothing <- book -> backup (Just dir) dest originals rest
            "--with-originals" : rest | not originals -> backup book dest True rest
            d : rest | Nothing <- dest, not ("--" `isPrefixOf` d) -> backup book (Just d) originals rest
            _ -> Left (CommandUsage Backup)


parseLaunch :: [String] -> Either LaunchError Launch
parseLaunch = go (Chosen Nothing False False Nothing [])
    where
        go chosen = \case
            [] -> finish chosen
            "--offline" : rest -> go chosen {offline = True} rest
            "--network-demo" : rest -> go chosen {demo = True} rest
            "--listen" : value : rest -> case listen chosen of
                Nothing -> go chosen {listen = Just (T.pack value)} rest
                Just _ -> Left ConflictingOptions
            "--dial" : value : rest -> go chosen {dial = dial chosen <> [T.pack value]} rest
            [option@"--listen"] -> Left (MissingValue option)
            [option@"--dial"] -> Left (MissingValue option)
            option : _ | "--" `isPrefixOf` option -> Left (UnknownOption option)
            dir : rest -> case book chosen of
                Nothing -> go chosen {book = Just dir} rest
                Just _ -> Left (ExtraArgument dir)
        finish chosen
            | offline chosen && demo chosen = Left ConflictingOptions
            | (offline chosen || demo chosen) && (isJust (listen chosen) || not (null (dial chosen))) =
                Left ConflictingOptions
            | otherwise = Right (Launch (fromMaybe "." (book chosen)) network)
            where
                network
                    | offline chosen = NetworkOff
                    | demo chosen = NetworkDemo
                    | otherwise = NetworkLive (fromMaybe defaultListen (listen chosen)) (dial chosen)


-- | 探索検索の候補の件数の既定。
defaultExploreLimit :: Int
defaultExploreLimit = 10


-- | 同じ LAN の端末から届くよう、すべてのアドレスで待ち受ける（設計書 9.10.1）。
defaultListen :: Text
defaultListen = "0.0.0.0:4433"


data Chosen = Chosen {
    book :: Maybe FilePath
    , offline :: Bool
    , demo :: Bool
    , listen :: Maybe Text
    , dial :: [Text]
    }
