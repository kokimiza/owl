-- | 証憑の原本と保存先のコマンドの構文（@owl evidence@・@owl storage@・@owl compliance export@・@owl redact --original@・@owl cache@、設計書 9.12・6.20）。
module Interface.Cli.Original
    ( OriginalAction (..)
    , originalCommand
    )
where

import Control.Monad (guard)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Evidence (DocumentKind, documentKindFromCode)
import Interface.Cli.Args
import Interface.Cli.Command (Command (..))
import Query.EvidenceSearch (Search (..))

import Domain.Storage qualified as S


data OriginalAction
    = AddElectronic FilePath DocumentKind Day Integer Text
    | SearchElectronic Search
    | VerifyElectronic (Maybe Text) (Maybe Text)
    | AddStorage S.ProviderType FilePath
    | -- | NAS（NFS か・サーバー・共有名・マウント先）
      AddNas Bool Text Text FilePath
    | -- | S3 互換（エンドポイント・リージョン・バケット・prefix）
      AddS3 Text Text Text Text
    | -- | 原本を保存先へ暗号化して置く（証憑・保存先）
      PutStorage (Maybe Text) (Maybe Text)
    | -- | 保存先を走査する（保存先・明示的な再走査か）
      ScanStorageAction (Maybe Text) Bool
    | -- | 原本の例外的な削除（証憑・理由・確認済みか）
      RedactOriginalAction Text Text Bool
    | ListStorage
    | RebuildIndex
    | ExportElectronic Day Day FilePath
    deriving stock (Eq, Show)


-- | 帳簿・原本の保存先のフォルダ・操作。
originalCommand :: Command -> [String] -> Maybe (FilePath, Maybe FilePath, OriginalAction)
originalCommand command args = case (command, args) of
    (Evidence, "add" : rest) ->
        form
            ["--electronic"]
            ["--disk", "--date", "--amount", "--counterparty", "--kind"]
            rest
            addElectronic
    (Evidence, "search" : rest) ->
        form [] ["--date", "--from", "--to", "--amount", "--min", "--max", "--counterparty"] rest search
    (Storage, "verify" : rest) -> form [] ["--disk", "--evidence", "--storage"] rest \a ->
        VerifyElectronic (text "--evidence" a) (text "--storage" a) <$ noWords a
    (Storage, "add" : "nas" : rest) -> form [] ["--server", "--share", "--protocol"] rest addNas
    (Storage, "add" : "s3" : rest) -> form [] ["--endpoint", "--bucket", "--region", "--prefix"] rest addS3
    (Storage, "add" : kind : rest) -> do
        storage <- lookup kind [("local", S.LocalFilesystem), ("external", S.ExternalDisk)]
        form [] [] rest (fmap (AddStorage storage) . oneWord)
    (Storage, "put" : rest) -> form [] ["--disk", "--evidence", "--storage"] rest \a ->
        PutStorage (text "--evidence" a) (text "--storage" a) <$ noWords a
    (Storage, "scan" : rest) -> form ["--force"] ["--disk", "--storage"] rest \a ->
        ScanStorageAction (text "--storage" a) (flag "--force" a) <$ noWords a
    (Storage, "list" : rest) -> form [] [] rest ((ListStorage <$) . noWords)
    (Compliance, "export" : rest) -> form [] ["--disk", "--from", "--to", "--out"] rest export
    (Redact, rest) -> form ["--original", "--yes"] ["--disk", "--reason"] rest redact
    (Cache, "rebuild" : rest) -> form [] [] rest ((RebuildIndex <$) . noWords)
    _ -> Nothing
    where
        form known options rest action = do
            (book, a) <- parsedFilled known [] options rest
            (book,lookup "--disk" (valued a),) <$> action a


-- | 位置引数がないこと。
noWords :: Args -> Maybe ()
noWords a = guard (null (positional a))


-- | ただ一つの位置引数。
oneWord :: Args -> Maybe String
oneWord a = case positional a of
    [word] -> Just word
    _ -> Nothing


addElectronic :: Args -> Maybe OriginalAction
addElectronic a = do
    guard (flag "--electronic" a)
    AddElectronic
        <$> oneWord a
        <*> documentKindFromCode (fromMaybe "other:electronic" (text "--kind" a))
        <*> day "--date" a
        <*> number "--amount" a
        <*> (T.strip <$> required "--counterparty" a)


redact :: Args -> Maybe OriginalAction
redact a = do
    guard (flag "--original" a)
    evidence <- oneWord a
    reason <- text "--reason" a
    pure (RedactOriginalAction (T.pack evidence) reason (flag "--yes" a))


addNas :: Args -> Maybe OriginalAction
addNas a =
    AddNas
        <$> maybe (Just False) (`lookup` [("smb", False), ("nfs", True)]) (text "--protocol" a)
        <*> text "--server" a
        <*> text "--share" a
        <*> oneWord a


addS3 :: Args -> Maybe OriginalAction
addS3 a = do
    noWords a
    endpoint <- text "--endpoint" a
    bucket <- text "--bucket" a
    pure
        ( AddS3
            endpoint
            (fromMaybe "us-east-1" (text "--region" a))
            bucket
            (fromMaybe mempty (text "--prefix" a))
        )


export :: Args -> Maybe OriginalAction
export a = do
    noWords a
    dayRange "--from" "--to" a >>= \case
        (Just start, Just end) -> ExportElectronic start end <$> lookup "--out" (valued a)
        _ -> Nothing


search :: Args -> Maybe OriginalAction
search a = do
    noWords a
    (start, end) <- bounds "--date" "--from" "--to"
    (low, high) <- bounds "--amount" "--min" "--max"
    pure (SearchElectronic (Search start end low high (text "--counterparty" a)))
    where
        -- ちょうどの値か、上下の限り。両方は受け付けない
        bounds :: (Ord a, Read a) => String -> String -> String -> Maybe (Maybe a, Maybe a)
        bounds exact lower upper = do
            value <- given exact
            lo <- given lower
            hi <- given upper
            guard (all (\x -> all (x <=) hi) lo)
            case value of
                Nothing -> pure (lo, hi)
                Just _ -> (value, value) <$ guard (isNothing lo && isNothing hi)
        given :: Read a => String -> Maybe (Maybe a)
        given name = traverse readMaybe (lookup name (valued a))
