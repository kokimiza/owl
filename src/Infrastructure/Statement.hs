{- | 外部明細のファイルの取込（FR-IMP-001〜006）の外殻：ファイルを読み、取込プロファイルの文字コードと
区切り文字で行に分けて、取込のユースケースに渡す。判断（列の対応・正規化・重複）はドメインが行う。

ponytail: 明細のファイルは証憑のメタデータとして登録するだけで、原本は保存先へ複製しない
（原本の保存が要るなら owl evidence add で先に取り込む）。
-}
module Infrastructure.Statement
    ( StatementError (..)
    , importStatementFile
    )
where

import Control.Exception (IOException, try)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Data.ByteString (ByteString)
import Data.Char (ord)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import System.FilePath (takeFileName)

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Csv qualified as Csv
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding qualified as Encoding
import Steady.Utf8 qualified as Utf8

import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Port.Ingestion.ImportStatement
import Application.Port.Resolve.Input (EvidenceFileRequest (..))
import Application.Port.Resolve.Reference (resolveProfile)
import Domain.Book (bookIngestion)
import Domain.Evidence (AcquisitionMethod (ManualImport), DocumentKind (BankStatement), hashContent)
import Domain.Ingestion (Encoding (..), ProfileInput (..), RawRow (..), findProfile)
import Domain.Shared.Digest (digestHex)
import Infrastructure.OpenBook.Session (Failure, OpenBook (..), runUseCase)


data StatementError
    = -- | ファイルを読めない・文字コードが合わない・区切りが壊れている（帳簿は変えていない）
      StatementUnreadable FilePath
    | StatementRefused Failure
    deriving stock (Eq, Show)


importStatementFile
    :: OpenBook
    -> FilePath
    -> Text
    -- ^ 取込プロファイル（@名前@ または @名前\@版@）
    -> Text
    -- ^ 口座の科目コード
    -> Maybe (Day, Day)
    -> IO (Either StatementError (OpenBook, ImportStatementResponse))
importStatementFile b file profileName account coverage = runExceptT do
    bytes <- unreadable (try (BS.readFile file))
    contents <- unreadable (decodeAs encoding bytes)
    rows <- either (const (throwError (StatementUnreadable file))) pure (splitRows contents)
    let
        (headers, body) = splitAt headerRows rows
        request =
            ImportStatementRequest {
                isFile =
                    EvidenceFileRequest {
                        efHash = digestHex (hashContent bytes)
                        , efSize = fromIntegral (BS.length bytes)
                        , efMediaType = "text/csv"
                        , efOriginalName = T.pack (takeFileName file)
                        , efKind = BankStatement
                        , efMethod = ManualImport
                        , efSource = Nothing
                        , efNote = Nothing
                        , efScan = Nothing
                        }
                , isProfile = profileName
                , isAccount = account
                , isCoverage = coverage
                , -- 列の名前は見出しの最後の行
                  isHeaders = maybe [] NE.last (NE.nonEmpty headers)
                , isRows = map RawRow body
                }
    withExceptT StatementRefused (ExceptT (runUseCase b \env st -> importStatement env st request))
    where
        ingestion = bookIngestion (openedState b)
        -- プロファイルがなければ既定の読み方で読み、未定義の拒否はユースケースに任せる
        profile = either (const Nothing) (`findProfile` ingestion) (resolveProfile ingestion profileName)
        encoding = maybe Utf8 profileEncoding profile
        headerRows = maybe 1 profileHeaderRows profile
        delimiter = maybe ',' profileDelimiter profile
        unreadable :: IO (Either IOException a) -> ExceptT StatementError IO a
        unreadable action = ExceptT (either (const (Left (StatementUnreadable file))) Right <$> action)
        splitRows :: Text -> Either String [[Text]]
        splitRows text =
            toList
                <$> Csv.decodeWith
                    Csv.defaultDecodeOptions {Csv.decDelimiter = fromIntegral (ord delimiter)}
                    Csv.NoHeader
                    (BL.fromStrict (TE.encodeUtf8 text))


-- | 取込プロファイルの文字コードで読む。UTF-8 は先頭の BOM を除く。CP932 は OS の変換表（iconv・Windows のコードページ）で読む。
decodeAs :: Encoding -> ByteString -> IO (Either IOException Text)
decodeAs encoding bytes = case encoding of
    Utf8 ->
        pure
            (either (const (Left decodeFailure)) (Right . T.dropWhile (== '\xFEFF')) (Utf8.decodeUtf8' bytes))
    Cp932 -> try do
        cp932 <- Encoding.mkTextEncoding "CP932"
        T.pack <$> BS.useAsCStringLen bytes (Foreign.peekCStringLen cp932)
    where
        decodeFailure = userError "not UTF-8"
