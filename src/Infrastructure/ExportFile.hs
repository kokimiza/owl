{- | エクスポートの符号化と書込（設計書 10.4）。

符号化は UTF-8 固定（設計書 12 章）。CSV は Excel でそのまま開けるよう
BOM 付き UTF-8・改行 CRLF とし、日本語の見出し行を先頭に置く（コメントを
見出しの前に置くと表計算ソフトが表として読めないため、注記は標準エラーと
JSON の封筒・出力ウィザードの確認画面で示す）。CSV は RFC 4180 の引用で、
表計算ソフトが数式として実行する先頭文字（@=@・@+@・@-@・@@@）を持つ文字列セルには
@'@ を前置する（数値セルはそのまま）。JSON はキーの順序を保つ整形出力で、
金額は読み取りモデル側で文字列になっている。

書込は既存ファイルを上書きせず、帳簿フォルダの中にも書かない。一時ファイルに書いて
読み戻してから、置き換えない名前変更で置く。出力は平文であり暗号化されないことは、
呼び出す側（プレゼンテーション層）が実行時に明示する（FR-EXP-006・NFR-SEC-006）。
-}
module Infrastructure.ExportFile
    ( ExportFileError (..)
    , renderExport
    , checkExportDestination
    , writeExport
    )
where

import Control.Exception (IOException, bracketOnError, try)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.Char (ord)
import Data.List (intersperse)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Numeric (showHex)
import System.Directory
    ( canonicalizePath
    , doesDirectoryExist
    , doesPathExist
    , removeFile
    )
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, takeFileName, (</>))

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Layout (renameDurably, syncFile)
import Query.Export
    ( ExportDocument (..)
    , ExportFormat (..)
    , ExportTable (..)
    , ExportValue (..)
    )

import Domain.Shared.Id qualified as Id


data ExportFileError
    = OutputExists FilePath
    | OutputInsideBook FilePath
    | OutputParentMissing FilePath
    | OutputIsDirectory FilePath
    | OutputWriteFailed FilePath Text
    deriving stock (Eq, Show)


-- 符号化 ---------------------------------------------------------------------

-- | 先頭コメント（CSV・テキスト）付きで符号化する。JSON は封筒に同じ情報を含む。
renderExport :: [Text] -> ExportDocument -> ByteString
renderExport comments document =
    case documentFormat document of
        ExportCsv -> TE.encodeUtf8 (csvText comments (documentTable document))
        ExportJson -> maybe "" jsonBytes (documentJson document)
        ExportText -> commented
        ExportHledgerFormat -> commented
        ExportBeancountFormat -> commented
    where
        commented = TE.encodeUtf8 (T.unlines (map commentLine comments) <> fromMaybe "" (documentText document))


commentLine :: Text -> Text
commentLine comment = "# " <> T.unwords (T.words comment)


csvText :: [Text] -> Maybe ExportTable -> Text
csvText _comments table =
    "\xFEFF"
        <> T.concat
            ( map
                (<> "\r\n")
                ( case table of
                    Nothing -> []
                    Just (ExportTable _columns headers rows) ->
                        T.intercalate "," (map csvCellText headers)
                            : map (T.intercalate "," . map csvCell) rows
                )
            )


csvCell :: ExportValue -> Text
csvCell = \case
    ValueText value -> csvCellText (guardFormula value)
    ValueInteger value -> T.show value
    ValueBool value -> if value then "true" else "false"
    ValueNull -> ""
    ValueList values -> csvCellText (T.intercalate ";" (map plainCell values))
    ValueObject _ -> ""
    where
        plainCell = \case
            ValueText value -> value
            ValueInteger value -> T.show value
            ValueBool value -> if value then "true" else "false"
            _ -> ""


-- | 表計算ソフトの数式注入を防ぐ。先頭の空白・タブの後ろの記号も対象にする。
guardFormula :: Text -> Text
guardFormula value
    | isDecimal value = value
    | otherwise = case T.uncons (T.dropWhile (\c -> c == ' ' || c == '\t') value) of
        Just (first, _)
            | first `elem` ("=+-@" :: String) -> "'" <> value
        _ -> value
    where
        isDecimal candidate = case T.uncons candidate of
            Just (sign, digits)
                | sign == '-' || sign == '+' ->
                    not (T.null digits) && T.all isDigit digits
            _ -> not (T.null candidate) && T.all isDigit candidate
        isDigit c = '0' <= c && c <= '9'


csvCellText :: Text -> Text
csvCellText value
    | T.any (`elem` (",\"\n\r" :: String)) value =
        "\"" <> T.replace "\"" "\"\"" value <> "\""
    | otherwise = value


{- | 整形した JSON を一度に書き出す。段ごとに子の文字列をつなぎ直すと、入れ子の深さの分だけ
同じ内容を写し直し、大きな文字列を何度も確保することになるため、Builder で先頭から順に書く。
-}
jsonBytes :: ExportValue -> ByteString
jsonBytes value = BS.toStrict (Builder.toLazyByteString (render 0 value <> "\n"))
    where
        render :: Int -> ExportValue -> Builder
        render depth = \case
            ValueText textValue -> TE.encodeUtf8Builder (jsonString textValue)
            ValueInteger number -> Builder.integerDec number
            ValueBool True -> "true"
            ValueBool False -> "false"
            ValueNull -> "null"
            ValueList [] -> "[]"
            ValueList values -> block depth "[" "]" (map (render (depth + 1)) values)
            ValueObject [] -> "{}"
            ValueObject pairs ->
                block
                    depth
                    "{"
                    "}"
                    [TE.encodeUtf8Builder (jsonString key) <> ": " <> render (depth + 1) item | (key, item) <- pairs]
        block depth open close items =
            open
                <> "\n"
                <> mconcat (intersperse ",\n" [indent (depth + 1) <> item | item <- items])
                <> "\n"
                <> indent depth
                <> close
        indent depth = Builder.byteString (BS.replicate (2 * depth) 0x20)


jsonString :: Text -> Text
jsonString value
    | T.any needsEscape value = "\"" <> T.concatMap escape value <> "\""
    | otherwise = "\"" <> value <> "\""
    where
        needsEscape c = c == '"' || c == '\\' || ord c < 0x20
        escape = \case
            '"' -> "\\\""
            '\\' -> "\\\\"
            '\n' -> "\\n"
            '\r' -> "\\r"
            '\t' -> "\\t"
            '\b' -> "\\b"
            '\f' -> "\\f"
            c
                | ord c < 0x20 ->
                    "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
                | otherwise -> T.singleton c


-- 書込 -----------------------------------------------------------------------

-- | 帳簿フォルダと書き先を受け取り、上書きせずに書く。
writeExport :: FilePath -> FilePath -> ByteString -> IO (Either ExportFileError ())
writeExport book out bytes = do
    checked <- checkDestination book out
    case checked of
        Left err -> pure (Left err)
        Right destination -> writeNew destination bytes `catchIo` out
    where
        catchIo action path =
            try action >>= \case
                Right result -> pure result
                Left err ->
                    pure
                        ( Left
                            (OutputWriteFailed path (T.pack (show (err :: IOException))))
                        )


-- | 書く前の確認（上書き・帳簿の中・親フォルダ）。書込時にも再確認する。
checkExportDestination :: FilePath -> FilePath -> IO (Either ExportFileError FilePath)
checkExportDestination = checkDestination


checkDestination :: FilePath -> FilePath -> IO (Either ExportFileError FilePath)
checkDestination book out = do
    isDirectory <- doesDirectoryExist out
    if isDirectory
        then pure (Left (OutputIsDirectory out))
        else do
            let
                parent = takeDirectory out
            parentExists <- doesDirectoryExist parent
            if not parentExists
                then pure (Left (OutputParentMissing out))
                else do
                    bookPath <- canonicalizePath book
                    parentPath <- canonicalizePath parent
                    let
                        destination = parentPath </> takeFileName out
                    if inside bookPath destination
                        then pure (Left (OutputInsideBook out))
                        else do
                            exists <- doesPathExist destination
                            pure
                                ( if exists
                                    then Left (OutputExists out)
                                    else Right destination
                                )
    where
        inside root path =
            let
                rootParts = splitDirectories root
                pathParts = splitDirectories path
            in
                isAbsolute path
                    && take (length rootParts) pathParts == rootParts


writeNew :: FilePath -> ByteString -> IO (Either ExportFileError ())
writeNew destination bytes = do
    Id.Id uuid <- generateId
    let
        temporary =
            takeDirectory destination
                </> (".owl-export-" <> UUID.toString uuid <> ".tmp")
    bracketOnError (pure temporary) removeQuietly \temp -> do
        BS.writeFile temp bytes
        syncFile temp
        written <- BS.readFile temp
        if written /= bytes
            then do
                removeQuietly temp
                pure (Left (OutputWriteFailed destination "written bytes differ"))
            else do
                exists <- doesPathExist destination
                if exists
                    then do
                        removeQuietly temp
                        pure (Left (OutputExists destination))
                    else do
                        renameDurably False temp destination
                        pure (Right ())
    where
        removeQuietly path = do
            exists <- doesPathExist path
            if exists then removeFile path else pure ()
