{- | エクスポートの符号化と書込（設計書 10.4・12 章）。

UTF-8・改行 LF・CSV の引用と数式注入の防止・JSON の文字列逃避を検証し、
書込が既存ファイルを上書きせず、帳簿フォルダの中にも書かないことを検証する。
-}
module Infrastructure.ExportFileSpec (spec) where

import System.Directory (createDirectory, doesFileExist)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.ExportFile
import Query.Export
import Support.TempDir (withTempDir)


csvDocument :: ExportDocument
csvDocument =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportCsv
        , documentTable =
            Just
                ( ExportTable
                    ["description", "amount_minor", "note"]
                    ["摘要", "金額（円）", "備考"]
                    [ [ValueText "機材, \"特注\"\n二行目", ValueText "100000", ValueText "=SUM(A1:A2)"]
                    , [ValueText "+危険", ValueText "-500", ValueText "@参照"]
                    , [ValueText "通常", ValueInteger 42, ValueNull]
                    ]
                )
        , documentJson = Nothing
        , documentText = Nothing
        , documentRows = Just 3
        , documentOmissions = []
        }


jsonDocument :: ExportDocument
jsonDocument =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( ValueObject
                    [ ("kind", ValueText "journal")
                    , ("amount_minor", ValueText "123456789012345678901234567890")
                    , ("description", ValueText "引用\"と\\と改行\nと制御\SOH\&T")
                    , ("rows", ValueList [ValueInteger 1, ValueBool True, ValueNull])
                    ]
                )
        , documentText = Nothing
        , documentRows = Just 1
        , documentOmissions = []
        }


spec :: Spec
spec = do
    describe "renderExport CSV" do
        it "Excelで開けるCSV：BOM・日本語見出し行が先頭・CRLF・RFC 4180引用" do
            let
                bytes = renderExport ["写しであり正本ではありません", "平文です"] csvDocument
                text = TE.decodeUtf8 bytes
            BS.take 3 bytes `shouldBe` BS.pack [0xEF, 0xBB, 0xBF]
            text
                `shouldBe` "\xFEFF摘要,金額（円）,備考\r\n\
                           \\"機材, \"\"特注\"\"\n二行目\",100000,'=SUM(A1:A2)\r\n\
                           \'+危険,-500,'@参照\r\n\
                           \通常,42,\r\n"
        it "見出し行の前にコメントを置かない（注記は標準エラーと封筒で示す）" do
            let
                text = TE.decodeUtf8 (renderExport ["一行目\n二行目"] csvDocument)
            text `shouldSatisfy` T.isPrefixOf "\xFEFF摘要,"

    describe "renderExport JSON" do
        it "writes deterministic pretty JSON with escaped strings and a final LF" do
            let
                bytes = renderExport ["コメントは封筒に入る"] jsonDocument
                text = TE.decodeUtf8 bytes
            BS.isInfixOf "\r" bytes `shouldBe` False
            text
                `shouldBe` "{\n\
                           \  \"kind\": \"journal\",\n\
                           \  \"amount_minor\": \"123456789012345678901234567890\",\n\
                           \  \"description\": \"引用\\\"と\\\\と改行\\nと制御\\u0001T\",\n\
                           \  \"rows\": [\n\
                           \    1,\n\
                           \    true,\n\
                           \    null\n\
                           \  ]\n\
                           \}\n"

        it "indents nested containers and writes empty ones on one line" do
            let
                nested =
                    jsonDocument {
                        documentJson =
                            Just
                                ( ValueList
                                    [ ValueObject [("a", ValueList []), ("b", ValueObject [("c", ValueInteger (-7))])]
                                    , ValueObject []
                                    ]
                                )
                        }
            TE.decodeUtf8 (renderExport [] nested)
                `shouldBe` "[\n\
                           \  {\n\
                           \    \"a\": [],\n\
                           \    \"b\": {\n\
                           \      \"c\": -7\n\
                           \    }\n\
                           \  },\n\
                           \  {}\n\
                           \]\n"

    describe "writeExport" do
        it "writes a new file outside the book" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = dir </> "journal.csv"
                createDirectory book
                writeExport book out "a,b\n" `shouldReturn` Right ()
                BS.readFile out `shouldReturn` "a,b\n"
        it "refuses to overwrite an existing file and leaves it unchanged" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = dir </> "journal.csv"
                createDirectory book
                BS.writeFile out (TE.encodeUtf8 "元の内容")
                result <- writeExport book out (TE.encodeUtf8 "新しい内容")
                result `shouldBe` Left (OutputExists out)
                BS.readFile out `shouldReturn` TE.encodeUtf8 "元の内容"
        it "refuses to write inside the book folder" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = book </> "journal.csv"
                createDirectory book
                result <- writeExport book out "a,b\n"
                result `shouldBe` Left (OutputInsideBook out)
                doesFileExist out `shouldReturn` False
        it "refuses a missing parent folder and a directory as the output" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    missing = dir </> "missing" </> "journal.csv"
                createDirectory book
                writeExport book missing "x"
                    `shouldReturn` Left (OutputParentMissing missing)
                writeExport book dir "x" `shouldReturn` Left (OutputIsDirectory dir)
