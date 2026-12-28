{- | 層の依存の向き（CLAUDE.md 3、設計書 3.2・9.9.1）を import から確かめる。

- Domain は Application・Query・Interface・Infrastructure と IO を知らない。
- Application・Query は Interface・Infrastructure と IO を知らない。書き込み側（Application.Command）は読み取りモデル（Query）に依存しない。
- Interface が使ってよい Infrastructure は 'Infrastructure.OpenBook' だけ（hushway・shittaka との連携は基盤層が担う）。
- Infrastructure は Interface を知らない。
- 検証の証明（'Infrastructure.Store.Attestation'）を作れるのは、検証した 'Infrastructure.Store.Object' と、
  端末の鍵で認証したキャッシュを読む 'Infrastructure.Store.AttestationCache' だけ（設計書 9.13.1）。
- 記録の写し（'Infrastructure.Store.RecordCopy'）を読み書きできるのは、検証を通す読込だけ（設計書 9.13.5）。
-}
module LayerSpec (spec) where

import Data.Char (isAlphaNum)
import Data.Foldable (for_)
import Data.List (isPrefixOf, sort)
import System.FilePath (normalise, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Support.SourceFiles (haskellFiles)


-- | IO・並行・例外を持ち込むモジュール（の接頭辞）。純粋な層は import しない。
effectful :: [String]
effectful =
    [ "System."
    , "Control.Concurrent"
    , "Control.Exception"
    , "Data.IORef"
    , "GHC.IO"
    , "Network."
    , "Database."
    ]


-- | (層のフォルダ, 規則の説明, import してはならないか)
layers :: [(FilePath, String, String -> Bool)]
layers =
    [
        ( "src/Domain"
        , "Domain imports no outer layer and no IO"
        , \m -> any (`isPrefixOf` m) (outer <> effectful)
        )
    ,
        ( "src/Application"
        , "Application imports no Interface, Infrastructure or IO"
        , \m -> any (`isPrefixOf` m) (adapters <> effectful)
        )
    , ("src/Application/Command", "the write side imports no read model", ("Query." `isPrefixOf`))
    ,
        ( "src/Query"
        , "Query imports no Application, Interface, Infrastructure or IO"
        , \m -> any (`isPrefixOf` m) (("Application." : adapters) <> effectful)
        )
    ,
        ( "src/Interface"
        , "FR-SRH-002 Interface uses only Infrastructure.OpenBook"
        , \m -> "Infrastructure." `isPrefixOf` m && m /= "Infrastructure.OpenBook"
        )
    , ("src/Infrastructure", "Infrastructure imports no Interface", ("Interface." `isPrefixOf`))
    ]
    where
        adapters = ["Interface.", "Infrastructure."]
        outer = ["Application.", "Query.", "Interface.", "Infrastructure."]


{- | 中をエンティティ・値オブジェクト・ドメインサービスのモジュールに分けた集約と、外から使ってよい中のモジュール。
検証せずに状態を反映する関数は、集約の外からは見えない（CLAUDE.md 4）。
-}
aggregates :: [(String, [String])]
aggregates =
    [ ("Domain.Assessment", [])
    , ("Domain.Asset", [])
    , ("Domain.Book.Account", [])
    , ("Domain.Book.State", [])
    , ("Domain.Closing", [])
    , ("Domain.Contract.Schedule", [])
    , ("Domain.Deadline", ["Domain.Deadline.Types"])
    , ("Domain.Decision", [])
    , ("Domain.Evidence", [])
    , ("Domain.Fact", [])
    , ("Domain.Ingestion", [])
    , ("Domain.Ledger.JournalEntry", [])
    , ("Domain.LegalRule", ["Domain.LegalRule.Ref"])
    , ("Domain.Management", ["Domain.Management.Tags", "Domain.Management.LineTax"])
    , ("Domain.Master.JournalTemplate", [])
    , ("Domain.Membership", [])
    , ("Domain.Policy", [])
    , ("Domain.Reconciliation", [])
    , ("Domain.Tax", ["Domain.Tax.Registration", "Domain.Tax.Measures", "Domain.Tax.LineRateService"])
    ]


{- | 純粋な層に書かない語。時計や入出力は、前置きに入っている関数や、純粋な型と同じモジュール（@Data.Time.Clock@ など）
からも持ち込めるので、import だけでなく語でも確かめる。最上位の関数には必ず型を書く（@-Wall@）ので、
入出力をする関数には @IO@ か、その型クラスの名前が現れる。
-}
effectfulWords :: Set.Set String
effectfulWords = Set.fromList ["IO", "MonadIO", "liftIO", "ioError", "unsafePerformIO", "getCurrentTime"]


-- | 本文に現れる名前（注釈の中も含む）のうち、純粋な層に書かないもの。
effectfulIn :: String -> [String]
effectfulIn = filter (`Set.member` effectfulWords) . words . map (\c -> if isName c then c else ' ')
    where
        isName c = isAlphaNum c || c == '_' || c == '\''


-- | import しているモジュールの名前。
importsOf :: String -> [String]
importsOf source =
    [ name
    | line <- lines source
    , ("import" : rest) <- [words line]
    , name : _ <- [dropWhile (`elem` ["qualified", "{-#", "SOURCE", "#-}"]) rest]
    ]


spec :: Spec
spec = describe "layers" $ do
    it "reads module names from import lines" $
        importsOf
            "import Data.Text (Text)\nimport qualified Infrastructure.Engine as E\n-- import Infrastructure.Ipc\n"
            `shouldBe` ["Data.Text", "Infrastructure.Engine"]
    it "each rule forbids what it names and allows the rest (completeness)" $
        [(dir, m) | (dir, _, forbidden) <- layers, m <- samples, forbidden m]
            `shouldBe` concat
                [ [ ("src/Domain", m)
                  | m <-
                        [ "Infrastructure.Engine"
                        , "Infrastructure.OpenBook"
                        , "Query.Traceability"
                        , "Application.Port.Resolve.Value"
                        , "Interface.Tui"
                        , "System.IO"
                        ]
                  ]
                , [ ("src/Application", m)
                  | m <- ["Infrastructure.Engine", "Infrastructure.OpenBook", "Interface.Tui", "System.IO"]
                  ]
                , [("src/Application/Command", "Query.Traceability")]
                , [ ("src/Query", m)
                  | m <-
                        [ "Infrastructure.Engine"
                        , "Infrastructure.OpenBook"
                        , "Application.Port.Resolve.Value"
                        , "Interface.Tui"
                        , "System.IO"
                        ]
                  ]
                , [("src/Interface", "Infrastructure.Engine")]
                , [("src/Infrastructure", "Interface.Tui")]
                ]
    describe "the dependency direction (design 3.2)" $
        for_ layers \(dir, rule, forbidden) ->
            it rule $ do
                files <- haskellFiles dir
                files `shouldSatisfy` (not . null)
                found <-
                    traverse
                        ( \file -> do
                            source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
                            pure [(file, m) | m <- importsOf source, forbidden m]
                        )
                        files
                concat found `shouldBe` []
    it "finds a clock or input that comes with an allowed import, and leaves other names" $
        map
            effectfulIn
            [ "now = getCurrentTime"
            , "read' :: FilePath -> IO String"
            , "import Data.Time.Clock (UTCTime, getCurrentTime)"
            , "ratIO aIO IOUnit io"
            ]
            `shouldBe` [["getCurrentTime"], ["IO"], ["getCurrentTime"], []]
    describe "no IO in the pure layers (CLAUDE.md 3)" $
        for_ ["src/Domain", "src/Application", "src/Query"] \dir ->
            it (dir <> " names no IO and no clock") $ do
                files <- haskellFiles dir
                files `shouldSatisfy` (not . null)
                found <-
                    traverse
                        (\file -> map (file,) . effectfulIn . T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file)
                        files
                concat found `shouldBe` []
    describe "aggregate boundaries (design 3.4)" $
        for_ aggregates \(root, public) ->
            it ("only " <> root <> " itself uses the modules of its entities") $ do
                files <- haskellFiles "src"
                imports <-
                    traverse
                        (\file -> (normalise file,) . importsOf . T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file)
                        files
                let
                    inside = normalise ("src" </> map (\c -> if c == '.' then '/' else c) root)
                    internal m = (root <> ".") `isPrefixOf` m && m `notElem` public
                    users = [(file, m) | (file, ms) <- imports, m <- ms, internal m]
                -- 集約の中では使っている（規則が空振りしていない）
                users `shouldSatisfy` any ((inside `isPrefixOf`) . fst)
                filter (not . (inside `isPrefixOf`) . fst) users `shouldBe` []
    it
        "NFR-SEC-016 9.8.1 only Infrastructure.Crypto uses the ciphers, and randomness comes only from the OS"
        $ do
            files <- haskellFiles "src"
            imports <-
                traverse
                    (\file -> map (normalise file,) . importsOf . T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file)
                    files
            let
                using prefix = [(file, m) | (file, m) <- concat imports, prefix `isPrefixOf` m]
                cipherUsers =
                    map
                        fst
                        ( foldMap
                            using
                            ["Crypto.Cipher.", "Crypto.KDF.", "Steady.ChaChaPoly1305", "Steady.HKDF", "Steady.Argon2"]
                        )
            cipherUsers `shouldSatisfy` (not . null)
            filter (/= normalise ("src" </> "Infrastructure" </> "Crypto.hs")) cipherUsers `shouldBe` []
            -- 種から作る乱数（Crypto.Random の外の生成器・System.Random）は、同じ nonce や鍵を作りうる
            using "System.Random" `shouldBe` []
            filter ((/= "Crypto.Random") . snd) (using "Crypto.Random") `shouldBe` []
    it
        "9.13.1 only the object reader and the attestation cache import the attestation (they alone may mint one)"
        $ do
            importers <- importersOf "Infrastructure.Store.Attestation"
            importers
                `shouldBe` sort
                    [ normalise ("src" </> "Infrastructure" </> "Store" </> f)
                    | f <- ["Object.hs", "AttestationCache.hs"]
                    ]
    it "9.13.5 only the verifying loader reads and writes the copies of records" $
        importersOf "Infrastructure.Store.RecordCopy"
            `shouldReturn` [normalise ("src" </> "Infrastructure" </> "Store" </> "Tx" </> "Load.hs")]
    where
        importersOf name = do
            files <- haskellFiles "src"
            importers <-
                traverse
                    ( \file -> do
                        source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
                        pure [normalise file | name `elem` importsOf source]
                    )
                    files
            pure (sort (concat importers))
        samples =
            [ "Infrastructure.Engine"
            , "Infrastructure.OpenBook"
            , "Query.Traceability"
            , "Application.Port.Resolve.Value"
            , "Interface.Tui"
            , "Domain.Book"
            , "System.IO"
            , "Data.Text"
            ]
