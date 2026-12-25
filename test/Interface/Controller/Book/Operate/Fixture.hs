-- | Operate のテストに共通の材料。
module Interface.Controller.Book.Operate.Fixture
    ( withBook
    , entriesIn
    , purchase
    , purchaseAgain
    , draftsLeft
    , cp932Statement
    )
where

import Data.Word (Word8)
import System.Directory (createDirectory)
import System.FilePath ((</>))

import Application.Command.Book.CreateBook (createBook)
import Domain.Book (bookLedger)
import Domain.Ledger.Journal (findDraftEntries)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (..))
import Interface.Cli (Invocation (..), parseInvocation, usualSubject)
import Interface.Controller.Book.Operate (runOperation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.AppFixtures (createRequest)
import Support.Commands (wordsWith)
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)


-- | 帳簿を作り、コマンドの引数を順に実行して結果を返す。
withBook :: (FilePath -> ([String] -> IO Outcome) -> IO a) -> IO a
withBook body = withTempDir \dir -> do
    let
        root = dir </> "book"
    createDirectory root
    blank <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    code <- newRecoveryCode
    initial <- prepareBook blank code >>= either (fail . show) pure
    _ <- runUseCase initial (\env st -> createBook env st createRequest) >>= either (fail . show) pure
    body root (run root)
    where
        run root args = case parseInvocation (args <> ["--book", root]) of
            Right (Operate book operation) -> runOperation English usualSubject testKeys testPeer book operation
            other -> fail ("not an operation: " <> show other)


-- | 結果の文言に現れる仕訳の短縮 ID。
entriesIn :: Outcome -> [String]
entriesIn = wordsWith "JE-"


purchase :: [String]
purchase =
    [ "add"
    , "仕入"
    , "--date"
    , "2027-02-10"
    , "--desc"
    , "機材の購入"
    , "--line"
    , "1111:dr:100000"
    , "--line"
    , "2012:cr:100000"
    , "--treatment"
    , "有形固定資産計上"
    , "--reason"
    , "事業用の機材として資産計上"
    ]


purchaseAgain :: [String]
purchaseAgain = map (\w -> if w == "機材の購入" then "予備の機材の購入" else w) purchase


draftsLeft :: FilePath -> IO Int
draftsLeft root = do
    book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    pure (length (findDraftEntries (bookLedger (openedState book))))


-- | CP932 の明細：見出し（摘要,日付,残高,金額）と利息の 1 行。
cp932Statement :: [Word8]
cp932Statement =
    [ 0x93
    , 0x45
    , 0x97
    , 0x76
    , 0x2c
    , 0x93
    , 0xfa
    , 0x95
    , 0x74
    , 0x2c
    , 0x8e
    , 0x63
    , 0x8d
    , 0x82
    , 0x2c
    , 0x8b
    , 0xe0
    , 0x8a
    , 0x7a
    , 0x0d
    , 0x0a
    , 0x97
    , 0x98
    , 0x91
    , 0xa7
    , 0x2c
    , 0x32
    , 0x30
    , 0x32
    , 0x37
    , 0x2f
    , 0x30
    , 0x32
    , 0x2f
    , 0x32
    , 0x38
    , 0x2c
    , 0x39
    , 0x34
    , 0x30
    , 0x30
    , 0x30
    , 0x31
    , 0x2c
    , 0x31
    , 0x0d
    , 0x0a
    ]
