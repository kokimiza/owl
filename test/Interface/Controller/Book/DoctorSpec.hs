{- | 環境の診断の入口（@owl doctor@、UX-022）。

実際のフォルダと鍵の置き場で、帳簿がない・正常な帳簿・残ったロック・見つからない実行ファイル・
読めない端末の ID を見分け、何も変えないことを検証する。
-}
module Interface.Controller.Book.DoctorSpec (spec) where

import Data.Foldable (traverse_)
import System.Directory
    ( copyFile
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , getCurrentDirectory
    , listDirectory
    , removeDirectoryRecursive
    )
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Port.Chart.AddAccount
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Book.Maintenance (MaintenanceMessage (..))
import Interface.Controller.Book.Doctor
import Interface.Presenter.Book.Doctor (Component (..), Finding (..))
import Support.AppFixtures (createRequest)
import Support.Store (deviceKeyStore, memoryKeyStore, testKeys, testPeer)
import Support.TempDir (withTempDir)


expectRight :: Show e => IO (Either e a) -> IO a
expectRight action = action >>= either (fail . show) pure


-- | 実在する hushway と、見つからない shittaka。
environment :: FilePath -> Environment
environment dir = Environment (Right testPeer) [(Hushway, dir </> "hushway"), (Shittaka, dir </> "missing")]


{- | 証言の控えを残す置き場で帳簿を作る。控えを覚えない 'testKeys' で作ると、開くたびに
確かめられない注意が付き、正常な帳簿でも疑わしく見える（生産の置き場は控えを残す）。
-}
withBook :: (KeyStore -> FilePath -> FilePath -> IO a) -> IO a
withBook run = withTempDir \dir -> do
    keys <- deviceKeyStore
    let
        root = dir </> "book"
    createDirectory root
    BS.writeFile (dir </> "hushway") mempty
    blank <- expectRight (openBook keys testPeer (declaredUser "owner") root)
    code <- newRecoveryCode
    initial <- expectRight (prepareBook blank code)
    _ <- expectRight (runUseCase initial \env st -> createBook env st createRequest)
    run keys dir root


spec :: Spec
spec = describe "UX-022 examineEnvironment" do
    it "AC-049 UX-022 names the book folder as an absolute path" do
        -- 作業フォルダはプロセス全体で一つなので変えない（並列のテストの相対パスが壊れる）
        withTempDir \dir -> do
            cwd <- getCurrentDirectory
            findings <- examineEnvironment testKeys (environment dir) "no-such-book"
            [path | BookAt path <- findings] `shouldBe` [cwd </> "no-such-book"]
    it "UX-022 a sound book reports the keys, the store, no lock and a stopped sync process" do
        withBook \keys dir root ->
            examineEnvironment keys (environment dir) root
                `shouldReturn` [ DeviceFound testPeer
                               , ComponentPresent Hushway (dir </> "hushway")
                               , ComponentAbsent Shittaka (dir </> "missing")
                               , BookAt root
                               , KeysFound
                               , StoreSound
                               , NoLockLeft
                               , SyncIdle
                               ]
    it "UX-022 9.4.3 a book folder replaced by an older copy is not reported as sound" do
        withBook \keys dir root -> do
            let
                record n = do
                    b <- expectRight (openBook keys testPeer (declaredUser "owner") root)
                    expectRight
                        (runUseCase b \env st -> addAccount env st (AddAccountRequest n n "51" True False False False))
            _ <- record "5801"
            let
                older = dir </> "older"
            copyTree root older
            _ <- record "5802"
            removeDirectoryRecursive root
            copyTree older root
            findings <- examineEnvironment keys (environment dir) root
            -- 控えより古いので巻き戻しの注意になる。控えが読めない注意（SeenUnreadable）とは分ける
            [warnings | StoreSuspect warnings <- findings] `shouldBe` [[[SyncToCheck]]]
            findings `shouldNotContain` [StoreSound]
    it "UX-022 9.5.3 reports a lock left by an interruption and leaves it in place" do
        withBook \keys dir root -> do
            createDirectoryIfMissing True (root </> ".owl" </> "lock")
            findings <- examineEnvironment keys (environment dir) root
            findings `shouldContain` [LockRemains Nothing]
            doesDirectoryExist (root </> ".owl" </> "lock") `shouldReturn` True
    it "UX-022 a folder without a book is reported, not treated as damage" do
        withTempDir \dir -> do
            findings <- examineEnvironment testKeys (environment dir) dir
            findings `shouldContain` [NoBookHere]
            findings `shouldNotContain` [KeysFound]
    it "UX-022 a book whose keys are not in the key store cannot be opened" do
        withBook \_keys dir root -> do
            other <- memoryKeyStore
            findings <- examineEnvironment other (environment dir) root
            [() | BookFailed _ <- findings] `shouldBe` [()]
    it "UX-022 an unreadable device ID skips the book checks" do
        withBook \keys dir root ->
            examineEnvironment
                keys
                (Environment (Left (dir </> "device-id")) [(Hushway, dir </> "hushway")])
                root
                `shouldReturn` [DeviceBroken (dir </> "device-id"), ComponentPresent Hushway (dir </> "hushway")]


copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    traverse_ copyOne names
    where
        copyOne name = do
            directory <- doesDirectoryExist (from </> name)
            if directory
                then copyTree (from </> name) (to </> name)
                else copyFile (from </> name) (to </> name)
