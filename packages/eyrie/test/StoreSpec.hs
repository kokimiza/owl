{-# LANGUAGE CPP #-}

-- | 保存先の約束（FR-EYR-038、設計書 4.1〜4.3）。ローカルとメモリ内が、同じ試験を通る。
module StoreSpec (spec) where

import Control.Concurrent
import Control.Exception (bracket, tryJust)
import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Map.Strict (Map)
import System.Directory
import System.FilePath ((</>))
import System.IO.Error (isAlreadyExistsError)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set


#if !defined(mingw32_HOST_OS)
import Data.Bits qualified as Bits
import System.Posix.Files (fileMode, getFileStatus)
#endif

import Eyrie.Store
import Eyrie.Store.Local
import Eyrie.Testing.Disk
import FormatSamples


spec :: Spec
spec = describe "保存先" do
    describe "ローカル" (promises onLocal)
    describe "メモリ内" (promises inMemory)
    localOnly
    crashes


type Runs = forall a. (Store -> IO a) -> IO a


onLocal :: Runs
onLocal act = withFolder \folder -> act (localStore (folder </> "book"))


withFolder :: (FilePath -> IO a) -> IO a
withFolder act = do
    base <- getTemporaryDirectory
    let
        make n = do
            made <- tryJust (guard . isAlreadyExistsError) (createDirectory (at n))
            either (const (make (n + 1))) (const (pure (at n))) made
        at n = base </> ("eyrie-store-" <> show (n :: Int))
    bracket (make 0) removeDirectoryRecursive act


inMemory :: Runs
inMemory act = withDisk NoMishap emptyDisk act >>= either (fail . show) pure . answer


here, other :: Path
here = CommitFile (nameOf 1)
other = CommitFile (nameOf 2)


writing :: Store -> (Writer -> IO a) -> IO a
writing store act = exclusively store act >>= either (fail . show) pure


promises :: Runs -> Spec
promises runs = do
    it "FR-EYR-038 作ったものは、取得でき、一覧に現れる" do
        runs \store -> do
            writing store (\w -> createNew w here "one") `shouldReturn` Right Created
            fetch store here `shouldReturn` Right (Just "one")
            list store Commits `shouldReturn` Right (Listing (Set.singleton here) [] False)
            list store Packs `shouldReturn` Right (Listing Set.empty [] False)

    it "FR-EYR-038 ないものは、失敗ではなく、ないと返す" do
        runs \store -> do
            fetch store here `shouldReturn` Right Nothing
            list store Commits `shouldReturn` Right (Listing Set.empty [] False)

    it "FR-EYR-038 ないときだけ作り、前の中身を変えない" do
        runs \store -> do
            writing store (\w -> createNew w here "one" *> createNew w here "two")
                `shouldReturn` Right AlreadyThere
            fetch store here `shouldReturn` Right (Just "one")

    it "FR-EYR-038 置き換えと削除は、そのものだけに効く" do
        runs \store -> do
            writing store \w -> do
                _ <- createNew w here "one"
                _ <- createNew w other "two"
                replace w here "three" `shouldReturn` Right ()
            fetch store here `shouldReturn` Right (Just "three")
            writing store (`remove` [here]) `shouldReturn` Right ()
            fetch store here `shouldReturn` Right Nothing
            fetch store other `shouldReturn` Right (Just "two")

    it "FR-EYR-038 書き手は一つに限り、終われば次の書き手が入れる" do
        runs \store -> do
            inside <- writing store \_ -> exclusively store (const (pure ()))
            inside `shouldBe` Left InUse
            exclusively store (const (pure ())) `shouldReturn` Right ()


privateCopy :: Spec
#if defined(mingw32_HOST_OS)
privateCopy = pure ()
#else
privateCopy = do
    it "写しを所有者以外には読ませない" do
        withFolder \folder -> do
            let root = folder </> "book"
                path = BodiesFile (nameOf 1)
            writing (localStore root) (\w -> jot w path "copy") `shouldReturn` Right ()
            status <- getFileStatus (root </> "local" </> fileName (placeOf path))
            fileMode status Bits..&. 0o777 `shouldBe` 0o600
#endif


localOnly :: Spec
localOnly = describe "ローカルのフォルダ" do
    privateCopy

    it "設計書 4.2 知らないファイルは、消さずに知らせる" do
        withFolder \folder -> do
            let
                store = localStore (folder </> "book")
            _ <- writing store (\w -> createNew w here "one")
            for_ ["memo.txt", "commits" </> "ABC", "tmp" </> "mine"] \name ->
                writeFile (folder </> "book" </> name) "x"
            fmap strays <$> list store Top `shouldReturn` Right [placeIn Top "memo.txt"]
            fmap strays <$> list store Commits `shouldReturn` Right [placeIn Commits "ABC"]
            writing store (const (pure ()))
            sort <$> listDirectory (folder </> "book" </> "tmp") `shouldReturn` ["mine"]
            doesFileExist (folder </> "book" </> "memo.txt") `shouldReturn` True

    it "設計書 4.6 前の書き手の一時ファイルは、次の書き手が消す" do
        withFolder \folder -> do
            let
                store = localStore (folder </> "book")
            _ <- writing store (\w -> createNew w here "one")
            let
                left = folder </> "book" </> "tmp" </> replicate 32 'a'
            fmap unfinished <$> list store Top `shouldReturn` Right False
            writeFile left "half"
            fmap unfinished <$> list store Top `shouldReturn` Right True
            writing store (const (pure ()))
            doesFileExist left `shouldReturn` False

    it "FR-EYR-098 中で例外が起きても、排他を手放す" do
        withFolder \folder -> do
            let
                store = localStore (folder </> "book")
            exclusively store (\_ -> fail "inside" :: IO ())
                >>= (`shouldSatisfy` either (const True) (const False))
            exclusively store (const (pure ())) `shouldReturn` Right ()

    it "FR-EYR-038 同時に来た書き手は、順に入る" do
        withFolder \folder -> do
            let
                store = localStore (folder </> "book")
            dones <-
                traverse
                    ( \n -> do
                        done <- newEmptyMVar
                        _ <- forkIO (exclusively store (\w -> createNew w (CommitFile (nameOf n)) "x") >>= putMVar done)
                        pure done
                    )
                    [1 .. 8]
            results <- traverse takeMVar dones
            results `shouldBe` replicate 8 (Right (Right Created))
            fmap (Set.size . found) <$> list store Commits `shouldReturn` Right 8


-- | どの操作で止めても、書いたものは全体か、ないかのどちらかになる。
crashes :: Spec
crashes = describe "障害" do
    it "NFR-EYR-012 FR-EYR-041 作る途中のどこで止まっても、電源が落ちても、半端なものは見えない" do
        everyMishap base (\w -> createNew w other "second") \result now -> do
            Map.lookup (placeOf here) now `shouldBe` Just "first"
            Map.lookup (placeOf other) now `shouldSatisfy` (`elem` [Nothing, Just "second"])
            case result of
                Just (Right Created) -> Map.lookup (placeOf other) now `shouldBe` Just "second"
                Just (Left _) -> Map.lookup (placeOf other) now `shouldBe` Nothing
                _ -> pure ()

    it "NFR-EYR-012 置き換えの途中のどこで止まっても、前か後のどちらかになる" do
        everyMishap base (\w -> replace w here "changed") \result now -> do
            Map.lookup (placeOf here) now `shouldSatisfy` (`elem` [Just "first", Just "changed"])
            case result of
                Just (Right ()) -> Map.lookup (placeOf here) now `shouldBe` Just "changed"
                _ -> pure ()

    it "NFR-EYR-012 成功を返した削除は、電源が落ちても戻らない" do
        everyMishap base (\w -> remove w [here]) \result now -> case result of
            Just (Right ()) -> Map.lookup (placeOf here) now `shouldBe` Nothing
            _ -> Map.lookup (placeOf here) now `shouldSatisfy` (`elem` [Nothing, Just "first"])

    it "NFR-EYR-012 最初の書き込みでも、成功を返したら残る" do
        everyMishap emptyDisk (\w -> createNew w here "first") \result now -> do
            Map.lookup (placeOf here) now `shouldSatisfy` (`elem` [Nothing, Just "first"])
            case result of
                Just (Right Created) -> Map.lookup (placeOf here) now `shouldBe` Just "first"
                _ -> pure ()
    where
        base = putFile (placeOf here) "first" emptyDisk


everyMishap
    :: Disk
    -> (Writer -> IO a)
    -> (Maybe a -> Map Place ByteString -> Expectation)
    -> Expectation
everyMishap start act check = do
    calm <- withDisk NoMishap start (\store -> exclusively store act)
    operations calm `shouldSatisfy` (> 6)
    for_ [kind n | n <- [0 .. operations calm], kind <- [StopBefore, StopAfter, FullAt, FaultAt]] \mishap -> do
        ran <- withDisk mishap start (\store -> exclusively store act)
        let
            result = either (const Nothing) (either (const Nothing) Just) (answer ran)
        check result (filesOf (leaves ran))
        for_ [1 .. 20 :: Int] \_ -> do
            lost <- generate (loseUnsynced (leaves ran))
            check result (filesOf lost)
