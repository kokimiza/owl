{-# LANGUAGE CPP #-}

{- | IPC の口（設計書 9.9.3, NFR-SEC-012・NFR-SEC-014）：接続した相手の確認・時間切れ・メッセージの読み書き。
約束はどの OS でも同じなので共通のテストにし、その守り方（DACL・フォルダの権限など）だけを OS ごとに確かめる。
-}
module Infrastructure.Ipc.PipeSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.Word (Word8)
import System.Process (getCurrentPid)
import Test.Hspec

import Data.ByteString qualified as BS

import Infrastructure.Ipc.Pipe
import Support.Platform (within)


#if defined(mingw32_HOST_OS)
import Data.Bits ((.|.))
import Data.Foldable (for_)
import Data.List (isSuffixOf)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Ptr (castPtr)
import System.Process (readProcess)
import System.Win32.File
    ( closeHandle
    , createFile
    , fILE_ATTRIBUTE_NORMAL
    , gENERIC_READ
    , gENERIC_WRITE
    , oPEN_EXISTING
    , win32_ReadFile
    , win32_WriteFile
    )
import System.Win32.NamedPipes
    ( OpenMode
    , createNamedPipe
    , pIPE_ACCESS_INBOUND
    , pIPE_ACCESS_OUTBOUND
    , pIPE_TYPE_BYTE
    , pIPE_UNLIMITED_INSTANCES
    , pIPE_WAIT
    )
import System.Win32.Types (HANDLE)
#else
import Foreign.C.Error (Errno (..), eEXIST)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (createDirectory, doesPathExist, removeDirectory)
import System.FilePath (takeDirectory)
#endif


-- | 口を作り、終わったら閉じる。
withPipes :: (FilePath -> Pipes -> IO ()) -> IO ()
withPipes body = do
    name <- newPipeName
    bracket (openPipes name) (either (const (pure ())) closePipes) \case
        Left e -> expectationFailure ("pipes: " <> show e)
        Right p -> body name p


-- | 相手を待つのをやめるまで。
patience :: IO ()
patience = threadDelay 5000000


spec :: Spec
spec = describe "Pipe" $ within 20 do
    it "NFR-SEC-014 accepts the process it was told to expect, and carries messages both ways" $
        withPipes \name p -> withClient name \client -> do
            me <- getCurrentPid
            acceptPipes p me patience `shouldReturn` Right ()
            clientWrite client [0, 0, 0, 3, 7, 8, 9, 0, 0, 0, 0]
            readMessage p `shouldReturn` Right (Just (BS.pack [7, 8, 9]))
            readMessage p `shouldReturn` Right (Just BS.empty)
            writeMessage p (BS.pack [1, 2]) `shouldReturn` Right ()
            clientRead client 6 `shouldReturn` [0, 0, 0, 2, 1, 2]
    it "NFR-SEC-014 refuses a client that is not the expected process" $
        withPipes \name p -> withClient name \_ -> do
            me <- getCurrentPid
            acceptPipes p (me + 1) patience `shouldReturn` Left WrongClient
    it "NFR-SEC-014 gives up when told to, for example when nobody connects in time" $
        withPipes \_ p -> do
            me <- getCurrentPid
            acceptPipes p me (threadDelay 200000) `shouldReturn` Left AcceptGaveUp
    it "tells a close between messages from a close in the middle of one" $ do
        afterClose [] (Right Nothing)
        afterClose [0, 0, 0, 5, 1, 2] (Left BrokenFrame)
        afterClose [0, 0] (Left BrokenFrame)
    it "NFR-SEC-014 refuses a length beyond the maximum without reading it" $
        withPipes \name p -> withClient name \client -> do
            me <- getCurrentPid
            acceptPipes p me patience `shouldReturn` Right ()
            clientWrite client [0x01, 0x00, 0x00, 0x01]
            readMessage p `shouldReturn` Left BrokenFrame
    protection
    where
        -- 相手が @sent@ を送って閉じた後に読めるもの
        afterClose sent expected = withPipes \name p -> do
            me <- getCurrentPid
            withClient name \client -> do
                acceptPipes p me patience `shouldReturn` Right ()
                clientWrite client sent
            readMessage p `shouldReturn` expected

#if defined(mingw32_HOST_OS)

-- | hushway の役：@-up@ に書き、@-down@ から読む。
type Client = (HANDLE, HANDLE)


withClient :: FilePath -> (Client -> IO a) -> IO a
withClient name =
    bracket
        ( (,)
            <$> createFile (name <> "-up") gENERIC_WRITE 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing
            <*> createFile (name <> "-down") gENERIC_READ 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing
        )
        (\(up, down) -> closeHandle up >> closeHandle down)


clientWrite :: Client -> [Word8] -> IO ()
clientWrite (up, _) bytes = withArrayLen bytes \len ptr -> do
    n <- win32_WriteFile up (castPtr ptr) (fromIntegral len) Nothing
    n `shouldBe` fromIntegral len


clientRead :: Client -> Int -> IO [Word8]
clientRead (_, down) len = allocaBytes len \ptr -> do
    n <- win32_ReadFile down ptr (fromIntegral len) Nothing
    peekArray (fromIntegral n) (castPtr ptr)


-- | 現在の利用者の SID（@whoami /user@ の CSV の最後の欄）。
currentSid :: IO String
currentSid = do
    out <- readProcess "whoami" ["/user", "/fo", "csv", "/nh"] ""
    case reverse (splitOn (filter (`notElem` ['\r', '\n']) out)) of
        sid : _ | take 2 sid == "S-" -> pure sid
        _ -> fail ("unexpected whoami output: " <> out)
    where
        splitOn s = case break (== ',') s of
            (field, []) -> [unquote field]
            (field, _ : rest) -> unquote field : splitOn rest
        unquote = filter (/= '"')


{- | DACL が、この SID の利用者だけに許すものなら 'Nothing'、違えばその DACL。
Windows は、組込みの Administrator（RID 500）の SID を @LA@ と略して示す（CI の利用者がこれにあたる）。
-}
onlyFor :: String -> String -> Maybe String
onlyFor sid dacl
    | dacl `elem` ["D:P(A;;FA;;;" <> name <> ")" | name <- sid : ["LA" | "-500" `isSuffixOf` sid]] = Nothing
    | otherwise = Just dacl


-- | 同じ名前の口を、インスタンス数の上限なしで作ろうとする（別のプロセスの役）。
squat :: FilePath -> OpenMode -> IO HANDLE
squat name access = createNamedPipe name access (pIPE_TYPE_BYTE .|. pIPE_WAIT) pIPE_UNLIMITED_INSTANCES 512 512 0 Nothing


protection :: Spec
protection = do
    it "NFR-SEC-012 lets only the current user open either pipe" $
        withPipes \_ p -> do
            sid <- currentSid
            access <- pipeAccess p
            fmap (map (onlyFor sid)) access `shouldBe` Right [Nothing, Nothing]
    it "NFR-SEC-012 takes LA for the built-in Administrator only, and nobody else for the current user" do
        let
            admin = "S-1-5-21-1-2-3-500"
            user = "S-1-5-21-1-2-3-1001"
        map (onlyFor admin) ["D:P(A;;FA;;;LA)", "D:P(A;;FA;;;" <> admin <> ")"] `shouldBe` [Nothing, Nothing]
        for_ ["D:P(A;;FA;;;LA)", "D:P(A;;FA;;;WD)", "D:P(A;;FA;;;" <> user <> ")(A;;FA;;;WD)", "D:(A;;FA;;;" <> user <> ")"] \dacl ->
            onlyFor user dacl `shouldBe` Just dacl
    it "NFR-SEC-014 refuses a name someone else created first, so hushway cannot be led to them" $
        for_ [("-up", pIPE_ACCESS_INBOUND), ("-down", pIPE_ACCESS_OUTBOUND)] \(suffix, access) -> do
            name <- newPipeName
            bracket (squat (name <> suffix) access) closeHandle \_ -> do
                ours <- openPipes name
                for_ (either (const Nothing) Just ours) closePipes
                -- FILE_FLAG_FIRST_PIPE_INSTANCE による拒否（ERROR_ACCESS_DENIED）
                (suffix, either Just (const Nothing) ours) `shouldBe` (suffix, Just (PipeFailed 5))
    it "NFR-SEC-014 leaves no room for a second instance of its own pipes" $
        withPipes \name _ ->
            for_ [("-up", pIPE_ACCESS_INBOUND), ("-down", pIPE_ACCESS_OUTBOUND)] \(suffix, access) -> do
                second <- try @IOException (squat (name <> suffix) access)
                for_ (either (const Nothing) Just second) closeHandle
                (suffix, either (const True) (const False) second) `shouldBe` (suffix, True)

#else

-- | hushway の役。
type Client = Socket


withClient :: FilePath -> (Client -> IO a) -> IO a
withClient name = bracket (connected name) close


connected :: FilePath -> IO Socket
connected name = do
    s <- socket AF_UNIX Stream defaultProtocol
    s <$ connect s (SockAddrUnix name)


clientWrite :: Client -> [Word8] -> IO ()
clientWrite client = sendAll client . BS.pack


clientRead :: Client -> Int -> IO [Word8]
clientRead client len = BS.unpack <$> recv client len


protection :: Spec
protection = do
    it "NFR-SEC-012 lets only the current user enter the folder of the socket" $
        withPipes \_ p -> pipeAccess p `shouldReturn` Right ["700"]
    it "NFR-SEC-014 refuses a folder someone else created first, so hushway cannot be led to them" $ do
        name <- newPipeName
        bracket (createDirectory (takeDirectory name)) (const (removeDirectory (takeDirectory name))) \_ -> do
            ours <- openPipes name
            let
                Errno exists = eEXIST
            either Just (const Nothing) ours `shouldBe` Just (PipeFailed (fromIntegral exists))
    it "NFR-SEC-014 leaves nowhere for a second client to connect once it has accepted one" $
        withPipes \name p -> withClient name \_ -> do
            me <- getCurrentPid
            acceptPipes p me patience `shouldReturn` Right ()
            second <- try @IOException (connected name)
            either (const True) (const False) second `shouldBe` True
            doesPathExist (takeDirectory name) `shouldReturn` False
    it "NFR-SEC-012 leaves nothing behind when nobody connected" $ do
        name <- newPipeName
        openPipes name >>= either (expectationFailure . show) closePipes
        doesPathExist (takeDirectory name) `shouldReturn` False
#endif
