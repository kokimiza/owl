{-# LANGUAGE CPP #-}

{- | owl と hushway をつなぐ IPC の口（設計書 9.9.3）。

Windows では向きごとに 1 本、計 2 本の Named Pipe を owl が作る：@<名前>-up@（hushway → owl）と
@<名前>-down@（owl → hushway）。同期の入出力は 1 本の口では読み書きが互いを待つため、向きを分ける。

* アクセス制御：現在のユーザーの SID だけに許す DACL（@D:P(A;;GA;;;<SID>)@）。
* 先取りの防止：@FILE_FLAG_FIRST_PIPE_INSTANCE@ と最大 1 インスタンス。リモートからの接続は拒否する。
* 接続した相手の確認：@GetNamedPipeClientProcessId@ が起動した hushway の PID と一致しなければ拒否する。

Unix では Unix Domain Socket を 1 本使う。ソケットは読み書きが互いを待たないので、向きを分けない。

* アクセス制御：この口だけのためのフォルダ（権限 0700）を作り、その中に置く。
* 先取りの防止：フォルダが既にあれば作るのを諦める。
* 接続した相手の確認：OS が示す相手の PID（Linux は @SO_PEERCRED@、macOS は @LOCAL_PEERPID@）を照合する。
* 1 接続：受け入れたら待受とフォルダをすぐに消し、二つ目の接続の行き先をなくす。
-}
module Infrastructure.Ipc.Pipe
    ( Pipes
    , PipeError (..)
    , newPipeName
    , openPipes
    , acceptPipes
    , readMessage
    , writeMessage
    , closePipes
    , pipeAccess
    )
where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar
import Control.Exception (IOException, bracket, mask_, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.Process (Pid)

import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.UUID.Types qualified as UUID

import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Ipc.Message (frameLength, framed)


#if defined(mingw32_HOST_OS)
import Control.Exception (finally)
import Data.Bits ((.|.))
import Data.IORef (newIORef, readIORef, writeIORef)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek, pokeByteOff)
import System.Win32.File
    ( closeHandle
    , createFile
    , fILE_ATTRIBUTE_NORMAL
    , gENERIC_READ
    , gENERIC_WRITE
    , oPEN_EXISTING
    )
import System.Win32.NamedPipes
    ( pIPE_ACCESS_INBOUND
    , pIPE_ACCESS_OUTBOUND
    , pIPE_READMODE_BYTE
    , pIPE_REJECT_REMOTE_CLIENTS
    , pIPE_TYPE_BYTE
    , pIPE_WAIT
    )
import System.Win32.Process (getCurrentProcess)
import System.Win32.Types (BOOL, DWORD, HANDLE, getLastError, iNVALID_HANDLE_VALUE)
#else
import Control.Exception (onException)
import Data.Bits ((.&.))
import Foreign.C.Error (Errno (..), eCONNRESET, eNOTCONN)
import GHC.IO.Exception (ioe_errno)
import Network.Socket
import Numeric (showOct)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Directory (createDirectory, removeDirectory)
import System.Posix.Files (fileMode, getFileStatus, removeLink)
#endif


data PipeError
    = -- | 口を作れない・読み書きできない（OS のエラーコード）
      PipeFailed Word32
    | -- | 起動した hushway でない相手が接続した
      WrongClient
    | -- | 接続を待つのを諦めた（時間切れ・子プロセスの終了）
      AcceptGaveUp
    | -- | メッセージの途中で閉じた、または長さが上限を超えた
      BrokenFrame
    deriving stock (Eq, Show)


-- * メッセージの読み書き（OS によらない）


-- | 次のメッセージ。相手がメッセージの境目で閉じたら 'Nothing'。
readMessage :: Pipes -> IO (Either PipeError (Maybe ByteString))
readMessage p =
    readExact p 4 >>= \case
        Left e -> pure (Left e)
        Right Nothing -> pure (Right Nothing)
        Right (Just header) -> case frameLength header of
            Nothing -> pure (Left BrokenFrame)
            Just 0 -> pure (Right (Just BS.empty))
            Just n -> (>>= maybe (Left BrokenFrame) (Right . Just)) <$> readExact p n


-- | メッセージを書く（複数のスレッドから呼んでも混ざらない）。
writeMessage :: Pipes -> ByteString -> IO (Either PipeError ())
writeMessage p body = case framed body of
    Nothing -> pure (Left BrokenFrame)
    Just frame -> withMVar (pipesWrite p) \_ -> writeAll frame
    where
        writeAll b
            | BS.null b = pure (Right ())
            | otherwise =
                BSU.unsafeUseAsCStringLen b (\(ptr, len) -> writeSome p (castPtr ptr) len)
                    >>= either (pure . Left) (writeAll . (`BS.drop` b))


-- | @n@ バイトを読む。最初の 1 バイトの前に閉じたら @Right Nothing@、途中なら 'BrokenFrame'。
readExact :: Pipes -> Int -> IO (Either PipeError (Maybe ByteString))
readExact p n = do
    (bytes, failure) <- BSI.createUptoN' n \buf -> go buf 0
    pure case failure of
        Just e -> Left e
        Nothing
            | BS.length bytes == n -> Right (Just bytes)
            | BS.null bytes -> Right Nothing
            | otherwise -> Left BrokenFrame
    where
        go buf off
            | off >= n = pure (off, Nothing)
            | otherwise =
                readSome p (buf `plusPtr` off) (n - off) >>= \case
                    Left e -> pure (off, Just e)
                    Right 0 -> pure (off, Nothing)
                    Right k -> go buf (off + k)


-- * OS ごとの口

--
-- 'newPipeName'（使い捨ての名前）・'openPipes'・'acceptPipes'・'closePipes' と、一度の読み書き
-- （'readSome'・'writeSome'。読めた・書けたバイト数。読み取りの 0 は相手が閉じたこと）。

#if defined(mingw32_HOST_OS)

data Pipes = Pipes
    { pipesName :: FilePath
    , pipesUp :: HANDLE
    , pipesDown :: HANDLE
    , pipesWrite :: MVar ()
    }


newPipeName :: IO FilePath
newPipeName = (\supply -> "\\\\.\\pipe\\owl-" <> UUID.toString (supply 0)) <$> newIdSupply


-- | 2 本の口を作る。@name@ は @\\.\pipe\…@ の形。
openPipes :: FilePath -> IO (Either PipeError Pipes)
openPipes name =
    withOwnerOnly \attributes ->
        create (name <> "-up") pIPE_ACCESS_INBOUND attributes >>= \case
            Left e -> pure (Left e)
            Right up ->
                create (name <> "-down") pIPE_ACCESS_OUTBOUND attributes >>= \case
                    Left e -> closeHandle up >> pure (Left e)
                    Right down -> Right . Pipes name up down <$> newMVar ()
    where
        create path access attributes = withCWString path \cpath -> do
            h <-
                c_CreateNamedPipeW
                    cpath
                    (access .|. fileFlagFirstPipeInstance)
                    (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_WAIT .|. pIPE_REJECT_REMOTE_CLIENTS)
                    1
                    bufferSize
                    bufferSize
                    0
                    attributes
            if h == iNVALID_HANDLE_VALUE then Left . PipeFailed <$> getLastError else pure (Right h)


{- | hushway（PID @pid@）の接続を待つ。@giveUp@ が戻ったら諦める（時間切れ・子プロセスの終了など）。
相手の PID が違えば 'WrongClient'。諦めるときは自分で接続して待ちを解き、その接続も拒否する。
-}
acceptPipes :: Pipes -> Pid -> IO () -> IO (Either PipeError ())
acceptPipes p pid giveUp = do
    gaveUp <- newIORef False
    bracket (forkIO (giveUp >> writeIORef gaveUp True >> unblock)) killThread \_ -> do
        result <- acceptOne (pipesUp p) >>= either (pure . Left) (const (acceptOne (pipesDown p)))
        late <- readIORef gaveUp
        pure (if late then Left AcceptGaveUp else result)
    where
        acceptOne h = do
            connected <- c_ConnectNamedPipe h nullPtr
            code <- if connected then pure 0 else getLastError
            if connected || code == errorPipeConnected
                then do
                    client <- clientProcess h
                    pure case client of
                        Just c | c == pid -> Right ()
                        _ -> Left WrongClient
                else pure (Left (PipeFailed code))
        clientProcess h = alloca \out -> do
            ok <- c_GetNamedPipeClientProcessId h out
            if ok then Just <$> peek out else pure Nothing
        unblock = traverse_ touch [(pipesName p <> "-up", gENERIC_WRITE), (pipesName p <> "-down", gENERIC_READ)]
        touch (path, access) =
            void (try @IOException (createFile path access 0 Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing >>= closeHandle))


readSome :: Pipes -> Ptr Word8 -> Int -> IO (Either PipeError Int)
readSome p buf n = alloca \readCount -> do
    ok <- c_ReadFile (pipesUp p) (castPtr buf) (fromIntegral n) readCount nullPtr
    if ok
        then Right . fromIntegral <$> peek readCount
        else (\code -> if code == errorBrokenPipe then Right 0 else Left (PipeFailed code)) <$> getLastError


writeSome :: Pipes -> Ptr Word8 -> Int -> IO (Either PipeError Int)
writeSome p buf n = alloca \written -> do
    ok <- c_WriteFile (pipesDown p) (castPtr buf) (fromIntegral n) written nullPtr
    if ok then Right . fromIntegral <$> peek written else Left . PipeFailed <$> getLastError


-- | 2 本の口に実際に付いている DACL（SDDL の文字列）。アクセス制御の確認に使う。
pipeAccess :: Pipes -> IO (Either PipeError [String])
pipeAccess p = fmap sequence (mapM dacl [pipesUp p, pipesDown p])
    where
        dacl h = alloca \descriptorOut -> do
            code <-
                c_GetSecurityInfo h seKernelObject daclSecurityInformation nullPtr nullPtr nullPtr nullPtr descriptorOut
            if code /= 0
                then pure (Left (PipeFailed code))
                else do
                    descriptor <- peek descriptorOut
                    (`finally` c_LocalFree descriptor) $ alloca \textOut -> do
                        ok <- c_ConvertSecurityDescriptorToStringSecurityDescriptorW descriptor 1 daclSecurityInformation textOut nullPtr
                        if not ok
                            then Left . PipeFailed <$> getLastError
                            else do
                                text <- peek textOut
                                Right <$> peekCWString text `finally` c_LocalFree (castPtr text)


{- | 口を閉じる。読み込み中のスレッドがあれば、先に hushway を止めて読み込みを終わらせてから呼ぶ
（同期の入出力の途中で閉じると、閉じる側が待たされる）。
-}
closePipes :: Pipes -> IO ()
closePipes p = mask_ (closeHandle (pipesUp p) `finally` closeHandle (pipesDown p))


-- | 現在のユーザーの SID だけにすべてのアクセスを許すセキュリティ属性で @action@ を行う。
withOwnerOnly :: (Ptr () -> IO (Either PipeError a)) -> IO (Either PipeError a)
withOwnerOnly action =
    currentUserSid >>= \case
        Left e -> pure (Left e)
        Right sid -> withCWString ("D:P(A;;GA;;;" <> sid <> ")") \sddl -> alloca \descriptorOut -> do
            ok <- c_ConvertStringSecurityDescriptorToSecurityDescriptorW sddl 1 descriptorOut nullPtr
            if not ok
                then Left . PipeFailed <$> getLastError
                else do
                    descriptor <- peek descriptorOut
                    (`finally` c_LocalFree descriptor) $ allocaBytes 24 \attributes -> do
                        -- SECURITY_ATTRIBUTES（x64）：nLength・lpSecurityDescriptor・bInheritHandle
                        pokeByteOff attributes 0 (24 :: Word32)
                        pokeByteOff attributes 8 descriptor
                        pokeByteOff attributes 16 (0 :: Word32)
                        action attributes


currentUserSid :: IO (Either PipeError String)
currentUserSid = do
    process <- getCurrentProcess
    alloca \tokenOut ->
        c_OpenProcessToken process tokenQuery tokenOut `orFail` do
            token <- peek tokenOut
            (`finally` closeHandle token) $ alloca \needed -> do
                _ <- c_GetTokenInformation token tokenUser nullPtr 0 needed
                size <- peek needed
                allocaBytes (fromIntegral size) \info ->
                    c_GetTokenInformation token tokenUser info size needed `orFail` do
                        -- TOKEN_USER の先頭は SID_AND_ATTRIBUTES の Sid（ポインタ）
                        sid <- peek (castPtr info)
                        alloca \textOut ->
                            c_ConvertSidToStringSidW sid textOut `orFail` do
                                text <- peek textOut
                                Right <$> peekCWString text `finally` c_LocalFree (castPtr text)
    where
        orFail call next = call >>= \ok -> if ok then next else Left . PipeFailed <$> getLastError


bufferSize :: DWORD
bufferSize = 64 * 1024


fileFlagFirstPipeInstance :: DWORD
fileFlagFirstPipeInstance = 0x00080000


tokenQuery :: DWORD
tokenQuery = 0x8


tokenUser :: DWORD
tokenUser = 1


-- | SE_KERNEL_OBJECT（Named Pipe を含む）と DACL_SECURITY_INFORMATION。
seKernelObject, daclSecurityInformation :: DWORD
seKernelObject = 6
daclSecurityInformation = 4


errorBrokenPipe, errorPipeConnected :: DWORD
errorBrokenPipe = 109
errorPipeConnected = 535


-- 待つ呼び出しは safe にする（他の Haskell のスレッドを止めない）
foreign import ccall unsafe "windows.h CreateNamedPipeW"
    c_CreateNamedPipeW :: CWString -> DWORD -> DWORD -> DWORD -> DWORD -> DWORD -> DWORD -> Ptr () -> IO HANDLE

foreign import ccall safe "windows.h ConnectNamedPipe"
    c_ConnectNamedPipe :: HANDLE -> Ptr () -> IO BOOL

foreign import ccall safe "windows.h ReadFile"
    c_ReadFile :: HANDLE -> Ptr () -> DWORD -> Ptr DWORD -> Ptr () -> IO BOOL

foreign import ccall safe "windows.h WriteFile"
    c_WriteFile :: HANDLE -> Ptr () -> DWORD -> Ptr DWORD -> Ptr () -> IO BOOL

foreign import ccall unsafe "windows.h GetNamedPipeClientProcessId"
    c_GetNamedPipeClientProcessId :: HANDLE -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "windows.h OpenProcessToken"
    c_OpenProcessToken :: HANDLE -> DWORD -> Ptr HANDLE -> IO BOOL

foreign import ccall unsafe "windows.h GetTokenInformation"
    c_GetTokenInformation :: HANDLE -> DWORD -> Ptr () -> DWORD -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "sddl.h ConvertSidToStringSidW"
    c_ConvertSidToStringSidW :: Ptr () -> Ptr CWString -> IO BOOL

foreign import ccall unsafe "sddl.h ConvertStringSecurityDescriptorToSecurityDescriptorW"
    c_ConvertStringSecurityDescriptorToSecurityDescriptorW :: CWString -> DWORD -> Ptr (Ptr ()) -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "aclapi.h GetSecurityInfo"
    c_GetSecurityInfo
        :: HANDLE -> DWORD -> DWORD -> Ptr () -> Ptr () -> Ptr () -> Ptr () -> Ptr (Ptr ()) -> IO DWORD

foreign import ccall unsafe "sddl.h ConvertSecurityDescriptorToStringSecurityDescriptorW"
    c_ConvertSecurityDescriptorToStringSecurityDescriptorW
        :: Ptr () -> DWORD -> DWORD -> Ptr CWString -> Ptr DWORD -> IO BOOL

foreign import ccall unsafe "windows.h LocalFree"
    c_LocalFree :: Ptr () -> IO (Ptr ())

#else

data Pipes = Pipes
    { pipesName :: FilePath
    , pipesListener :: Socket
    , pipesPeer :: MVar (Maybe Socket)
    , pipesWrite :: MVar ()
    }


{- | ソケットのパスには短い上限（macOS は 104 バイト、Linux は 108 バイト）があるので、
帳簿のフォルダや @TMPDIR@ ではなく、必ず短い @/tmp@ の下に置く。
-}
newPipeName :: IO FilePath
newPipeName = (\supply -> "/tmp" </> ("owl-" <> UUID.toString (supply 0)) </> "ipc") <$> newIdSupply


-- | 自分だけが入れるフォルダを新しく作り、その中のソケットで待ち受ける。
openPipes :: FilePath -> IO (Either PipeError Pipes)
openPipes name = attempt do
    createDirectory folder 0o700
    listening `onException` removeDirectory folder
    where
        folder = takeDirectory name
        listening = mask_ do
            listener <- socket AF_UNIX Stream defaultProtocol
            (`onException` close listener) do
                -- hushway に引き継がせない
                withFdSocket listener setCloseOnExecIfNeeded
                bind listener (SockAddrUnix name)
                listen listener 1
                Pipes name listener <$> newMVar Nothing <*> newMVar ()


-- | hushway（PID @pid@）の接続を待つ。@giveUp@ が戻ったら諦める。相手の PID が違えば 'WrongClient'。
acceptPipes :: Pipes -> Pid -> IO () -> IO (Either PipeError ())
acceptPipes p pid giveUp = do
    result <- newEmptyMVar
    bracket
        (traverse (forkIO . (>>= void . tryPutMVar result)) [Left AcceptGaveUp <$ giveUp, acceptOne])
        (traverse_ killThread)
        \_ -> takeMVar result
    where
        acceptOne =
            (>>= \client -> if client == Just pid then Right () else Left WrongClient) <$> attempt do
                -- 受け入れた接続は、止められても 'closePipes' が閉じられるように必ず記録する
                peer <- mask_ do
                    (peer, _) <- accept (pipesListener p)
                    peer <$ swapMVar (pipesPeer p) (Just peer)
                stopListening p
                peerProcess peer


-- | 接続した相手の PID。OS が示せなければ 'Nothing'（受け入れない）。
peerProcess :: Socket -> IO (Maybe Pid)
#if defined(linux_HOST_OS)
peerProcess s = (\(pid, _, _) -> fromIntegral <$> pid) <$> getPeerCredential s
#elif defined(darwin_HOST_OS)
-- SOL_LOCAL と LOCAL_PEERPID（sys/un.h）
peerProcess s = Just . fromIntegral <$> getSocketOption s (SockOpt 0 2)
#else
peerProcess _ = pure Nothing
#endif


readSome :: Pipes -> Ptr Word8 -> Int -> IO (Either PipeError Int)
readSome p buf n = closedAsEnd <$> withPeer p \s -> recvBuf s buf n
    where
        -- 相手が読み残して終わると、終わりではなくリセットとして届く
        closedAsEnd = \case
            Left (PipeFailed code) | code == errorCode eCONNRESET -> Right 0
            r -> r


writeSome :: Pipes -> Ptr Word8 -> Int -> IO (Either PipeError Int)
writeSome p buf n = withPeer p \s -> sendBuf s buf n


-- | フォルダに実際に付いている権限（8 進）。アクセス制御の確認に使う。
pipeAccess :: Pipes -> IO (Either PipeError [String])
pipeAccess p = attempt ((: []) . (`showOct` "") . (.&. 0o777) . fileMode <$> getFileStatus (takeDirectory (pipesName p)))


closePipes :: Pipes -> IO ()
closePipes p = mask_ do
    stopListening p
    swapMVar (pipesPeer p) Nothing >>= traverse_ close


-- | 待受をやめ、ソケットとそのフォルダを消す（既に消していれば何もしない）。
stopListening :: Pipes -> IO ()
stopListening p = do
    close (pipesListener p)
    traverse_ attempt [removeLink (pipesName p), removeDirectory (takeDirectory (pipesName p))]


withPeer :: Pipes -> (Socket -> IO a) -> IO (Either PipeError a)
withPeer p use = readMVar (pipesPeer p) >>= maybe (pure (Left (PipeFailed (errorCode eNOTCONN)))) (attempt . use)


attempt :: IO a -> IO (Either PipeError a)
attempt action = either (Left . PipeFailed . maybe 0 fromIntegral . ioe_errno) Right <$> try @IOException action


errorCode :: Errno -> Word32
errorCode (Errno code) = fromIntegral code

#endif
