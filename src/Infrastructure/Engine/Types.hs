-- | エンジンの設定・出来事・受け渡しの口。
module Infrastructure.Engine.Types
    ( Authenticator (..)
    , unregistered
    , SyncHandler (..)
    , EvidencePiece (..)
    , noSync
    , EngineConfig (..)
    , EngineEvents (..)
    , Engine (..)
    , ScanOutcome (..)
    , uuidBytes'
    )
where

import Control.Concurrent.MVar (MVar)
import Data.ByteString (ByteString)
import Data.UUID.Types (UUID, toWords)
import Data.Word (Word64)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Pipe
import Query.NetworkPulse (ConnRole, EngineStop (..), Telemetry (..), TrustCheck)


-- | Peer の認証の署名と検証（設計書 9.9.4）。鍵は owl の中にだけある。
data Authenticator = Authenticator {
    -- 自分の証明（Exporter・自分の役割・相手が名乗る Peer ID に署名する）。出せなければ 'Nothing'
    authProve :: Exporter -> ConnRole -> UUID -> IO (Maybe ByteString)
    , authVerify :: Exporter -> ConnRole -> UUID -> ByteString -> IO Bool
    -- ^ 相手の証明を検証する
    , authPair :: UUID -> IO (Maybe ByteString)
    -- ^ 認証の後に相手へ渡すペアリングの値（9.10.3）。なければ 'Nothing'
    , authPaired :: UUID -> ByteString -> IO (Maybe ByteString)
    -- ^ 認証の後に相手から届いたペアリングの値。返した値は相手へ送り返す
    }


{- | Organization・Membership にまだ登録していない端末。証明を出さず（辞退する）、相手の証明も受け入れない。
正しくない相手を認証済みとして見せない。
-}
unregistered :: Authenticator
unregistered =
    Authenticator
        (\_ _ _ -> pure Nothing)
        (\_ _ _ _ -> pure False)
        (\_ -> pure Nothing)
        (\_ _ -> pure Nothing)


{- | 同期の受け渡し（9.11）。hushway は暗号化オブジェクト・告知・記録の挨拶と伝文だけを運び、
中身の検証・昇格・原本の提供は owl がここで行う。

要求には、必ず要求した相手を付ける。失効した相手には一覧・告知・原本・伝文を渡さず、
'Bool' で接続を切ることを知らせる（eyrie 設計書 11.5）。
-}
data SyncHandler = SyncHandler {
    -- 在庫のオブジェクト ID（照合を始めた相手。自端末の更新なら 'Nothing'）と、接続を切るか
    syncInventory :: Maybe UUID -> IO ([UUID], Bool)
    , -- 求めた相手・オブジェクト ID
      syncObject :: UUID -> UUID -> IO (Maybe (Bool, ByteString), Bool)
    , -- Manifest を求めた端末への答え（自端末の Manifest の seq とバイト列）と、接続を切るか
      syncManifest :: UUID -> IO (Maybe (Word64, ByteString), Bool)
    , -- 受け取ったオブジェクト（送った端末・オブジェクト ID・バイト列）。接続を切るか
      syncReceived :: UUID -> UUID -> ByteString -> IO Bool
    , syncReceivedManifest :: UUID -> ByteString -> IO Bool
    , -- 記録の挨拶が届いた（送った端末・挨拶）→ 返す伝文と、接続を切るか
      syncGreeting :: UUID -> ByteString -> IO ([ByteString], Bool)
    , -- 記録の伝文が届いた（送った端末・伝文）。接続を切るか
      syncParcel :: UUID -> ByteString -> IO Bool
    , -- 原本の要求（要求した端末・証憑 ID・位置）→ 区切りか拒否の理由
      syncEvidence :: UUID -> UUID -> Word64 -> IO (Either Word64 EvidencePiece)
    , -- 原本の区切りが届いた
      syncEvidenceChunk :: EvidencePiece -> IO ()
    , syncEvidenceFailed :: UUID -> UUID -> Word64 -> IO ()
    , -- 認証が済んだ相手へ送る記録の挨拶。送らなければ 'Nothing'
      syncAuthenticated :: UUID -> IO (Maybe ByteString)
    , -- 接続を切るべき相手（失効を取り込んだ端末）。定期的に尋ねる
      syncRevoked :: IO [UUID]
    , -- 自端末の更新の告知（番号と要約）。なければ 'Nothing'
      syncAnnouncement :: IO (Maybe (Word64, ByteString))
    , -- Discovery Lease の告知が届いた（送った端末・不透明な告知。検証は受け手）
      syncLeaseAnnounced :: UUID -> ByteString -> IO ()
    , -- やり取りで蓄積した注意（受け取る側・渡す側の両方）
      syncNotices :: IO [TrustCheck]
    , -- 正本が 'watchBook' の何巡の間変わっていないか。もう知らせなくてよければ 'True'
      syncSettled :: Int -> IO Bool
    , -- 受信を止めた後、すでに予約した始末と統合がすべて終わるまで待つ。
      syncDrain :: IO ()
    }


-- | 原本の区切り。転送鍵は EEK で包装し、区切りごとに ChunkHash を付ける（9.11.8）。
data EvidencePiece = EvidencePiece {
    piecePeer :: UUID
    , pieceEvidence :: UUID
    , pieceOffset :: Word64
    , pieceTotal :: Word64
    , pieceWrappedKey :: ByteString
    , pieceNonce :: ByteString
    , pieceCiphertext :: ByteString
    , pieceHash :: ByteString
    }
    deriving stock (Eq, Show)


noSync :: SyncHandler
noSync =
    SyncHandler
        (const (pure ([], False)))
        (\_ _ -> pure (Nothing, False))
        (const (pure (Nothing, False)))
        (\_ _ _ -> pure False)
        (\_ _ -> pure False)
        (\_ _ -> pure ([], False))
        (\_ _ -> pure False)
        (\_ _ _ -> pure (Left 1))
        (const (pure ()))
        (\_ _ _ -> pure ())
        (const (pure Nothing))
        (pure [])
        (pure Nothing)
        (\_ _ -> pure ())
        (pure [])
        (const (pure True))
        (pure ())


data EngineConfig = EngineConfig {
    engineExecutable :: FilePath
    , enginePeer :: UUID
    , engineListen :: Address
    , engineDial :: [Address]
    , engineAuthenticator :: Authenticator
    , engineDiscovery :: Discovery
    , engineSync :: SyncHandler
    }


data EngineEvents = EngineEvents {
    onTelemetry :: Telemetry -> IO ()
    , onStopped :: EngineStop -> IO ()
    }


-- | 動いている hushway（起動し直したら次の hushway）への指示の口と、最後に告知した内容。
data Engine = Engine {
    engineCurrent :: MVar (Maybe Pipes)
    , engineLatest :: MVar (Maybe (Word64, ByteString))
    , engineLeases :: MVar [ByteString]
    -- ^ 最後に告知した Discovery Lease
    , engineGivenUp :: MVar EngineStop
    , engineScans :: MVar (Word64, Map.Map Word64 (MVar ScanOutcome, [ScanCandidate]))
    -- ^ 走査の要求番号と、応答を待つ場所（候補は分割して届く）
    }


-- | 保存先の走査の結果。失敗は空の候補とは区別する。
data ScanOutcome
    = ScanDone [ScanCandidate] Word64 Bool
    | ScanFailed ScanFailure
    deriving stock (Eq, Show)


uuidBytes' :: UUID -> ByteString
uuidBytes' = BS.pack . uuidWords
    where
        uuidWords u =
            let
                (a, b, c, d) = toWords u
            in
                concatMap wordBytes [a, b, c, d]
        wordBytes w =
            [ fromIntegral (w `div` 16777216)
            , fromIntegral (w `div` 65536)
            , fromIntegral (w `div` 256)
            , fromIntegral w
            ]
