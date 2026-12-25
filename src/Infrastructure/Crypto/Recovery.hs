-- | 24 語の復旧コードと、組織ルート・版付きの DEK/EEK の復旧パッケージ。
module Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , displayRecoveryCode
    , recoveryWords
    , codeWord
    , initializeKeys
    , recoverKeys
    , rotateKeys
    , verifyRecoveryPackage
    )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.PubKey.Curve25519 qualified as X
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA

import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery.Code
import Infrastructure.Crypto.Recovery.Package
import Infrastructure.Crypto.Recovery.Slot


initializeKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> IO (Either String ByteString)
initializeKeys keys repo peer (RecoveryCode code) = runExceptT do
    root <- liftIO Ed.generateSecretKey
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    dek <- liftIO (getRandomBytes 32)
    eek <- liftIO (getRandomBytes 32)
    package <- ExceptT (sealPackage repo peer signer code (BA.convert root) [(dek, eek)])
    traverse_
        (uncurry (saveSlot keys repo peer))
        [ (RootKey, BA.convert root)
        , (SigningKey, BA.convert signer)
        , (ExchangeKey, BA.convert exchange)
        , (DataKey 1, dek)
        , (EvidenceKey 1, eek)
        , (TrustedSigner peer 1, BA.convert (Ed.toPublic signer))
        ]
    pure package


recoverKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Either String ())
recoverKeys keys repo newPeer (RecoveryCode code) package = runExceptT do
    Package oldPeer root publicBytes versions <- ExceptT (pure (openPackage repo code package))
    when (oldPeer == newPeer) (throwError "復旧には新しい端末 ID が必要")
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    traverse_
        (uncurry (saveSlot keys repo newPeer))
        ( [ (RootKey, root)
          , (TrustedSigner oldPeer 1, publicBytes)
          , (SigningKey, BA.convert signer)
          , (ExchangeKey, BA.convert exchange)
          , (TrustedSigner newPeer 1, BA.convert (Ed.toPublic signer))
          ]
            <> concat
                [ [(DataKey v, dek), (EvidenceKey v, eek)]
                | (v, (dek, eek)) <- zip [1 ..] versions
                ]
        )


{- | DEK/EEK の新しい版を作り、復旧パッケージを作り直す（9.8.4・9.8.5）。
復旧コードで既存のパッケージを開けることと、この端末の鍵がパッケージと一致することを確かめてから進める。
途中で中断して新しい版の鍵だけが登録されていた場合は、それを再利用して同じ更新をやり直せる。
古い版の鍵は消さない（古いオブジェクトを読むため）。
-}
rotateKeys
    :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Either String (Word32, ByteString))
rotateKeys keys repo peer (RecoveryCode code) package = runExceptT do
    Package _ root _ versions <- ExceptT (pure (openPackage repo code package))
    signerSeed <- requiredSlot keys repo peer SigningKey
    signer <- ExceptT (pure (checked (Ed.secretKey signerSeed)))
    heldRoot <- requiredSlot keys repo peer RootKey
    unless (BA.constEq heldRoot root) (throwError "この端末の Organization Root 鍵が復旧パッケージと違う")
    for_ (zip [1 ..] versions) \(v, (dek, eek)) -> do
        heldDek <- requiredSlot keys repo peer (DataKey v)
        heldEek <- requiredSlot keys repo peer (EvidenceKey v)
        unless
            (BA.constEq heldDek dek && BA.constEq heldEek eek)
            (throwError "この端末のデータ鍵が復旧パッケージと違う")
    let
        next = fromIntegral (length versions) + 1
    dek <- freshSlot keys repo peer (DataKey next)
    eek <- freshSlot keys repo peer (EvidenceKey next)
    renewed <- ExceptT (sealPackage repo peer signer code root (versions <> [(dek, eek)]))
    pure (next, renewed)


-- | 復旧コードがパッケージを開け、この端末の鍵と一致すれば、パッケージの最新のデータ鍵の版を返す（鍵は変えない）。
verifyRecoveryPackage
    :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Maybe Word32)
verifyRecoveryPackage keys repo peer (RecoveryCode code) package =
    case openPackage repo code package of
        Left _ -> pure Nothing
        Right (Package _ root _ versions) -> do
            heldRoot <- readKey keys repo peer RootKey
            held <- traverse heldVersion (zip [1 ..] versions)
            pure (if same heldRoot root && and held then Just (fromIntegral (length versions)) else Nothing)
    where
        same held expected = case held of
            Right (Just bytes) -> BA.constEq bytes expected
            _ -> False
        heldVersion (v, (dek, eek)) = do
            heldDek <- readKey keys repo peer (DataKey v)
            heldEek <- readKey keys repo peer (EvidenceKey v)
            pure (same heldDek dek && same heldEek eek)
