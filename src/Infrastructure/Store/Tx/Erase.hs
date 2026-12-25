{-# LANGUAGE MultiWayIf #-}

-- | 宣言された値を保存オブジェクトから消す（9.15.3）。
module Infrastructure.Store.Tx.Erase
    ( eraseDeclared
    , eraseDeclaredLocked
    )
where

import Control.Monad (filterM, when)
import Data.Foldable (for_)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, removePathForcibly)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Layout
import Infrastructure.Store.Object (objectPath, withoutValues)
import Infrastructure.Store.Pack (rewritePacks)
import Infrastructure.Store.Tx.Load
import Infrastructure.Store.Tx.Stored


{- | 抹消を宣言した値を、この端末のファイルから消す（9.15.3）。消した Tx の数を返す。

同じオブジェクトがばらのファイルと Pack の両方にあれば、両方から消す。
ファイルごとに原子的に置き換え、途中で止まっても宣言は残っているので、次に開いたときに残りを消す。
値を写した派生データ（状態キャッシュ・検索用 Index）も消す。
-}
eraseDeclared :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclared keys root peer = guarded (withLock root peer (eraseDeclaredLocked keys root peer))


-- | 'eraseDeclared' のロックの中の処理。
eraseDeclaredLocked :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclaredLocked keys root peer =
    loadBook keys root peer >>= \case
        Left e -> pure (Left e)
        Right stored
            | Just book <- storedBookId stored
            , pending@(_ : _) <- pendingErasures stored -> do
                let
                    targets = Map.fromList [(stxObject tx, slots) | (tx, slots) <- pending]
                    erase objectId bytes =
                        withoutValues keys peer book (Map.findWithDefault Set.empty objectId targets) bytes
                            >>= either fail pure
                loose <- filterM (doesFileExist . objectPath root) (Map.keys targets)
                -- 先に Pack から消す。読込はばらのファイルを優先するので、逆の順で止まると、Pack に残った値を見つけられない。
                -- ばらのファイルがあるオブジェクトは Pack から除く（ばらの方を次に消す）
                rewritePacks root (Map.keys targets) \objectId bytes ->
                    if objectId `elem` loose then pure Nothing else Just . LBS.toStrict <$> erase objectId bytes
                for_ loose \objectId -> do
                    let
                        file = objectPath root objectId
                    readStrict file >>= erase objectId >>= writeDurably root True file
                exists <- doesDirectoryExist (cacheDir root)
                when exists (removePathForcibly (cacheDir root))
                pure (Right (length pending))
            | otherwise -> pure (Right 0)
