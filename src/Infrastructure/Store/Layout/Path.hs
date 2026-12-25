-- | 帳簿ディレクトリの中のフォルダ（設計書 9.1.1）。
module Infrastructure.Store.Layout.Path
    ( storeDir
    , objectsDir
    , packsDir
    , manifestsDir
    , localDir
    , lockDir
    , tmpDir
    , stateDir
    , runDir
    , cacheDir
    , sandboxesDir
    )
where

import System.FilePath ((</>))


storeDir
    , objectsDir
    , packsDir
    , manifestsDir
    , localDir
    , lockDir
    , tmpDir
    , stateDir
    , runDir
    , cacheDir
    , sandboxesDir
        :: FilePath -> FilePath
storeDir root = root </> "store"
objectsDir root = storeDir root </> "objects"
packsDir root = storeDir root </> "packs"
manifestsDir root = storeDir root </> "manifests"
localDir root = root </> ".owl"
lockDir root = localDir root </> "lock"
tmpDir root = localDir root </> "tmp"
stateDir root = localDir root </> "state"
runDir root = localDir root </> "run"
cacheDir root = localDir root </> "cache"
sandboxesDir root = localDir root </> "sandbox"
