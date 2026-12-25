-- | 原本の取込・照合・提示の IO。正本への更新は必ず runUseCase を通す。
module Infrastructure.Originals
    ( OriginalError (..)
    , StorageError (..)
    , Search (..)
    , IndexStatus (..)
    , registerDisk
    , registerNas
    , registerS3
    , putOriginalToS3
    , recordDiscoveredLocation
    , importOriginal
    , searchOriginals
    , rebuildIndex
    , verifyOriginals
    , verifySelected
    , exportOriginals
    , Redaction (..)
    , redactOriginalFile
    , checkOriginals
    , defaultDisk
    , readLocalOriginal
    , recordFetchedOriginalFile
    )
where

import Infrastructure.Originals.Export
import Infrastructure.Originals.Import
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Provider
import Infrastructure.Originals.Read
import Infrastructure.Originals.Redact
import Infrastructure.Originals.Verify
import Infrastructure.Storage.Local
import Infrastructure.Store.SearchIndex
import Query.EvidenceSearch

