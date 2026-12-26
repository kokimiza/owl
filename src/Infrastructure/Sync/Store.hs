{- | 同期で受け取ったオブジェクトの Quarantine・検証・正本への昇格（設計書 9.11.3・9.11.4・9.11.6）。

受信した暗号化オブジェクトはまず @.owl/quarantine/@ に置き、Haskell が
形式・帳簿・復号・正規化・署名・Membership・スキーマ・Tx DAG・ドメインを検証してから
正本（@store/objects/@）へ移す。失敗したものは理由とともに残し、正本には入れない。
親や Membership の Tx がまだ届いていないものは待ち、届いたときに再び検証する。
-}
module Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , isWaiting
    , Promotion (..)
    , quarantineDir
    , attestationsDir
    , receiveObject
    , promoteQuarantine
    , listQuarantine
    , discardQuarantine
    , syncInventory
    , syncObjectBytes
    , oversizedObjects
    , manifestReply
    , receiveManifestReply
    , ownManifestBytes
    , receiveManifest
    , mergeIfPossible
    , mergeInTurn
    , syncConflicts
    , resolveConflict
    , ResolveFailure (..)
    , attestationFor
    )
where

import Infrastructure.Sync.Store.Inventory
import Infrastructure.Sync.Store.Merge
import Infrastructure.Sync.Store.Promote
import Infrastructure.Sync.Store.Quarantine
import Infrastructure.Sync.Store.Receive
import Infrastructure.Sync.Store.Resolve

