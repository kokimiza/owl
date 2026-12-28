{- | owl と hushway の IPC のメッセージ（設計書 9.9.3・9.9.4、@proto/owl/ipc/v1/ipc.proto@）。

hushway からの値は信頼できない入力として、長さ・型・版・識別子を確かめてから型付きの値にする（NFR-SEC-014）。
符号化は @proto/owl/ipc/v1/vectors.txt@ の例で Rust の実装と一致することを確かめる。
Exporter の値は認証の署名のためだけに持ち、'Show' でも中身を出さない。
-}
module Infrastructure.Ipc.Message
    ( protocolVersion
    , maxMessage
    , tokenLength
    , proofLimit
    , pairPayloadLimit
    , Address
    , addressIp
    , addressPort
    , mkAddress
    , parseAddress
    , renderAddress
    , unspecifiedFor
    , anyIpv4
    , Exporter
    , exporterBytes
    , Discovery (..)
    , ToEngine (..)
    , FromEngine (..)
    , ScanCandidate (..)
    , ScanFailure (..)
    , encodeToEngine
    , decodeFromEngine
    , framed
    , frameLength
    )
where

import Infrastructure.Ipc.Message.Address
import Infrastructure.Ipc.Message.FromEngine
import Infrastructure.Ipc.Message.ToEngine
import Infrastructure.Ipc.Message.Wire

