-- | 署名付きオブジェクトの Envelope（9.2.2）。署名者の信頼鍵は呼び出し側から受け取る。
module Infrastructure.Crypto.Envelope
    ( Header (..)
    , encryptObject
    , replaceValues
    , Contents (..)
    , OpenedObject (..)
    , Inspected
    , inspectedHeader
    , inspectEnvelope
    , openObject
    , openInspected
    , authenticateObject
    , inspectHeader
    )
where

import Infrastructure.Crypto.Envelope.Header
import Infrastructure.Crypto.Envelope.Open
import Infrastructure.Crypto.Envelope.Seal

