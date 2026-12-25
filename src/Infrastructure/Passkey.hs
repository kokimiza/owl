{- | 利用者の本人確認（6.25.8・6.25.10、DEC-036）。hasskey を使う唯一の入口。

組織の RP ID は組織の識別子から導く（6.25.1）。正本にある識別子なので、
すべての端末が同じ値を得る。hasskey の realm ファイルは使わない。

本人確認の通信は hushway に担わせない。鍵と判断を Haskell の外に出さないためである。
検証の結果は 'PasskeyAssertion' という事実としてドメインに渡し、
作れるのは署名を実際に検証したここだけである。
-}
module Infrastructure.Passkey
    ( organizationRPId
    , PasskeyFailure (..)
    , PasskeyProblem (..)
    , passkeyProblem
    , digestChallenge
    , storedCredentialFor
    , newCredentialFrom
    , verifyEvidenceAssertion
    , verifyApprovalEvidence
    , verifyProofAssertions
    , registerPasskey
    , authenticatePasskey
    , authenticateStoredCredential
    )
where

import Infrastructure.Passkey.Ceremony
import Infrastructure.Passkey.Credential
import Infrastructure.Passkey.Failure
import Infrastructure.Passkey.Verify

