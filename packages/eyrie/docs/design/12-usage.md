# 公開API案の付表　OWLの依存箇所

[設計案に戻る](12-public-api.md)

基準は `8526cd84`。全追跡対象の Haskell ファイルから eyrie 本体を除き、`import Eyrie`（修飾・試験用を含む）がある 71 ファイルを列挙した。リンクは基準時の最初の import。`owl.cabal` の本体・試験・計測と `eyrie-comparison.cabal` が対象。app からの直接依存はない。

名前欄はローカルの GHC の `Eyrie.hi` 公開名と、コメント・文字列・import を除いたソースの語の積集合。明示 import だけならその宣言でも絞った。同名の局所変数や別型が混ざり得るため移行の検索用とし、型解決の証明には使わない。試験専用の補助名は含めない。移行先は主な責任で分類した。複数にまたがる箇所の分割は本文の表に従う。

## 本体

| ファイル | 主な責任 | 公開名の候補 |
|---|---|---|
| [src/Infrastructure/Codec/Compact.hs](../../../../src/Infrastructure/Codec/Compact.hs#L35) | 値と符号化 | `CommitId` `DigestName` `Reading` `ValueRef` `commitId` `commitIdBytes` `digestName` |
| [src/Infrastructure/Codec/Document.hs](../../../../src/Infrastructure/Codec/Document.hs#L23) | 値と符号化 | `DigestName` `Document` `Fields` `Flag` `Int53` `Key` `List` `Null` `Plain` `Redactable` `Small` `Typed` `ValueRef` `Written` `commitIdBytes` `digestName` `fieldName` `fieldNameText` `fromInt53` `int53` `reading` `typeVersion` |
| [src/Infrastructure/Codec/Remark.hs](../../../../src/Infrastructure/Codec/Remark.hs#L22) | 値と符号化 | `CommitId` `Document` `Enrolled` `Fields` `Plain` `Written` `fieldName` `fieldNameText` `pack` `remark` |
| [src/Infrastructure/Codec/Stored.hs](../../../../src/Infrastructure/Codec/Stored.hs#L45) | 値と符号化 | `Authority` `Change` `CommitId` `DigestName` `Enrolled` `Fields` `Finding` `Key` `Null` `Proof` `Resolution` `Rule` `Standpoint` `commitId` `commitIdBytes` `digestName` `pack` `reason` `typeName` |
| [src/Infrastructure/Lineage/Application.hs](../../../../src/Infrastructure/Lineage/Application.hs#L22) | 規則・計画 | `Application` `CommitId` `Entry` `FastCodec` `Forged` `Judged` `Lineage` `Predictable` `Principal` `Refusal` `Rules` `Standpoint` `ValueRef` `about` `authority` `carried` `checkSignature` `chosen` `codecVersion` `commitIdBytes` `controlOf` `copying` `decodeEvent` `digests` `erases` `everyEnrolment` `grants` `introducers` `keyHolders` `keyNameBytes` `knows` `lingeringPrincipals` `pack` `packEvent` `packPermission` `powers` `reliesOn` `remark` `rule` `ruling` `said` `self` `spoken` `spokenBy` `standardDigests` `unpackEvent` `unpackPermission` |
| [src/Infrastructure/Lineage/Attesting.hs](../../../../src/Infrastructure/Lineage/Attesting.hs#L21) | 同期・証言 | `AttestUnread` `BeforeControl` `Behind` `Lineage` `Name` `NoKeyToShare` `NotEnrolled` `NotServed` `PastControl` `Principal` `Record` `SameAsControl` `Trouble` `Unconfirmed` `adoptedHeads` `attest` `authorityOf` `calculated` `compareWith` `lineage` `serves` |
| [src/Infrastructure/Lineage/Chronicle.hs](../../../../src/Infrastructure/Lineage/Chronicle.hs#L23) | 履歴・競合 | `CommitId` `Document` `Events` `Judged` `Lineage` `Merge` `Misread` `Range` `Record` `Resolution` `Root` `ValueRef` `Written` `about` `added` `adoptedHeads` `because` `calculated` `commitIdBytes` `erasures` `foldWithValues` `identity` `isAdopted` `judgedAs` `judgedEntry` `judgedFootprint` `lineage` `locate` `notArrived` `notIn` `position` `refersTo` `remark` `said` `spoken` `spokenBy` `step` `upTo` `wholeRange` |
| [src/Infrastructure/Lineage/Envelope.hs](../../../../src/Infrastructure/Lineage/Envelope.hs#L24) | 鍵と署名 | `Attachment` `KeyName` `Lineage` `RecordName` `keyName` `keyNameBytes` `kind` `nameOfKey` `payload` `recordKey` `recordNameBytes` |
| [src/Infrastructure/Lineage/Exchange.hs](../../../../src/Infrastructure/Lineage/Exchange.hs#L21) | 同期・証言 | `Agreed` `BadLength` `Broken` `Conflicted` `Contradicts` `Lineage` `NotOneOfUs` `NotServed` `NotTaken` `NotUnderstandable` `Outdated` `ParcelLimit` `RolledBack` `Store` `Trouble` `attachedOnes` `attachedTo` `branches` `calculated` `findings` `greet` `greetUnregistered` `importCommits` `imported` `kind` `limitBytes` `lineage` `reading` `receiveParcel` `receiveParcelUnregistered` `recordNow` `respond` `result` `shed` `smallestLimit` `toSend` `warnings` |
| [src/Infrastructure/Lineage/KeyRing.hs](../../../../src/Infrastructure/Lineage/KeyRing.hs#L37) | 鍵と署名 | `Attachment` `CommitId` `Custody` `KeyName` `KeysUnreachable` `Lineage` `Principal` `RecordName` `Signer` `chosen` `commitIdBytes` `deviceKey` `enrolledAt` `enrolledIn` `findDeviceKey` `findKey` `keyNameBytes` `nameOfKey` `recordKey` `recordName` `recordNameBytes` |
| [src/Infrastructure/Lineage/Line.hs](../../../../src/Infrastructure/Lineage/Line.hs#L14) | 履歴・競合 | `Agreed` `Authority` `CommitId` `CommitRef` `Conflict` `Conflicted` `Judged` `Lineage` `NoSafeKey` `Range` `Trouble` `Warning` `activePrincipals` `author` `authorityOf` `branches` `calculated` `everyEnrolment` `foldCommits` `grants` `lineage` `mergeHeads` `position` `precedes` `reading` `refersTo` `result` `self` `signedBy` `warnings` |
| [src/Infrastructure/Lineage/OriginalErasure.hs](../../../../src/Infrastructure/Lineage/OriginalErasure.hs#L30) | 抹消 | `Attachment` `KeyName` `Lineage` `Store` `attachmentsHere` `keyName` `keyNameBytes` `kind` `lineage` `payload` `readGreeting` `result` |
| [src/Infrastructure/Lineage/Planning.hs](../../../../src/Infrastructure/Lineage/Planning.hs#L21) | 規則・計画 | `CommitId` `Draft` `Enrolled` `EnrolledHere` `Enrollee` `KeyName` `Lineage` `Refusal` `Signer` `Standpoint` `ValueRef` `aside` `author` `besides` `carried` `chosen` `cosigners` `keyNameBytes` `remark` `said` `self` `spoken` |
| [src/Infrastructure/Lineage/Recording.hs](../../../../src/Infrastructure/Lineage/Recording.hs#L57) | 開閉・結果 | `Agreed` `AppendFailure` `Attachment` `Authority` `CommitId` `Compared` `Conflicted` `Depth` `Done` `Draft` `Enrollee` `Faulty` `Judged` `Key` `KeyName` `Lineage` `Name` `OfferLocked` `OfferMoved` `OfferUnread` `PackingUnfinished` `Principal` `Signer` `Standpoint` `Store` `StoreFailure` `Trouble` `ValueRef` `Whole` `activePrincipals` `adoptedHeads` `append` `aside` `attach` `attachedOnes` `attachedTo` `author` `authorityOf` `branches` `calculated` `carried` `chosen` `commitIdBytes` `contested` `cosigners` `envelopesFor` `foldCommits` `grants` `headerKey` `identity` `isPackDue` `judgedFootprint` `keyHolders` `lineage` `locate` `need` `pack` `position` `precedes` `readHeader` `reading` `refersTo` `result` `troubles` `upTo` `waiting` `wholeRange` `withNewRecord` `withRecord` |
| [src/Infrastructure/Lineage/RecoveryKey.hs](../../../../src/Infrastructure/Lineage/RecoveryKey.hs#L26) | 鍵と署名 | `Attachment` `Lineage` `RecordName` `kind` `payload` `proof` `recordNameBytes` `sign` |
| [src/Infrastructure/Lineage/Ruling.hs](../../../../src/Infrastructure/Lineage/Ruling.hs#L5) | 規則・計画 | `Authority` `Change` `Enrol` `EnrolForOneUse` `Enrolled` `EnrolledHere` `Enrolment` `Entrust` `ForEnrolments` `ForRecords` `ItsSignature` `ItsSignatureThroughout` `Lineage` `MayControl` `NoProof` `NoWord` `Powers` `Principal` `Revoke` `Withdraw` `activePrincipals` `authority` `endorsing` `everyEnrolment` `grants` `isFounded` `isWeighty` `keyNameBytes` `lingeringPrincipals` `mayControl` `mayResolve` `proof` `relies` `succeeds` |
| [src/Infrastructure/Lineage/Sandbox.hs](../../../../src/Infrastructure/Lineage/Sandbox.hs#L39) | 規則・計画 | `Agreed` `Application` `Control` `Draft` `Enrol` `EnrolForOneUse` `Enrolled` `EnrolledHere` `Enrolment` `Entrust` `Forged` `HeadsMoved` `ItsSignature` `ItsSignatureThroughout` `Lineage` `NoProof` `NoWord` `NotAHead` `Null` `Plain` `Powers` `Principal` `Record` `RecordName` `Revoke` `Rule` `Rules` `Signer` `StoreFailed` `Typed` `Unreadable` `ValueRef` `Whole` `Withdraw` `append` `author` `authority` `authorityOf` `calculated` `carried` `checkSignature` `chosen` `commitIdBytes` `controlOf` `copying` `decodeEvent` `digests` `endorsing` `erases` `everyEnrolment` `foldCommits` `identity` `isWeighty` `judgedEntry` `judgedFootprint` `keyName` `keyNameBytes` `localStore` `mayControl` `mayResolve` `position` `powers` `proof` `reading` `recordName` `refersTo` `reliesOn` `result` `rule` `ruling` `said` `spoken` `spokenBy` `standardDigests` `troubles` `waiting` `wholeRange` `withNewRecord` `withRecord` |
| [src/Infrastructure/Lineage/Signing.hs](../../../../src/Infrastructure/Lineage/Signing.hs#L16) | 鍵と署名 | `Checked` `Forged` `Genuine` `KeyFailure` `Lineage` `Signature` `SignedMessage` `Signer` `UnknownScheme` `scheme` `sign` |
| [src/Infrastructure/Lineage/Spoken.hs](../../../../src/Infrastructure/Lineage/Spoken.hs#L26) | 値と符号化 | `CommitId` `Control` `Enrol` `EnrolForOneUse` `Enrolled` `EnrolledHere` `Enrolment` `Entrust` `ItsSignature` `ItsSignatureThroughout` `Lineage` `List` `NoProof` `Plain` `Principal` `Revoke` `Typed` `ValueRef` `Withdraw` `carried` `keyName` `proof` `readValueRef` `valueRefDocument` |
| [src/Infrastructure/Lineage/Trouble.hs](../../../../src/Infrastructure/Lineage/Trouble.hs#L19) | 開閉・結果 | `AppendFailure` `AttestFailure` `CommitId` `Done` `Held` `Judged` `Key` `KeyName` `Lineage` `Misread` `NoKey` `OpenFailure` `Record` `RootMissing` `ShareFailure` `ShedFailure` `StoreFailure` `Trouble` `Warning` `lineage` `need` `result` `troubles` `waiting` `warnings` |
| [src/Infrastructure/Lineage/Unveil.hs](../../../../src/Infrastructure/Lineage/Unveil.hs#L23) | 値と符号化 | `CommitId` `Lineage` `Misread` `Plain` `Record` `ValueRef` `erasures` `foldWithValues` `identity` `judgedFootprint` `notArrived` `wholeRange` |
| [src/Infrastructure/OpenBook/Actor.hs](../../../../src/Infrastructure/OpenBook/Actor.hs#L28) | 規則・計画 | `adoptedHeads` `authorityOf` `calculated` |
| [src/Infrastructure/OpenBook/Peers/Recovery.hs](../../../../src/Infrastructure/OpenBook/Peers/Recovery.hs#L20) | 履歴・競合 | `Whole` `about` `attachedOnes` `attachedTo` `commitIdBytes` `localStore` `locate` `pack` `readEntry` `remark` `sign` `spoken` `troubles` `withRecord` |
| [src/Infrastructure/OpenBook/Peers/Response.hs](../../../../src/Infrastructure/OpenBook/Peers/Response.hs#L23) | 同期・証言 | `attachedOnes` `attachedTo` `localStore` |
| [src/Infrastructure/OpenBook/Peers/Rotation.hs](../../../../src/Infrastructure/OpenBook/Peers/Rotation.hs#L12) | 鍵と署名 | `localStore` |
| [src/Infrastructure/OpenBook/Redaction.hs](../../../../src/Infrastructure/OpenBook/Redaction.hs#L22) | 抹消 | `ValueRef` `chosen` `holds` `reason` `waiting` |
| [src/Infrastructure/OpenBook/Session/Check.hs](../../../../src/Infrastructure/OpenBook/Session/Check.hs#L25) | 開閉・結果 | `Warning` |
| [src/Infrastructure/OpenBook/Session/Lineage.hs](../../../../src/Infrastructure/OpenBook/Session/Lineage.hs#L25) | 開閉・結果 | `AsideUnwritten` `Compared` `CopiesUnused` `CopiesUnwritten` `Depth` `DiscardingUnfinished` `DiscardsUnread` `ErasureUnchecked` `ErasureUnfinished` `ErasureWithheld` `KeyName` `LabelUnwritten` `LeftUnsettled` `Lineage` `PackingUnfinished` `StoreFailed` `Strays` `Trouble` `Unreadable` `ValueRef` `Whole` `erasures` `heardWitnesses` `holds` `identity` `keyNameBytes` `lineage` `localStore` `summary` `testifiedHeads` `waiting` `withheld` |
| [src/Infrastructure/OpenBook/Session/UseCase.hs](../../../../src/Infrastructure/OpenBook/Session/UseCase.hs#L26) | 開閉・結果 | `HeadsMoved` `Judged` `NotAHead` `StoreFailed` `Trouble` `WrongSigner` `lineage` `localStore` `result` |
| [src/Infrastructure/OpenBook/Session/UseCase/Prepare.hs](../../../../src/Infrastructure/OpenBook/Session/UseCase/Prepare.hs#L30) | 規則・計画 | `Declined` `Judged` `KeyFailure` `Rejected` `Signer` `added` `localStore` |
| [src/Infrastructure/Originals/Redact.hs](../../../../src/Infrastructure/Originals/Redact.hs#L14) | 抹消 | `Store` `erasures` `heardWitnesses` `holds` `lineage` `localStore` `pack` `summary` `testifiedHeads` `waiting` |
| [src/Infrastructure/Store/BookKey.hs](../../../../src/Infrastructure/Store/BookKey.hs#L13) | 鍵と署名 | `keyName` |
| [src/Infrastructure/Sync/Handler.hs](../../../../src/Infrastructure/Sync/Handler.hs#L32) | 同期・証言 | `ErasureUnchecked` `NotServed` `commitIdBytes` `identity` `lineage` `localStore` `summary` |
| [src/Infrastructure/Sync/Overview.hs](../../../../src/Infrastructure/Sync/Overview.hs#L23) | 同期・証言 | `Agreed` `Conflicted` `added` `calculated` `contested` `enrolledAt` `enrolledIn` `equivocal` `heardWitnesses` `position` `reading` `refersTo` `summary` `testifiedCount` `testifiedHeads` `waiting` |
| [src/Infrastructure/Sync/Store/Merge.hs](../../../../src/Infrastructure/Sync/Store/Merge.hs#L20) | 履歴・競合 | `localStore` `mergeHeads` `position` `result` |
| [src/Infrastructure/Sync/Store/Resolve.hs](../../../../src/Infrastructure/Sync/Store/Resolve.hs#L19) | 履歴・競合 | `Choice` `CommitId` `Declined` `Key` `KeysMissing` `NoSafeKey` `Store` `StoreFailed` `Unsound` `Written` `agreeing` `branches` `drops` `heldAs` `identity` `lackedBy` `localStore` `locate` `need` `position` `reason` `refersTo` `remark` `resolve` `result` `waiting` |

## 計測

| ファイル | 主な責任 | 公開名の候補 |
|---|---|---|
| [bench/LineageScale.hs](../../../../bench/LineageScale.hs#L20) | 計測 | `localStore` |

## 結合・単体試験

| ファイル | 主な責任 | 公開名の候補 |
|---|---|---|
| [test/Infrastructure/Codec/DocumentSpec.hs](../../../../test/Infrastructure/Codec/DocumentSpec.hs#L11) | 結合・単体試験 | `CommitId` `DigestName` `Document` `Fields` `Flag` `Null` `Plain` `Redactable` `Typed` `ValueRef` `Written` `commitId` `fieldName` `fromInt53` `int53` `typeName` `typeVersion` `typedValue` |
| [test/Infrastructure/Codec/RemarkSpec.hs](../../../../test/Infrastructure/Codec/RemarkSpec.hs#L10) | 結合・単体試験 | `DigestName` `Document` `Enrolled` `Fields` `List` `Null` `Plain` `Redactable` `Written` `changed` `commitId` `fieldName` `fieldNameText` `remark` |
| [test/Infrastructure/ErasureSpec.hs](../../../../test/Infrastructure/ErasureSpec.hs#L13) | 結合・単体試験 | `Erased` `Present` `ValueRef` `added` `holds` `imported` `lineage` `localStore` `pack` `readValue` `reason` `said` |
| [test/Infrastructure/Lineage/AttestingSpec.hs](../../../../test/Infrastructure/Lineage/AttestingSpec.hs#L12) | 結合・単体試験 | `CommitId` `DiscardsUnread` `Lineage` `adoptedHeads` `calculated` `localStore` |
| [test/Infrastructure/Lineage/ChronicleSpec.hs](../../../../test/Infrastructure/Lineage/ChronicleSpec.hs#L6) | 結合・単体試験 | `localStore` |
| [test/Infrastructure/Lineage/ExchangeSpec.hs](../../../../test/Infrastructure/Lineage/ExchangeSpec.hs#L17) | 結合・単体試験 | `CommitId` `KeyName` `Lineage` `NotChosen` `Unauthorised` `added` `adoptedHeads` `attachedOnes` `attachedTo` `authorityOf` `calculated` `changed` `chosen` `discarded` `judgements` `keyHolders` `keyNameBytes` `letGoBy` `limitBytes` `localStore` `parted` `reason` |
| [test/Infrastructure/Lineage/KeyRingSpec.hs](../../../../test/Infrastructure/Lineage/KeyRingSpec.hs#L7) | 結合・単体試験 | `Lineage` `pack` `payload` `recordName` |
| [test/Infrastructure/Lineage/RecordingSpec.hs](../../../../test/Infrastructure/Lineage/RecordingSpec.hs#L14) | 結合・単体試験 | `Attachment` `Compared` `Lineage` `Rule` `Whole` `added` `adoptedHeads` `attachedOnes` `attachedTo` `authorityOf` `calculated` `evaluate` `judgements` `keyHolders` `keyNameBytes` `localStore` `payload` `reading` `result` `rule` `ruling` `start` `step` `withRecord` |
| [test/Infrastructure/Lineage/SigningSpec.hs](../../../../test/Infrastructure/Lineage/SigningSpec.hs#L6) | 結合・単体試験 | `Forged` `Genuine` `Lineage` `Signature` `SignedMessage` `UnknownScheme` `scheme` `sign` `signatureBytes` `signatureScheme` `signedBy` |
| [test/Infrastructure/Lineage/SpokenSpec.hs](../../../../test/Infrastructure/Lineage/SpokenSpec.hs#L8) | 結合・単体試験 | `CommitId` `DigestName` `Enrol` `EnrolForOneUse` `Enrolled` `EnrolledHere` `Enrolment` `Entrust` `ItsSignature` `ItsSignatureThroughout` `Lineage` `List` `NoProof` `Null` `Principal` `Redactable` `Revoke` `Typed` `ValueRef` `Withdraw` `Written` `commitId` `grants` `int53` `keyName` `kind` `typeVersion` `valueRefDocument` |
| [test/Infrastructure/Lineage/UnveilSpec.hs](../../../../test/Infrastructure/Lineage/UnveilSpec.hs#L5) | 結合・単体試験 | `DigestName` `Lineage` `ValueRef` `commitId` `localStore` `pack` |
| [test/Infrastructure/OpenBook/RedactionSpec.hs](../../../../test/Infrastructure/OpenBook/RedactionSpec.hs#L22) | 結合・単体試験 | `lineage` `pack` `remaining` `result` |
| [test/Infrastructure/Sync/HandlerSpec.hs](../../../../test/Infrastructure/Sync/HandlerSpec.hs#L8) | 結合・単体試験 | `limitBytes` |
| [test/Infrastructure/Sync/StolenDeviceSpec.hs](../../../../test/Infrastructure/Sync/StolenDeviceSpec.hs#L9) | 結合・単体試験 | `localStore` |
| [test/Support/Devices.hs](../../../../test/Support/Devices.hs#L12) | 結合・単体試験 | `localStore` |
| [test/Support/Lineage.hs](../../../../test/Support/Lineage.hs#L15) | 結合・単体試験 | `localStore` |

## 比較試験

| ファイル | 主な責任 | 公開名の候補 |
|---|---|---|
| [packages/eyrie-comparison/test/AgreementSteps.hs](../../../../packages/eyrie-comparison/test/AgreementSteps.hs#L44) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/AssetSteps.hs](../../../../packages/eyrie-comparison/test/AssetSteps.hs#L36) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/Differences.hs](../../../../packages/eyrie-comparison/test/Differences.hs#L29) | 比較試験 | `BeyondBoundary` `ControlRefused` `Enrol` `EnrolForOneUse` `Footprint` `Found` `Judgement` `Key` `Principal` `Resolution` `ResolutionRefused` `Unauthorised` `added` `changed` `controlsOf` `grants` `isAdopted` `judgedAs` `relies` `signedBy` |
| [packages/eyrie-comparison/test/EvidenceSteps.hs](../../../../packages/eyrie-comparison/test/EvidenceSteps.hs#L32) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/JudgementSteps.hs](../../../../packages/eyrie-comparison/test/JudgementSteps.hs#L25) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/LedgerSteps.hs](../../../../packages/eyrie-comparison/test/LedgerSteps.hs#L32) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/Lineages.hs](../../../../packages/eyrie-comparison/test/Lineages.hs#L28) | 比較試験 | `CommitId` `Enrol` `EnrolForOneUse` `Enrolment` `Evaluation` `Events` `Footprint` `Found` `ItsSignature` `ItsSignatureThroughout` `Key` `MayControl` `Merge` `NoProof` `Principal` `Proof` `Resolution` `Revoke` `Root` `Rule` `Rules` `Signed` `Withdraw` `activePrincipals` `added` `advance` `authority` `authorityOf` `changed` `commitId` `commitIdBytes` `cosigners` `evaluate` `evaluation` `grants` `pack` `proof` `reading` `relies` |
| [packages/eyrie-comparison/test/ManagementSteps.hs](../../../../packages/eyrie-comparison/test/ManagementSteps.hs#L39) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/RefusedSpec.hs](../../../../packages/eyrie-comparison/test/RefusedSpec.hs#L11) | 比較試験 | `Enrolled` `Entrust` `Principal` `Revoke` `authorityOf` `lingeringPrincipals` |
| [packages/eyrie-comparison/test/StatementSteps.hs](../../../../packages/eyrie-comparison/test/StatementSteps.hs#L30) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/StepSpec.hs](../../../../packages/eyrie-comparison/test/StepSpec.hs#L6) | 比較試験 | 試験補助または型の推論 |
| [packages/eyrie-comparison/test/Steps.hs](../../../../packages/eyrie-comparison/test/Steps.hs#L57) | 比較試験 | `CommitId` `Enrolled` `Judged` `Refusal` `Rule` `Standpoint` `Written` `kind` `knows` `self` `start` `step` |
| [packages/eyrie-comparison/test/TaxSteps.hs](../../../../packages/eyrie-comparison/test/TaxSteps.hs#L53) | 比較試験 | `CommitId` |
| [packages/eyrie-comparison/test/Telling.hs](../../../../packages/eyrie-comparison/test/Telling.hs#L16) | 比較試験 | `Found` `Judgement` `Key` `chosen` `judgements` |
| [packages/eyrie-comparison/test/ThreatSpec.hs](../../../../packages/eyrie-comparison/test/ThreatSpec.hs#L11) | 比較試験 | `Agreed` `Conflicted` `Enrolled` `Entrust` `Events` `Footprint` `Merge` `NotChosen` `Principal` `Resolution` `Revoke` `Unauthorised` `Withdraw` `contested` `cosigners` `enrolledIn` `judgementOf` `reading` `safeKeys` |
| [packages/eyrie-comparison/test/Threats.hs](../../../../packages/eyrie-comparison/test/Threats.hs#L15) | 比較試験 | `Adopted` `BeyondBoundary` `CommitId` `Control` `DoesNotJoin` `Enrol` `EnrolForOneUse` `Enrolment` `Evaluation` `Events` `Footprint` `ItsSignature` `ItsSignatureThroughout` `NoProof` `Principal` `Root` `Rule` `Rules` `Signed` `advance` `evaluate` `evaluation` `identity` `judgementOf` `proof` `refusedEntry` `relies` `signedBy` |
| [packages/eyrie-comparison/test/Veiling.hs](../../../../packages/eyrie-comparison/test/Veiling.hs#L15) | 比較試験 | `CommitId` `Judged` `Refusal` `ValueRef` `step` |
| [packages/eyrie-comparison/test/VeilingSpec.hs](../../../../packages/eyrie-comparison/test/VeilingSpec.hs#L4) | 比較試験 | 試験補助または型の推論 |

## アダプタの利用側

直接 import がなく `Infrastructure.Lineage.*` を import する箇所。公開名の付け替えは不要。アダプタの型や通知を変える場合の回帰試験範囲に含める。

- [src/Infrastructure/Backup.hs](../../../../src/Infrastructure/Backup.hs)
- [src/Infrastructure/Backup/Catalog.hs](../../../../src/Infrastructure/Backup/Catalog.hs)
- [src/Infrastructure/Backup/Restore.hs](../../../../src/Infrastructure/Backup/Restore.hs)
- [src/Infrastructure/Membership/Current.hs](../../../../src/Infrastructure/Membership/Current.hs)
- [src/Infrastructure/OpenBook/Peers/Join.hs](../../../../src/Infrastructure/OpenBook/Peers/Join.hs)
- [src/Infrastructure/OpenBook/Session/Sandbox.hs](../../../../src/Infrastructure/OpenBook/Session/Sandbox.hs)
- [src/Infrastructure/OpenBook/Session/State.hs](../../../../src/Infrastructure/OpenBook/Session/State.hs)
- [src/Infrastructure/Originals/Operation.hs](../../../../src/Infrastructure/Originals/Operation.hs)
- [test/Infrastructure/OpenBookSpec.hs](../../../../test/Infrastructure/OpenBookSpec.hs)
