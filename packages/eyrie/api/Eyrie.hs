{- | 記録を開き、採用された状態を読む。規則は "Eyrie.Definition" で定義する。

@
withRecord Compared (bindRecord ledger keys store) \opened ->
    completed opened \ws record -> do
        reportWarnings ws
        case problems record of
            p : ps -> reportIncomplete (p : ps)
            [] -> case current record of
                Agreed _ state -> display state
                Conflicted conflict -> explain conflict
@

開けなければ 'Left' に理由が入る。開けても読めない記録がある場合は 'problems' で調べる。
追記には 'position' から選んだ親と、著者、署名者、"Eyrie.Definition" で作った内容を渡す。
成功したら 'completed' で警告を受け取り、新しい記録で続ける。
-}
module Eyrie
    ( -- * 値
      Document (..)
    , Plain
    , Int53
    , int53
    , fromInt53
    , FieldName
    , fieldName
    , fieldNameText

      -- * コミット
    , DigestName (..)
    , CommitId
    , commitId
    , digestName
    , commitIdBytes
    , Principal (..)
    , KeyName
    , keyName
    , keyNameBytes
    , Enrolment (..)
    , Proof (..)
    , Enrollee (..)
    , Control (..)
    , Signed (..)
    , Lineage (..)
    , Footprint (..)
    , parentsOf
    , signedBy
    , signersOf
    , controlsOf

      -- * 履歴
    , History
    , Defect (..)
    , Divergence (..)

      -- * 利用側が渡す規則
    , Rules (..)
    , Rule (..)
    , Standpoint (..)
    , MayControl
    , Powers (..)
    , Endorsing (..)
    , Authority
    , isActive
    , isForOneUse
    , holds
    , enrolmentOf
    , everyEnrolment
    , lingeringPrincipals
    , isFounded
    , introducers
    , keyHolders
    , activePrincipals

      -- * 採否と状態
    , Evaluation
    , evaluate
    , advance
    , Progress (..)
    , Change (..)
    , Judgement (..)
    , isAdopted
    , Refusal (..)
    , Reading (..)
    , Conflict (..)
    , Clash (..)
    , reading
    , judgementOf
    , judgements
    , adoptedHeads
    , setAside
    , authorityOf
    , contested
    , safeKeys
    , currentKeys

      -- * 利用側が渡すもの
    , Application (..)
    , FastCodec (..)
    , Digests
    , standardDigests
    , Entry (..)
    , Typed (..)
    , ValueRef (..)
    , valueRefDocument
    , readValueRef
    , Draft
    , Custody (..)
    , KeyFailure (..)
    , DeviceKey
    , deviceKey
    , RecordKey
    , recordKey
    , nameOfKey
    , Name
    , RecordName
    , recordName
    , recordNameBytes
    , newRecordName
    , Signer (..)
    , SignedMessage (..)
    , Signature (..)
    , Checked (..)

      -- * 記録を開く、書く
    , Record
    , Binding
    , bindRecord
    , Founder (..)
    , withRecord
    , withRecordChoosing
    , SelectionFailure (..)
    , withNewRecord
    , Depth (..)
    , openedAt
    , OpenFailure (..)
    , append
    , endorse
    , mergeHeads
    , resolve
    , Choice (..)
    , AppendFailure (..)
    , Unwritable (..)
    , completed
    , Done
    , Warning (..)
    , rootOf
    , current
    , problems
    , calculated
    , position
    , CommitRef
    , refersTo
    , locate
    , readEntry
    , foldCommits
    , foldWithValues
    , precedes
    , Range
    , rangeFrom
    , ancestorsOf
    , excluding
    , matching
    , rangeTips
    , wholeRange
    , Judged (..)
    , Misread (..)
    , troubles
    , Trouble (..)
    , Unknown (..)
    , Unreadable (..)
    , Novelty (..)
    , Fault (..)
    , Rejection (..)

      -- * 端末の間でやり取りする
    , greet
    , greetUnregistered
    , Greeted (..)
    , Asking (..)
    , respond
    , ParcelLimit
    , mkParcelLimit
    , smallestLimit
    , limitBytes
    , serves
    , receiveParcel
    , receiveParcelUnregistered
    , Received (..)
    , ShareFailure (..)
    , Attachment (..)
    , Greeting (..)
    , readGreeting
    , Header (..)
    , readHeader
    , attach
    , attachedTo
    , Attachments (..)
    , shed
    , suggestedAllowance
    , ShedFailure (..)
    , discarded
    , Tally (..)
    , attest
    , hear
    , AttestFailure (..)
    , Finding (..)
    , WitnessFailure (..)
    , compareWith
    , WitnessSummary (..)
    , heardWitnesses
    , Progressed (..)

      -- ** その部品
    , summary
    , lackedBy
    , envelopesFor
    , envelopesIn
    , Batch (..)
    , OfferFailure (..)
    , importCommits
    , withAdoptedRecord
    , AdoptFailure (..)
    , Imported (..)
    , ImportFailure (..)
    , TurnedAway (..)
    , waiting
    , Held (..)
    , Need (..)
    , equivocal

      -- * まとめる、抹消する
    , pack
    , isPackDue
    , finishErasure
    , erasures
    , notArrived
    , readValue
    , Found (..)
    , ReadFailure (..)

      -- * 保存先
    , Store
    , StoreFailure (..)
    , Place
    , fileName
    , Path
    , localStore
    )
where

import Eyrie.Append
import Eyrie.Application
import Eyrie.Attach
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Digest (Digests, standardDigests)
import Eyrie.Document
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Establish (AdoptFailure (..))
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit hiding (Commit)
import Eyrie.Format.Envelope
import Eyrie.Format.Message
import Eyrie.Format.Signature
import Eyrie.History
import Eyrie.Import
import Eyrie.Interpret
import Eyrie.Judge
import Eyrie.Judge.Authority
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Offer
import Eyrie.Open (OpenFailure (..), SelectionFailure (..))
import Eyrie.Pack
import Eyrie.Range
import Eyrie.Record
import Eyrie.Scope
import Eyrie.Settle
import Eyrie.Share
import Eyrie.Shed
import Eyrie.Shelf
import Eyrie.Store
import Eyrie.Store.Local
import Eyrie.Testify
import Eyrie.Value
import Eyrie.Weigh


-- | 新しい記録の名前。推測できない乱数で作る。
newRecordName :: IO RecordName
newRecordName = fresh 16 recordName


-- | 採用された先端を合わせた状態。競合していれば分岐ごとの状態を返す。
current :: Record s permission event state violation -> Reading state violation
current = reading . calculated


-- | 状態が一つに決まっても、読めなかった記録がないか別に確認する。
problems :: Record s permission event state violation -> [Trouble]
problems = troubles


-- | 成功した操作の警告と結果を一緒に受け取る。
completed :: Done a -> ([Warning] -> a -> b) -> b
completed (Done value notices) use = use notices value
