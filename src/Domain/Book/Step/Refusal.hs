-- | 届いた記録を当てられない理由。
module Domain.Book.Step.Refusal
    ( Refusal (..)
    )
where

import Data.Time.Calendar (Day)

import Domain.Actor.Approval (Operation)
import Domain.Actor.Registry (ActorId, InvitationId)
import Domain.Authority (Permission)
import Domain.Authority.Recorded (Unmatched)
import Domain.Book (BookError)
import Domain.Book.Step.Cell (Cell)
import Domain.Event (DomainEvent)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Check (CheckResult)


data Refusal
    = NotAllowed [BookError]
    | -- | 判断し直すと、記録と違うイベントになる
      DecidedOtherwise DomainEvent [DomainEvent]
    | -- | 知らずに書いた、同じ範囲への違う書き換え
      OverwritesUnknown Cell
    | -- | 締めた範囲に、締めた人が見ていない、承認の要る該当事項がある
      MissedByClosing [CheckResult]
    | -- | 記録の主体でない利用者が決めた、と書いてある
      DecidedByAnother ActorId
    | -- | 使った権限の持ち主と、違う名前で書いてある
      SpeaksForAnother ActorId
    | -- | 本文に、記録した本人でない人か、確かめられない段が書いてある
      SignedAsAnother Actor
    | -- | 利用者の権限を使っているのに、その本人だと確かめられない
      Impersonates
    | LacksPermission Permission
    | -- | 承認が必須の帳簿で、要る承認がない
      NeedsApproval Operation
    | -- | もう有効でない主体を、止めるか変えようとしている
      NotInForce Unmatched
    | -- | 付いている権限の操作が、イベントに要るものと違う
      CarriesOtherChanges
    | {- | 付いている権限の操作が、採用された登録だけでは許されない。断られた記録で登録された許しや Owner を数えて、通ろうと
      している
      -}
      ChangesBeyondAuthority
    | -- | 招待を使ったのに、その招待を終わらせていない。残すと、もう一度使える
      InvitationNotSpent InvitationId
    | -- | 端末を失効させるのに、記録の鍵を新しくしていない。失効した端末が、続きを読める
      KeepsOldKey
    | -- | 承認できる Owner がいるのに、復旧コードで別の人を Owner にしようとしている
      OwnerRemains
    | -- | 知った日・確かめた日が、記録した日より後である（8.4節）
      DatedAfterRecording Day
    | -- | 確定した報告の基準の記録を、書いた人が知らなかった（8.4節）
      UnknownReportBase
    | NotJudged DomainEvent
    deriving stock (Eq, Show)
