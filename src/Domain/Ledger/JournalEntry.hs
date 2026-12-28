{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

{- | 仕訳エンティティと台帳（設計書 6.8.1〜6.8.5）。

集約ルートは 'JournalEntry'、子エンティティは 'JournalLine'。どちらも構成子を公開しない。
明細を作る・変える・消すのはルートのメソッド（'addLine' 'editLine' 'removeLine'）だけで、
各メソッドはまずルートが下書きであることを確かめる。
自分の状態だけで判断できる規則（貸借一致・反対仕訳の生成など）はエンティティが持ち、
科目表・会計期間・他の仕訳を読む必要がある規則は "Domain.Ledger.PostingService" が持つ。
-}
module Domain.Ledger.JournalEntry
    ( -- * 識別子と値
      EntryId
    , LineId (..)
    , EntryKind (..)
    , EntryStatus (..)
    , Origin (..)
    , enteredOrigin
    , originDecisions
    , inputTotal
    , originEntry
    , ReversalPlan (..)
    , PostingKey (..)
    , decisionPostingKey
    , LineInput (..)
    , DraftInput (..)
    , JournalError (..)

      -- * 子エンティティ
    , JournalLine
    , lineNo
    , lineAccount
    , lineSubaccount
    , lineSide
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineResource
    , lineTags
    , lineInputOf

      -- * 集約ルート
    , JournalEntry
    , entryId
    , entryKind
    , accountingDate
    , description
    , journalLines
    , origin
    , postingKey
    , entryStatus
    , reversedBy
    , reversalPlan
    , lineIds
    , findLine

      -- ** 振る舞い
    , createDraftEntry
    , addLine
    , editLine
    , removeLine
    , editHeader
    , validateDraft
    , debitTotal
    , creditTotal
    , validateBalance
    , isBalanced
    , isCorrective
    , isActive
    , entryEffect
    , hasSameEffect
    , isEntered
    , reproducesOriginal
    , netEffect
    , reverseEntry
    , createAmendment
    , validateAmendable

      -- * 台帳（集約の集合）
    , LedgerState
    , emptyLedger
    , findEntry
    , findLineById
    , findActiveEntries
    , findActiveEntriesOn
    , findActiveEntriesByKey
    , isActiveOn
    , findEntriesActiveOn
    , findPostedEntries
    , findAllEntryIds
    , amountOn
    , signedAmount
    , findDraftEntries
    , withoutPostings
    , deriveNetByAccount
    , activeAdjustments
    , correctionGroup
    , correctedBy
    , standingEntries
    , scheduledReversals
    , takesBack
    , JournalEvent (..)
    , applyEvent
    , adoptWording
    , isDistinguished
    )
where

import Domain.Ledger.JournalEntry.Entry
import Domain.Ledger.JournalEntry.Error
import Domain.Ledger.JournalEntry.Line
import Domain.Ledger.JournalEntry.State
import Domain.Shared.Id

