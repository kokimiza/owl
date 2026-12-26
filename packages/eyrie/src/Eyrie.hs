-- | eyrie の公開 API。いまあるのは、値の形（設計書 2.5）、履歴の形、採否の計算（3 章）である。形式の読み書きは、保存と一緒に公開する。
module Eyrie
    ( -- * 値
      Document (..)
    , Plain
    , Int53
    , int53
    , FieldName
    , fieldName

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
    , Recipient (..)
    , Control (..)
    , Signed (..)
    , Lineage (..)
    , Footprint (..)
    , parentsOf
    , signedBy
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
    , Authority
    , isActive
    , isForOneUse
    , holds
    , enrolmentOf
    , everyEnrolment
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
    )
where

import Eyrie.Commit
import Eyrie.Document
import Eyrie.History
import Eyrie.Judge
import Eyrie.Judge.Authority
import Eyrie.Judge.Judgement

