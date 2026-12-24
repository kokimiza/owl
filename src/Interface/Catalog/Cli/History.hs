{-# LANGUAGE TemplateHaskell #-}

{- | 文言：変更履歴・ラベル・差分（@owl log@・@owl label@・@owl diff@、設計書 6.14）。
文言の正本は @messages/cli/history/@ の JSON 定義。
-}
module Interface.Catalog.Cli.History
    ( HistoryText (..)
    , historyText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/history"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data HistoryText
    = NoBook
    | Separator
    | -- | Tx・記録日時・利用者・端末
      LogHeader Text Text Text Text
    | UnknownPeer
    | LogMerge
    | -- | 除外した Tx・理由
      LogResolution Text Text
    | LogParents Text
    | LogRoot
    | LogEvents Text
    | -- | 変更の種類・件数（2 件以上）
      LogEventCount Text Int
    | LogReason Text
    | LogLabels Text
    | LogRecords Text
    | LogEmpty
    | LogNote
    | -- | ラベル・Tx
      LabelAttached Text Text
    | LabelEntry Text Text
    | LabelAmbiguous Text
    | LabelNone
    | -- | A・B・会計日
      DiffHeader Text Text Text
    | DiffNow
    | DiffAdded Int
    | DiffMissing Int
    | DiffMissingTx Text
    | DiffBalances
    | -- | 科目コード・科目名・前・後
      DiffBalance Text Text Text Text
    | DiffElements
    | -- | 会計要素・前・後
      DiffElement Text Text Text
    | -- | 前・後
      DiffProfit Text Text
    | DiffSame
    | UnknownReferenceText Text
    | -- | 参照・候補
      AmbiguousReferenceText Text Text
    | AmbiguousTargetText Text
    | MalformedReferenceText Text
    | LineageText
    | HistoryFailure Text
    deriving stock (Eq, Show)


historyText :: Language -> HistoryText -> Text
historyText lang = \case
    NoBook -> noBook locale
    Separator -> separator locale
    LogHeader tx at actor peer -> logEntry locale actor at peer tx
    UnknownPeer -> unknownPeer locale
    LogMerge -> logMerge locale
    LogResolution excluded reason -> logResolution locale excluded reason
    LogParents parents -> logParents locale parents
    LogRoot -> logRoot locale
    LogEvents events -> logEvents locale events
    LogEventCount event count -> logEventCount locale count event
    LogReason reason -> logReason locale reason
    LogLabels labels -> logLabels locale labels
    LogRecords records -> logRecords locale records
    LogEmpty -> logEmpty locale
    LogNote -> logNote locale
    LabelAttached label tx -> labelAttached locale label tx
    LabelEntry label txs -> labelEntry locale label txs
    LabelAmbiguous label -> labelAmbiguous locale label
    LabelNone -> labelNone locale
    DiffHeader from to asOf -> diffHeader locale asOf from to
    DiffNow -> diffNow locale
    DiffAdded n -> diffAdded locale n
    DiffMissing n -> diffMissing locale n
    DiffMissingTx tx -> diffMissingTx locale tx
    DiffBalances -> diffBalances locale
    DiffBalance code name before after -> diffBalance locale after before code name
    DiffElements -> diffElements locale
    DiffElement element before after -> diffElement locale after before element
    DiffProfit before after -> diffProfit locale after before
    DiffSame -> diffSame locale
    UnknownReferenceText reference -> unknownReference locale reference
    AmbiguousReferenceText reference candidates -> ambiguousReference locale candidates reference
    AmbiguousTargetText reference -> ambiguousTarget locale reference
    MalformedReferenceText reference -> malformedReference locale reference
    LineageText -> lineage locale
    HistoryFailure detail -> history locale detail
    where
        locale = localeOf lang
