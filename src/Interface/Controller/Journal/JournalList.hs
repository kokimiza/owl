-- | コントローラー：仕訳の一覧の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
module Interface.Controller.Journal.JournalList
    ( JournalKey (..)
    )
where


data JournalKey
    = JournalPrevious
    | JournalNext
    | NewTransaction
    | ReverseSelected
    | ExplainSelected
    | OpenMasterFromJournal
    | OpenSettings
    | OpenExplore
    | OpenFinance
    | OpenManagement
    | OpenExport
    | FilterJournal
    | JournalPagePrevious
    | JournalPageNext
    | ApproveSelected
    | StartSignIn
    | StartSignOut
    | JournalHelp
    | Quit
    deriving stock (Bounded, Enum, Eq, Ord, Show)
