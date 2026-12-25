{-# LANGUAGE TemplateHaskell #-}

-- | 文言：仮想帳簿（@owl sandbox@ と、仮想帳簿から出すすべての出力の表示。設計書 6.24.8）。文言の正本は @messages/cli/sandbox/@ の JSON 定義。
module Interface.Catalog.Cli.Sandbox
    ( SandboxText (..)
    , sandboxText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sandbox"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data SandboxText
    = NoBook
    | -- | name・sandbox
      Banner Text Text
    | Base Text
    | Recorded Int
    | -- | count・asOf
      Balances Int Text
    | -- | book・sandbox
      Profit Text Text
    | -- | count・tips
      Stale Int Text
    | -- | name・base・count
      Mark Text Text Int
    | -- | name・base・count
      MarkStale Text Text Int
    | -- | name・sandbox・base
      Created Text Text Text
    | HowToSwitch Text
    | -- | name・sandbox
      Switched Text Text
    | LeftSandbox
    | AlreadyBook
    | Discarded Text
    | None
    | -- | mark・sandbox・name・base・count
      Row Text Text Text Text Int
    | -- | mark・sandbox・name・base・count
      RowStale Text Text Text Text Int
    | -- | mark・sandbox
      RowUnreadable Text Text
    | InUse
    | NotInUse
    | BookSide
    | SandboxSide Text
    | NotFound Text
    | Ambiguous Text
    | Missing Text
    | MissingFix
    | BaseNotTx Text
    | Diverged
    | CommandNeedsBook Text
    | LeaveHint
    | CanonicalOnly Text
    | NotIssuable Text
    | NotNext Text
    | BlankName Text
    deriving stock (Eq, Show)


sandboxText :: Language -> SandboxText -> Text
sandboxText lang = \case
    NoBook -> noBook locale
    Banner name sandbox -> banner locale name sandbox
    Base from -> base locale from
    Recorded count -> recorded locale count
    Balances count asOf -> balances locale asOf count
    Profit inBook sandbox -> profit locale inBook sandbox
    Stale count tips -> stale locale count tips
    Mark name from count -> mark locale from count name
    MarkStale name from count -> markStale locale from count name
    Created name sandbox from -> created locale from name sandbox
    HowToSwitch sandbox -> howToSwitch locale sandbox
    Switched name sandbox -> switched locale name sandbox
    LeftSandbox -> left locale
    AlreadyBook -> alreadyBook locale
    Discarded sandbox -> discarded locale sandbox
    None -> none locale
    Row used sandbox name from count -> row locale from count used name sandbox
    RowStale used sandbox name from count -> rowStale locale from count used name sandbox
    RowUnreadable used sandbox -> rowUnreadable locale used sandbox
    InUse -> inUse locale
    NotInUse -> notInUse locale
    BookSide -> bookSide locale
    SandboxSide name -> sandboxSide locale name
    NotFound wanted -> notFound locale wanted
    Ambiguous wanted -> ambiguous locale wanted
    Missing sandbox -> missing locale sandbox
    MissingFix -> missingFix locale
    BaseNotTx wanted -> baseNotTx locale wanted
    Diverged -> diverged locale
    CommandNeedsBook sandbox -> commandNeedsBook locale sandbox
    LeaveHint -> leaveHint locale
    CanonicalOnly code -> canonicalOnly locale code
    NotIssuable code -> notIssuable locale code
    NotNext code -> notNext locale code
    BlankName code -> blankName locale code
    where
        locale = localeOf lang
