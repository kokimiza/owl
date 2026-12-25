-- | 辿れなかった理由（設計書 11.3）。
module Interface.Presenter.Traceability.Explain.Failure
    ( presentTraceError
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Reference (displayLineIn)
import Domain.Book (BookState, bookLedger)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Interface.Presenter.Traceability.Explain.Display
import Query.Traceability


presentTraceError :: Language -> BookState -> TraceError -> Text
presentTraceError lang state = \case
    UnknownNode ref -> unknownNodeText lang (displayNode state ref)
    InvalidGraphQuery detail -> invalidQueryText lang detail
    InvalidHistory detail -> historyInvalidText lang detail
    NotOpenItem line -> notOpenItemText lang (displayLineIn (bookLedger state) line)
