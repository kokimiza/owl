{- | 文言：説明系の照会（@owl trace@・@owl graph@・@owl explain@、設計書 6.13・11.2）。
文言の正本は @messages/traceability/explain/@ の JSON 定義。
-}
module Interface.Catalog.Traceability.Explain
    ( module Interface.Catalog.Traceability.Explain.Heading
    , module Interface.Catalog.Traceability.Explain.Label
    , module Interface.Catalog.Traceability.Explain.Failure
    , module Interface.Catalog.Traceability.Explain.Relation
    , module Interface.Catalog.Traceability.Explain.Kind
    , module Interface.Catalog.Traceability.Explain.Gap
    , module Interface.Catalog.Traceability.Explain.Decision
    )
where

import Interface.Catalog.Traceability.Explain.Decision
import Interface.Catalog.Traceability.Explain.Failure
import Interface.Catalog.Traceability.Explain.Gap
import Interface.Catalog.Traceability.Explain.Heading
import Interface.Catalog.Traceability.Explain.Kind
import Interface.Catalog.Traceability.Explain.Label
import Interface.Catalog.Traceability.Explain.Relation

