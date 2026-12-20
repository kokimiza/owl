-- | プレゼンター：期限の完了記録の取消（FR-DLN-005）の応答。
module Interface.Presenter.Deadline.ReopenDeadline
    ( presentReopenDeadline
    )
where

import Application.Port.Deadline.ReopenDeadline (ReopenDeadlineResponse (..))
import Interface.Catalog.Deadline.ReopenDeadline (reopenDeadlineDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentReopenDeadline :: Language -> ReopenDeadlineResponse -> Notice
presentReopenDeadline lang response = Notice Succeeded [reopenDeadlineDoneText lang (responseReopenedDeadline response)]
