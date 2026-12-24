-- | プレゼンター：期限の完了記録（FR-DLN-005）の応答。
module Interface.Presenter.Deadline.CompleteDeadline
    ( presentCompleteDeadline
    )
where

import Application.Port.Deadline.CompleteDeadline (CompleteDeadlineResponse (..))
import Interface.Catalog.Deadline.CompleteDeadline (completeDeadlineDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentCompleteDeadline :: Language -> CompleteDeadlineResponse -> Notice
presentCompleteDeadline lang response = Notice Succeeded [completeDeadlineDoneText lang (responseCompletedDeadline response)]
