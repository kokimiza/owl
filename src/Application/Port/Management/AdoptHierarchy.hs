-- | 部門階層の版の採用（FR-MGT-002）：リクエストとレスポンス（Port）。
module Application.Port.Management.AdoptHierarchy
    ( AdoptHierarchyRequest (..)
    , AdoptHierarchyResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | @ahFrom@ は適用開始日。
data AdoptHierarchyRequest = AdoptHierarchyRequest {
    ahFrom :: Day
    , ahParents :: [(Text, Maybe Text)]
    -- ^ 部門と、その上の部門（なければ最上位）
    , ahReason :: Text
    }
    deriving stock (Eq, Show)


newtype AdoptHierarchyResponse = AdoptHierarchyResponse {responseHierarchy :: Text}
    deriving stock (Eq, Show)
