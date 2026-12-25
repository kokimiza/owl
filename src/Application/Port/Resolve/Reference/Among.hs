-- | 既知の識別子の中から短縮 ID を一意に解決する（UX-015）。
module Application.Port.Resolve.Reference.Among
    ( resolveAmong
    , renameReference
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Error
import Domain.Shared.Id (HasPrefix (..), Id)
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)


-- | 既知の識別子の中から一意に解決する。候補が複数あれば曖昧として拒否する。
resolveAmong :: HasPrefix k => [Id k] -> Text -> Either [RequestError] (Id k)
resolveAmong known text = case resolveId text known of
    Resolved i -> Right i
    Ambiguous candidates -> Left [AmbiguousReference text (map (displayIdAmong known) candidates)]
    NotFound -> Left [UnknownReference text]
    TooShort -> Left [TooShortReference text]
    WrongKind _ -> Left [WrongReferenceKind text]
    Malformed -> Left [MalformedReference text]


renameReference :: Text -> RequestError -> RequestError
renameReference text = \case
    UnknownReference _ -> UnknownReference text
    AmbiguousReference _ candidates -> AmbiguousReference text candidates
    WrongReferenceKind _ -> WrongReferenceKind text
    MalformedReference _ -> MalformedReference text
    TooShortReference _ -> TooShortReference text
    other -> other
