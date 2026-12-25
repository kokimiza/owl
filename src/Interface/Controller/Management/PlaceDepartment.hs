-- | コントローラー：部門の位置の変更：一つの部門の上の部門を変えた階層の版を採用する（FR-MGT-002、MG6）。
module Interface.Controller.Management.PlaceDepartment
    ( PlaceDepartmentField (..)
    , placeDepartmentFields
    , placeDepartmentRequest
    , placeDepartmentUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Management.AdoptHierarchy (adoptHierarchy)
import Application.Port.Management.AdoptHierarchy
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data PlaceDepartmentField
    = PlaceDepartmentDepartment
    | PlaceDepartmentParent
    | PlaceDepartmentFrom
    | PlaceDepartmentReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ部門の今の値）。
placeDepartmentFields :: Text -> Text -> Day -> [(PlaceDepartmentField, Text)]
placeDepartmentFields department parent today =
    [ (PlaceDepartmentDepartment, department)
    , (PlaceDepartmentParent, parent)
    , (PlaceDepartmentFrom, showDay today)
    , (PlaceDepartmentReason, mempty)
    ]


placeDepartmentRequest
    :: Form PlaceDepartmentField -> Either [FieldError PlaceDepartmentField] AdoptHierarchyRequest
placeDepartmentRequest form =
    toEither
        ( place
            <$> text form PlaceDepartmentDepartment
            <*> optional form PlaceDepartmentParent
            <*> date form PlaceDepartmentFrom
            <*> text form PlaceDepartmentReason
        )
    where
        place department parent from = AdoptHierarchyRequest from [(department, parent)]


placeDepartmentUseCase
    :: Form PlaceDepartmentField
    -> Either [FieldError PlaceDepartmentField] (UseCase AdoptHierarchyResponse)
placeDepartmentUseCase form = (\r env s -> adoptHierarchy env s r) <$> placeDepartmentRequest form
