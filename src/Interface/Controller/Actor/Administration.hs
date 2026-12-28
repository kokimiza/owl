-- | 利用者を管理する操作に共通の部分。
module Interface.Controller.Actor.Administration
    ( administer
    , actorNameOf
    )
where

import Data.Bifunctor (first)
import Data.Text (Text)

import Domain.Actor (ActorId, actorNameIn)
import Domain.Book (bookActors)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language)
import Interface.Presenter.Actor.Manage (presentActorFailure)
import Interface.Presenter.Book.Maintenance (Outcome)


-- | 管理の操作を実行する。方針が承認を求めれば 'runUseCase' がパスキーの承認を通し、失敗したら変更しない。
administer :: Language -> OpenBook -> UseCase r -> IO (Either Outcome (OpenBook, r))
administer lang session useCase =
    first (presentActorFailure lang) <$> runUseCase session useCase


actorNameOf :: OpenBook -> ActorId -> Text
actorNameOf = actorNameIn . bookActors . openedState
