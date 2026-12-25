-- | 一つの入力欄の画面の定義：題・送ってからの処理・欄の名前・欄が受けるマスタ（FR-MST-007）と、送ったときに行うこと。
module Interface.Forms.Definition
    ( FormDefinition (..)
    , Attempt (..)
    , masterDefinition
    )
where

import Data.Text (Text)

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Language (Language)
import Interface.Controller.Book.CreateBook (BookField)
import Interface.Controller.Form (FieldError, Form)
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Presenter.Notice (Notice (..))


data FormDefinition f = FormDefinition {
    definedTitle :: Language -> Text
    , definedActivity :: Activity
    , definedLabel :: Language -> f -> Text
    , definedLookup :: f -> Maybe Lookup
    , definedAttempt :: Language -> Form f -> Attempt f
    }


-- | 送った入力欄で行うこと。
data Attempt f
    = -- | 詰め替えたユースケースと、結果の示し方
      forall r. Execute (r -> Notice) (Either [FieldError f] (UseCase r))
    | -- | 帳簿の鍵を用意してから、帳簿の作成を送る
      PrepareThen RecoveryCode (Form BookField)
    | Decline Notice


-- | マスタの編集の画面。マスタの参照を受ける欄は、あれば 'definedLookup' で足す。
masterDefinition
    :: (Language -> Text)
    -> (Language -> f -> Text)
    -> (Language -> r -> Notice)
    -> (Form f -> Either [FieldError f] (UseCase r))
    -> FormDefinition f
masterDefinition title label present useCase =
    FormDefinition {
        definedTitle = title
        , definedActivity = SavingMaster
        , definedLabel = label
        , definedLookup = const Nothing
        , definedAttempt = \lang form -> Execute (present lang) (useCase form)
        }
