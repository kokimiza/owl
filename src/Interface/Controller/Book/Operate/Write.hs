-- | 一つのユースケースと、その結果の示し方（設計書 11.2）。
module Interface.Controller.Book.Operate.Write
    ( Write (..)
    , with
    , none
    )
where

import Data.Text (Text)

import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Domain.Book (BookState)
import Interface.Catalog.Cli.Operation (Done (..))


-- | 一つのユースケースと、その応答から示す識別子と、確定後の帳簿から添える行。
data Write
    = forall r. Write
        (CommandEnv -> BookState -> Either AppError (Committed r))
        Done
        (r -> [Text])
        (BookState -> r -> [Text])


-- | ユースケースにリクエストを渡す。
with
    :: (CommandEnv -> BookState -> request -> result) -> request -> CommandEnv -> BookState -> result
with handler request env state = handler env state request


-- | 識別子のほかに添える行はない。
none :: BookState -> r -> [Text]
none _ _ = []
