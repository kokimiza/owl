{- | コントローラー：操作の主体（設計書 10.3・6.25.2）。帳簿を、この端末で操作している利用者として開く。

主体の段は、有効なサインインがあれば「サインイン中」、なければ @--actor@ か端末の既定の利用者の「登録した利用者」、
登録した利用者に当たらなければ「名乗り」とする。承認を求める操作と @--approve@ では、スマートフォンでの確認を通す。
-}
module Interface.Controller.Subject
    ( openAs
    , openBookAs
    , declaredName
    , withPhone
    , resolveActor
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Environment (lookupEnv)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as TIO

import Domain.Actor (ActorId)
import Domain.Shared.Actor (Actor, claimedActor, declaredUser)
import Domain.Shared.Id (parseId)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Domain.Shared.Text (isBlank)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Actor (actorAmbiguousText, actorNotFoundText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (Subject (..))
import Interface.Controller.Sandbox.Working (onBookOnly)
import Interface.Preferences (loadDefaultActor)
import Interface.Presenter.Actor.Manage (failed, presentApprovalRequest)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Query.ActorView (ActorView (..), actorViews)


-- | 使っている帳簿（正本か仮想帳簿）を、この端末で操作している利用者として開く。@--actor@ に当たる利用者がいなければ開かない。
openAs :: Language -> Subject -> KeyStore -> UUID -> FilePath -> IO (Either Outcome OpenBook)
openAs = openedBy openWorkingBook


-- | 正本を開く。仮想帳簿を使っていれば、正本でだけ使えるコマンドとして断る（6.24.8）。
openBookAs :: Language -> Subject -> KeyStore -> UUID -> FilePath -> IO (Either Outcome OpenBook)
openBookAs lang subject keys peer root = onBookOnly lang root (openedBy openBook lang subject keys peer root)


openedBy
    :: (KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook))
    -> Language
    -> Subject
    -> KeyStore
    -> UUID
    -> FilePath
    -> IO (Either Outcome OpenBook)
openedBy open lang subject keys peer root = do
    name <- declaredName
    open keys peer (declaredUser name) root >>= \case
        Left e -> pure (Left (Outcome (presentFailure lang plainLabels (NotSaved e)) 4))
        Right book -> case traverse (resolveActor lang book) (subjectActor subject) of
            Left outcome -> pure (Left outcome)
            Right chosen -> do
                usual <- (>>= parseId) <$> loadDefaultActor
                (claim, _) <- currentClaim book chosen usual
                pure
                    (Right (withPhone lang (claimedActor claim) (subjectApprove subject) book {openedActor = claim}))


-- | 登録外の名前：@OWL_USER@、なければ OS の利用者名。
declaredName :: IO Text
declaredName = do
    found <- traverse lookupEnv ["OWL_USER", "USERNAME", "USER"]
    pure . maybe defaultActorName T.pack . listToMaybe $
        [name | Just name <- found, not (isBlank (T.pack name))]


-- | 承認が要るときに、何を承認するかを示してからスマートフォンでの確認を求めるようにする。
withPhone :: Language -> Maybe ActorId -> Bool -> OpenBook -> OpenBook
withPhone lang actor always book =
    book {openedPresence = Just (phonePresence passkeyOptions announce actor always)}
    where
        announce = traverse_ (TIO.hPutStrLn stderr) . presentApprovalRequest lang


-- | 利用者を、表示名・ID・短縮 ID から一人に決める。
resolveActor :: Language -> OpenBook -> Text -> Either Outcome ActorId
resolveActor lang session text =
    case filter matches views of
        [view] -> Right (actorViewId view)
        [] -> case resolveId text (map actorViewId views) of
            Resolved actor -> Right actor
            Ambiguous _ -> Left (failed (actorAmbiguousText lang text) 2)
            _ -> Left (failed (actorNotFoundText lang text) 1)
        _ -> Left (failed (actorAmbiguousText lang text) 2)
    where
        views = actorViews (openedState session)
        matches view =
            actorViewName view == text
                || parseId text == Just (actorViewId view)
