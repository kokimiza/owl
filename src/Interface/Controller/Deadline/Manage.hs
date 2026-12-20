{- | 期限の入口（@owl deadlines@、設計書 6.27, FR-DLN-003〜005）。

帳簿を開き、期間内の期限を根拠付きで示す。完了記録と取消はユースケースに
任せ、同梱の法令規則の採用は規則データを読んでユースケースへ渡す。
業務規則は持たない。
-}
module Interface.Controller.Deadline.Manage
    ( runDeadlines
    )
where

import Control.Monad (filterM)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (addGregorianYearsClip)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, getCurrentDirectory)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))

import Data.Text qualified as T

import Application.Command.Deadline.CompleteDeadline (completeDeadline)
import Application.Command.Deadline.ReopenDeadline (reopenDeadline)
import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Port.Deadline.CompleteDeadline
    ( CompleteDeadlineRequest (..)
    , responseCompletedDeadline
    )
import Application.Port.Deadline.ReopenDeadline
    ( ReopenDeadlineRequest (..)
    , responseReopenedDeadline
    )
import Application.Port.LegalRule.AdoptRuleSet
    ( AdoptRuleSetRequest (..)
    , responseRuleCount
    , responseRuleSetVersion
    )
import Domain.Book (BookState)
import Domain.Deadline (deadlineCompletedOn)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Infrastructure.RuleData (loadRuleSet)
import Interface.Catalog.Cli.Deadline
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (bundledRuleSetPath, bundledRulesDirectory, defaultActorName)
import Interface.Cli (DeadlinesAction (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Deadline.List (presentDeadlines)
import Interface.Presenter.Failure (labelsFor, plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Paths_owl (getDataFileName)
import Query.DeadlineView (DeadlineView (..), deadlineView)


runDeadlines :: Language -> KeyStore -> UUID -> FilePath -> DeadlinesAction -> IO Outcome
runDeadlines lang keys peer root action =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> run lang book action


run :: Language -> OpenBook -> DeadlinesAction -> IO Outcome
run lang book = \case
    ListDeadlinesAction fromInput endInput showAll -> do
        today <- localDay . zonedTimeToLocalTime <$> getZonedTime
        let
            from = fromMaybe today fromInput
            end = fromMaybe (addGregorianYearsClip 1 from) endInput
            view = deadlineView from end state
            shown
                | showAll = view
                | otherwise =
                    view {
                        viewDeadlines =
                            filter (isNothing . deadlineCompletedOn) (viewDeadlines view)
                        }
        pure (success (presentDeadlines lang today from end state shown))
    CompleteDeadlineAction shown on note -> do
        today <- localDay . zonedTimeToLocalTime <$> getZonedTime
        write
            ( \env s ->
                completeDeadline env s (CompleteDeadlineRequest shown (fromMaybe today on) note)
            )
            (\response -> [completedText lang (responseCompletedDeadline response)])
    ReopenDeadlineAction shown reason ->
        write
            (\env s -> reopenDeadline env s (ReopenDeadlineRequest shown reason))
            (\response -> [reopenedText lang (responseReopenedDeadline response)])
    AdoptRulesAction dirInput -> do
        dir <- maybe bundledRulesDir pure dirInput
        loadRuleSet dir >>= \case
            Left err ->
                pure (Outcome (Notice Failed [adoptFailedText lang (T.show err)]) 1)
            Right set ->
                write
                    (\env s -> adoptRuleSet env s (AdoptRuleSetRequest set))
                    ( \response ->
                        [ adoptedText
                            lang
                            (responseRuleSetVersion response)
                            (responseRuleCount response)
                        ]
                    )
    where
        state = openedState book
        success shown = Outcome (Notice Succeeded shown) 0
        write
            :: forall r
             . (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (r -> [Text])
            -> IO Outcome
        write useCase shown =
            runUseCase book useCase >>= \case
                Left failure -> pure (Outcome (presentFailure lang (labelsFor state) failure) 1)
                Right (_, response) -> pure (success (shown response))


{- | 同梱の規則の場所。インストール先になければ、実行ファイルと作業フォルダの
祖先から @rules/jp@ を探す（開発時に dist-newstyle の実行ファイルを直接叩く場合）。
-}
bundledRulesDir :: IO FilePath
bundledRulesDir = do
    installed <- takeDirectory <$> getDataFileName bundledRuleSetPath
    exe <- getExecutablePath
    cwd <- getCurrentDirectory
    let
        candidates =
            installed
                : [ ancestor </> bundledRulesDirectory
                  | start <- [takeDirectory exe, cwd]
                  , ancestor <- ancestors start
                  ]
    existing <- filterM doesDirectoryExist candidates
    pure
        ( maybe
            bundledRulesDirectory
            id
            ( case existing of
                path : _ -> Just path
                [] -> Nothing
            )
        )
    where
        ancestors dir =
            dir : if parent == dir then [] else ancestors parent
            where
                parent = takeDirectory dir
