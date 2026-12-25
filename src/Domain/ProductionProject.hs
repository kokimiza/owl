{- | 制作プロジェクト（設計書 6.28）。

長期間の制作を経て収益を得る事業の単位。登録・状態遷移（制作中→完成→
公開、または制作中→中止。PD1）と制作費の累計だけを持つ薄い集約で、
資産計上・償却・Asset 台帳との連携（PD2）は収益化の時点で一次資料で
裏取りしてから足す。中止には回収可能性の評価を含む理由が必須（PD3）。
-}
module Domain.ProductionProject
    ( ProductionProjectId
    , ProductionProjectInput (..)
    , ProjectStateKind (..)
    , ProductionCost (..)
    , ProductionProject
    , productionProjectIdOf
    , productionProjectInputOf
    , projectStateOf
    , productionCostsOf
    , productionCostTotal
    , ProductionProjectState
    , emptyProductionProjects
    , findProductionProject
    , findAllProductionProjects
    , ProductionProjectCommand (..)
    , ProductionProjectEvent (..)
    , ProductionProjectError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..), functionalMoney)
import Domain.Shared.Validation (check, toEither)


type ProductionProjectId = Id 'KProductionProject


data ProductionProjectInput = ProductionProjectInput {
    projectTitle :: Text
    , projectStartedOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data ProjectStateKind
    = Producing
    | Completed Day
    | Released Day
    | Abandoned Day Text
    deriving stock (Data, Eq, Generic, Show)


-- | 制作費の記録。仕訳とは別の集計の材料で、資産計上の根拠にはしない。
data ProductionCost = ProductionCost {
    costOn :: Day
    , costAmount :: Money
    , costNote :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data ProductionProject = ProductionProject {
    productionProjectIdOf :: ProductionProjectId
    , productionProjectInputOf :: ProductionProjectInput
    , projectStateOf :: ProjectStateKind
    , productionCostsOf :: [ProductionCost]
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 制作費累計。
productionCostTotal :: ProductionProject -> Money
productionCostTotal p = functionalMoney (sum (map (minor . costAmount) (productionCostsOf p)))


newtype ProductionProjectState
    = ProductionProjectState (Map ProductionProjectId ProductionProject)
    deriving stock (Data, Eq, Generic, Show)


emptyProductionProjects :: ProductionProjectState
emptyProductionProjects = ProductionProjectState Map.empty


findProductionProject
    :: ProductionProjectId -> ProductionProjectState -> Maybe ProductionProject
findProductionProject i (ProductionProjectState m) = Map.lookup i m


findAllProductionProjects :: ProductionProjectState -> [ProductionProject]
findAllProductionProjects (ProductionProjectState m) = Map.elems m


data ProductionProjectCommand
    = RegisterProductionProject ProductionProjectId ProductionProjectInput
    | RecordProductionCost ProductionProjectId Day Money Text
    | CompleteProductionProject ProductionProjectId Day
    | ReleaseProductionProject ProductionProjectId Day
    | AbandonProductionProject ProductionProjectId Day Text
    deriving stock (Data, Eq, Generic, Show)


data ProductionProjectEvent
    = ProductionProjectRegistered ProductionProjectId ProductionProjectInput
    | ProductionCostRecorded ProductionProjectId ProductionCost
    | ProductionProjectCompleted ProductionProjectId Day
    | ProductionProjectReleased ProductionProjectId Day
    | ProductionProjectAbandoned ProductionProjectId Day Text
    deriving stock (Data, Eq, Generic, Show)


data ProductionProjectError
    = ProductionProjectAlreadyRegistered ProductionProjectId
    | ProductionProjectNotFound ProductionProjectId
    | BlankProjectTitle
    | InvalidProductionCost ProductionProjectId
    | BlankCostNote ProductionProjectId
    | InvalidProjectTransition ProductionProjectId
    | ProjectClosed ProductionProjectId
    | ProjectDateOutOfOrder ProductionProjectId
    | AbandonReasonRequired ProductionProjectId
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ProductionProjectCommand
    -> ProductionProjectState
    -> Either [ProductionProjectError] [ProductionProjectEvent]
decide command state = case command of
    RegisterProductionProject i input ->
        toEither $
            [ProductionProjectRegistered i input]
                <$ ( check
                        (isNothing (findProductionProject i state))
                        (ProductionProjectAlreadyRegistered i)
                        *> check (not (blank (projectTitle input))) BlankProjectTitle
                   )
    RecordProductionCost i day amount note -> withProject i \p ->
        toEither $
            [ProductionCostRecorded i (ProductionCost day amount note)]
                <$ ( check (not (closed p)) (ProjectClosed i)
                        *> check
                            (currency amount == JPY && minor amount > 0)
                            (InvalidProductionCost i)
                        *> check (not (blank note)) (BlankCostNote i)
                        *> check
                            (projectStartedOn (productionProjectInputOf p) <= day)
                            (ProjectDateOutOfOrder i)
                   )
    CompleteProductionProject i day -> withProject i \p ->
        toEither $
            [ProductionProjectCompleted i day]
                <$ ( check (projectStateOf p == Producing) (InvalidProjectTransition i)
                        *> check
                            (projectStartedOn (productionProjectInputOf p) <= day)
                            (ProjectDateOutOfOrder i)
                   )
    ReleaseProductionProject i day -> withProject i \p ->
        toEither $
            [ProductionProjectReleased i day]
                <$ case projectStateOf p of
                    Completed completedOn ->
                        check (completedOn <= day) (ProjectDateOutOfOrder i)
                    _ -> check False (InvalidProjectTransition i)
    AbandonProductionProject i day reason -> withProject i \p ->
        toEither $
            [ProductionProjectAbandoned i day reason]
                <$ ( check (projectStateOf p == Producing) (InvalidProjectTransition i)
                        *> check (not (blank reason)) (AbandonReasonRequired i)
                        *> check
                            (projectStartedOn (productionProjectInputOf p) <= day)
                            (ProjectDateOutOfOrder i)
                   )
    where
        blank = T.null . T.strip
        closed p = case projectStateOf p of
            Released _ -> True
            Abandoned _ _ -> True
            _ -> False
        withProject i k =
            maybe (Left [ProductionProjectNotFound i]) k (findProductionProject i state)


applyEvent :: ProductionProjectState -> ProductionProjectEvent -> ProductionProjectState
applyEvent (ProductionProjectState m) = \case
    ProductionProjectRegistered i input ->
        ProductionProjectState (Map.insert i (ProductionProject i input Producing []) m)
    ProductionCostRecorded i cost ->
        adjust i (\p -> p {productionCostsOf = productionCostsOf p <> [cost]})
    ProductionProjectCompleted i day -> adjust i (\p -> p {projectStateOf = Completed day})
    ProductionProjectReleased i day -> adjust i (\p -> p {projectStateOf = Released day})
    ProductionProjectAbandoned i day reason ->
        adjust i (\p -> p {projectStateOf = Abandoned day reason})
    where
        adjust i f = ProductionProjectState (Map.adjust f i m)
