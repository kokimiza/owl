-- | 分析軸・部門のある帳簿。
module Support.Classification
    ( withDimension
    , withDepartments
    , managementOf
    , openedOn
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)

import Application.Command.Env (Committed (..))
import Application.Command.Management.AddDimensionValue
import Application.Command.Management.RegisterDepartment
import Application.Command.Management.RegisterDimension
import Application.Port.Management.AddDimensionValue
import Application.Port.Management.RegisterDepartment
import Application.Port.Management.RegisterDimension
import Domain.Book (bookManagement)
import Domain.Book.State (BookState)
import Domain.Management (ManagementState)
import Support.AppFixtures


openedOn :: Day
openedOn = fromGregorian 2027 1 1


-- | 分析軸「製品」と、その値 A（2027-01-01 から 2027-06-30 まで）。
withDimension :: IO BookState
withDimension = do
    s <- bookCreated
    c <- expectCommitted (registerDimension (envOn 70) s (RegisterDimensionRequest "製品"))
    committedState
        <$> expectCommitted
            ( addDimensionValue
                (envOn 71)
                (committedState c)
                (AddDimensionValueRequest "製品" "A" "製品 A" openedOn (Just (fromGregorian 2027 6 30)))
            )


-- | 本部・営業・開発の三つの部門（階層はまだない）と、それぞれの短縮 ID。
withDepartments :: IO (BookState, [Text])
withDepartments = do
    s <- bookCreated
    go s [] (zip [80 ..] [("H", "本部"), ("S", "営業"), ("D", "開発")])
    where
        go s found = \case
            [] -> pure (s, reverse found)
            (seed, (code, name)) : rest -> do
                c <-
                    expectCommitted (registerDepartment (envOn seed) s (RegisterDepartmentRequest code name openedOn))
                go (committedState c) (responseDepartment (committedResponse c) : found) rest


managementOf :: Committed r -> ManagementState
managementOf = bookManagement . committedState
