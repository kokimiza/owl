-- | 確定した明細の割当の変更（FR-MGT-001、MG4）。
module Application.Command.Management.RetagLineSpec (spec) where

import Test.Hspec

import Application.Command.Management.RetagLine
import Application.Port.Management.RetagLine
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (AxisRequest (..), TagRequest (..))
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "retagLine" do
    it "MG4 reports an unknown entry, axis and department at once, with the missing reason" do
        s <- withDimension
        requestErrors
            ( retagLine
                (envOn 2)
                s
                ( RetagLineRequest
                    "JE-00000000/1"
                    [TagRequest DepartmentAxisRequest "総務"]
                    [DimensionAxisRequest "案件"]
                    ""
                )
            )
            `shouldMatchList` [ UnknownReference "JE-00000000/1"
                              , UnknownDepartment "総務"
                              , UnknownReference "案件"
                              , EmptyReason "reason"
                              ]
