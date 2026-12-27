-- | 同じ相手の二重の登録かもしれない取引先の点検（設計書 7 章 CHK-MST-06）。
module Domain.Book.LookAlikeCounterpartySpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Domain.Book
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyId
    , CounterpartyInput (..)
    , mkInvoiceRegistrationNumber
    , namedCounterparty
    )
import Domain.Shared.Check
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.RecordedBook


party :: Int -> CounterpartyId
party n = mkId (960 + n)


-- | 名称と、あれば登録番号で取引先を登録する。
registering :: Int -> Text -> Maybe Text -> BookCommand
registering n name number =
    WriteCounterparty
        ( RegisterCounterparty
            (party n)
            (namedCounterparty name) {counterpartyRegistration = mkInvoiceRegistrationNumber =<< number}
        )


one, other :: Maybe Text
one = Just "T1234567890123"
other = Just "T9876543210987"


listed :: [BookCommand] -> IO [(CheckStatus, [[Int]])]
listed commands = do
    state <- recorded (const commands)
    pure
        [ ( checkStatus c
          , [[n | n <- [1 .. 4], RefCounterparty (party n) `elem` refs] | Finding refs <- checkFindings c]
          )
        | c <- checkBook emptyCheckInputs state
        , checkId c == "CHK-MST-06"
        ]


spec :: Spec
spec = describe "CHK-MST-06 FR-MST-004 二重の登録かもしれない取引先" do
    it "lists the same name registered twice, for information only" do
        listed [registering 1 "機材商事" Nothing, registering 2 " 機材商事 " Nothing]
            `shouldReturn` [(Info, [[1, 2]])]
        requiresAcknowledgement Info `shouldBe` False
    it "lists the same registration number under two names" $
        listed [registering 1 "機材商事" one, registering 2 "機材商事株式会社" one] `shouldReturn` [(Info, [[1, 2]])]
    it "lists the same name when only one has a registration number" $
        listed [registering 1 "機材商事" one, registering 2 "機材商事" Nothing] `shouldReturn` [(Info, [[1, 2]])]
    it "does not list the same name with different registration numbers, nor different names" $
        listed [registering 1 "機材商事" one, registering 2 "機材商事" other, registering 3 "撮影商会" Nothing]
            `shouldReturn` [(Passed, [])]
    it "lists the same name and number once" $
        listed [registering 1 "機材商事" one, registering 2 "機材商事" one] `shouldReturn` [(Info, [[1, 2]])]
    it "lists the one without a number next to every counterparty it could be" $
        listed [registering 1 "機材商事" one, registering 2 "機材商事" other, registering 3 "機材商事" Nothing]
            `shouldReturn` [(Info, [[1, 2, 3]])]
    it "disappears once one of them is deactivated" $
        listed
            [ registering 1 "機材商事" Nothing
            , registering 2 "機材商事" Nothing
            , WriteCounterparty (DeactivateCounterparty (party 2) why)
            ]
            `shouldReturn` [(Passed, [])]
    it "does not apply to a book without counterparties" $
        listed [] `shouldReturn` [(NotApplicable, [])]
