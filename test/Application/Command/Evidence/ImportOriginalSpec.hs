module Application.Command.Evidence.ImportOriginalSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Data.Set qualified as Set

import Application.Command.Env
import Application.Command.Evidence.ImportOriginal
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Port.Evidence.ImportOriginal
import Application.Port.Master.RegisterCounterparty
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Domain.Book (BookState, bookCounterparties, bookEvidence)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Shared.Id (displayId)
import Support.AppFixtures (bookCreated, envOn, isRejected, requestErrors, supplierRequest)
import Support.Fixtures (expectJust, expectRight)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


spec :: Spec
spec = describe "acquireOriginal" do
    it "ST2 refuses an acquisition claiming verification on an unsupported provider" do
        state <- bookCreated
        request <- importOf (envOn 2) S.LocalFilesystem E.noDocumentFields
        isRejected (acquireOriginal (envOn 2) state request) `shouldBe` True
    describe "FR-MST-004 links the evidence to the master in the same record" do
        it "by the registered name, keeping what the document says" do
            state <- withParties ["得意先A"]
            e <- acquired state "得意先A"
            E.evidenceCounterparty e `shouldBe` onlyParty state
            E.readField E.dfCounterpartyName e `shouldBe` E.ConfirmedValue "得意先A"
        it "by the id, recording the registered name and not the id" do
            state <- withParties ["得意先A"]
            party <- expectJust "counterparty" (onlyParty state)
            e <- acquired state (displayId party)
            E.evidenceCounterparty e `shouldBe` Just party
            E.readField E.dfCounterpartyName e `shouldBe` E.ConfirmedValue "得意先A"
        it "leaves a name that is not registered as the document says, without a link" do
            state <- withParties ["得意先A"]
            e <- acquired state "得意先B"
            E.evidenceCounterparty e `shouldBe` Nothing
            E.readField E.dfCounterpartyName e `shouldBe` E.ConfirmedValue "得意先B"
        it "refuses an id that is not registered" do
            state <- withParties ["得意先A"]
            request <- requestFor "CP-00000000"
            requestErrors (acquireOriginal (envOn 9) state request) `shouldSatisfy` (not . null)
    where
        onlyParty state = case findAllCounterparties (bookCounterparties state) of
            [c] -> Just (counterpartyId c)
            _ -> Nothing
        requestFor name =
            importOf (envOn 9) S.ExternalDisk E.noDocumentFields {E.dfCounterpartyName = Just name}
        acquired :: BookState -> Text -> IO E.Evidence
        acquired state name = do
            request <- requestFor name
            done <- expectRight "import" (acquireOriginal (envOn 9) state request)
            expectJust "evidence" (E.findEvidence (committedResponse done) (bookEvidence (committedState done)))


withParties :: [Text] -> IO BookState
withParties names = do
    book <- bookCreated
    foldr
        ( \(n, name) earlier -> do
            state <- earlier
            committedState
                <$> expectRight
                    "register"
                    (registerCounterparty (envOn n) state (RegisterCounterpartyRequest supplierRequest {cpName = name}))
        )
        (pure book)
        (zip [3 ..] names)


importOf :: CommandEnv -> S.ProviderType -> E.DocumentFields -> IO ImportOriginalRequest
importOf env kind fields = do
    identity <- maybe (fail "identity") pure (S.mkStorageIdentity "volume")
    let
        acquisition = E.Acquisition E.ElectronicTransaction (envRecordedAt env) (envActor env) Nothing Nothing
        input =
            E.EvidenceInput
                (freshId 5 env)
                (E.hashContent "data")
                4
                "text/plain"
                "invoice"
                acquisition
                E.Invoice
                Nothing
                Nothing
    pure
        ( ImportOriginalRequest
            (freshId 4 env)
            input
            fields
            (S.StorageInput kind identity (Set.fromList [S.VerifyObject | kind == S.ExternalDisk]) [])
            (S.SealedLocator "sealed")
        )
