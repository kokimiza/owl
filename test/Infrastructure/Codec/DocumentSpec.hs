-- | イベントと、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。
module Infrastructure.Codec.DocumentSpec (spec) where

import Control.Monad.State.Strict (evalState, state)
import Data.Aeson (eitherDecodeStrict)
import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Eyrie
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Event (DomainEvent)
import Infrastructure.Codec
import Infrastructure.Codec.Document
import Infrastructure.Codec.Redactable (Slot (..), replaceSlots, slotsOf)
import Infrastructure.Format.Fixture (bodyWithEvent, eventsPath, fileLines)
import Support.Fixtures (expectJust, expectRight)


-- | すべての種類のイベントの見本（docs/data-format/events.jsonl）。
samples :: IO [DomainEvent]
samples = do
    published <- fileLines eventsPath
    foldMap bodyEvents <$> traverse (expectRight "an event" . decoded) published
    where
        decoded line = eitherDecodeStrict line >>= bodyWithEvent >>= decodeTxBody


commit :: Int -> Maybe CommitId
commit n = commitId (DigestName "sha256/commit/1") (BS.replicate 31 7 <> BS.singleton (fromIntegral n))


-- | 抹消できる値を、現れる順に番号を付けた参照へ替える。eyrie が規則に渡す形。
referred :: CommitId -> [Typed Plain] -> [Typed ValueRef]
referred here documents = evalState (traverse (traverse (const next)) documents) 0
    where
        next = state \n -> (ValueRef here n, n + 1)


-- | 抹消できる欄を一つだけ持つ、小さな文書。
withField :: Text -> Document r -> Maybe (Document r)
withField name value = Fields . (`Map.singleton` value) <$> fieldName name


spec :: Spec
spec = describe "Infrastructure.Codec.Document" $ do
    it "gives every kind of event back from the document that carries its texts" $ do
        events <- samples
        length events `shouldSatisfy` (> 150)
        for_ events \event ->
            (toDocument event >>= fromDocument writtenText) `shouldBe` Right event
    it "names each document after the kind of event, and gives the version of the event format" $ do
        documents <- samples >>= traverse (expectRight "a document" . toDocument)
        Set.fromList (map (fromInt53 . typeVersion) documents)
            `shouldBe` Set.singleton (toInteger eventVersion)
        Set.fromList (map typeName documents)
            `shouldSatisfy` Set.isSubsetOf (Set.fromList ["AccountEvent", "JournalEvent", "FactEvent"])
    it "keeps apart the erasable texts, and only them, in the order of the numbers of the values" $ do
        events <- samples
        documents <- traverse (expectRight "a document" . toDocument) events
        let
            texts = [text | Typed _ _ document <- documents, Written text <- toList document]
        length texts `shouldSatisfy` (> 30)
        texts `shouldBe` map slotText (slotsOf (map toStored events))
    it "writes an empty text as it is, with nothing to erase" $ do
        events <- samples
        let
            blank event = either (const []) pure (traverse parseStored (replaceSlots (\_ _ -> "") [toStored event]))
            blanked =
                concat (concatMap blank (filter (not . null . slotsOf . pure . toStored) events)) :: [DomainEvent]
        length blanked `shouldSatisfy` (> 5)
        for_ blanked \event -> do
            document <- expectRight "a document" (toDocument event)
            length document `shouldBe` 0
            fromDocument writtenText document `shouldBe` Right event
    it "hands the rules a mark in place of each erasable text, a different one for each value" $ do
        events <- samples
        documents <- traverse (expectRight "a document" . toDocument) events
        here <- expectJust "a commit" (commit 1)
        elsewhere <- expectJust "another commit" (commit 2)
        let
            marksIn commit' = do
                veiled <-
                    expectRight "events" (traverse (fromDocument (Right . markOf)) (referred commit' documents))
                pure (map slotText (slotsOf (map toStored veiled)))
            hidden = map slotText (slotsOf (map toStored events))
        marks <- (<>) <$> marksIn here <*> marksIn elsewhere
        length marks `shouldBe` 2 * length hidden
        Set.size (Set.fromList marks) `shouldBe` length marks
        Set.fromList marks `Set.intersection` Set.fromList hidden `shouldBe` Set.empty
    describe "refuses a document that does not have the one agreed form" $ do
        let
            refused label document =
                it label $ do
                    built <- expectJust "a document" document
                    fromDocument writtenText built `shouldSatisfy` isLeft
            version' = int53 (toInteger eventVersion)
            -- 欄の中身だけを替えた、取引先の事実の代わりの最小の形
            nested name value = Typed "FactEvent" <$> version' <*> withField name value
        it "an erasable text written as it is, which could never be erased" $ do
            built <- expectJust "a document" (nested "description" (Written "山田太郎"))
            fromDocument writtenText built `shouldBe` Left "抹消できる値になっていない：description"
        it "an erasable value in a field that cannot be erased" $ do
            built <- expectJust "a document" (nested "amount" (Redactable (Written "1200")))
            fromDocument writtenText built `shouldBe` Left "抹消できない欄に、抹消できる値がある"
        for_ [("empty", Written ""), ("not a text", Flag True), ("absent", Null)] \(label, content) ->
            it ("an erasable value that is " <> label) $ do
                documents <- samples >>= traverse (expectRight "a document" . toDocument)
                let
                    emptied = [content <$ document | document <- documents, not (null document)]
                length emptied `shouldSatisfy` (> 10)
                for_ emptied \document ->
                    fromDocument writtenText document `shouldBe` Left "抹消できる値が、空でない文字列でない"
        refused "a kind of event that is not known" (Typed "Unheard" <$> version' <*> Just Null)
        it "a field that is not known, in any kind of event" $ do
            extra <- expectJust "a name" (fieldName "unheard")
            documents <- samples >>= traverse (expectRight "a document" . toDocument)
            let
                widened =
                    [ d {typedValue = Fields (Map.insert extra Null fields)} | d@(Typed _ _ (Fields fields)) <- documents
                    ]
            length widened `shouldSatisfy` (> 100)
            for_ widened \document -> fromDocument writtenText document `shouldSatisfy` isLeft
        it "a newer version of the event format, and advises an update" $ do
            newer <- expectJust "a version" (int53 (toInteger eventVersion + 1))
            document <-
                samples >>= expectJust "an event" . listToMaybe >>= expectRight "a document" . toDocument
            first isUnsupported (fromDocument writtenText document {typeVersion = newer}) `shouldBe` Left True
