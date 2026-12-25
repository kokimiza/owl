-- | イベントの形式の見本（DR-041・DR-043）のテスト。
module Infrastructure.Format.EventSpec (spec) where

import Control.Monad (when)
import Data.Aeson (eitherDecodeStrict)
import Data.Foldable (for_)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map

import Domain.Shared.Epoch (Epoch (..))
import Infrastructure.Codec
import Infrastructure.Format.Fixture
import Support.Fixtures (expectRight)


spec :: Spec
spec = do
    describe "DR-041 DR-043 イベントの形式の見本" $ beforeAll prepareEvents do
        it "reads every published event and writes it back as the same bytes" \_ -> do
            published <- fileLines eventsPath
            length published `shouldSatisfy` (> 150)
            for_ published \line -> do
                event <- expectRight "the event" (eitherDecodeStrict line)
                decoded <- expectRight (BC.unpack line) (bodyWithEvent event >>= decodeTxBody)
                reencoded <-
                    expectRight
                        "the encoded event"
                        (encodeTxBody (const Nothing) (uuidOf 1) (Epoch 1) (bodyHeader decoded) (bodyEvents decoded))
                -- 固定した行と、いまの符号化
                Right reencoded `shouldBe` bodyWithEvent event
                LBS.toStrict (canonicalJson event) `shouldBe` line
        it "publishes an example of every kind of event" \_ -> do
            published <- fileLines eventsPath
            current <- currentSamples
            let
                tags = [tag | line <- published, Right event <- [eitherDecodeStrict line], Just tag <- [eventTag event]]
            tags `shouldBe` Map.keys (Map.fromList [(t, ()) | t <- tags])
            tags `shouldBe` Map.keys current
        it "publishes every type, constructor and field an event can hold" \_ -> do
            published <- fileLines schemaPath
            current <- schemaLines
            length published `shouldSatisfy` (> 300)
            published `shouldBe` current
    where
        prepareEvents = do
            update <- writing
            when update do
                published <- fileLines eventsPath
                current <- currentSamples
                let
                    kept =
                        Map.fromList
                            [ (tag, line)
                            | line <- published
                            , Right event <- [eitherDecodeStrict line]
                            , Just tag <- [eventTag event]
                            ]
                BS.writeFile eventsPath (BC.unlines (Map.elems (Map.union kept current)))
                schemaLines >>= BS.writeFile schemaPath . BC.unlines
