-- | 復旧コードの確認：語を隠してから尋ねる（設計書 9.8.5、FR-BOOK-001）。
module Interface.Controller.Book.RecoverySpec (spec) where

import Data.ByteString (ByteString)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.OpenBook
import Interface.Catalog.Book.Recovery (recoveryPreface)
import Interface.Catalog.Keys (recoveryFormKeys, shownRecoveryKeys)
import Interface.Catalog.Language (Language)
import Interface.Controller.Book.Recovery
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Keys (ScreenKeys (..), everyAction, keyHints)
import Interface.Forms (FormKind (..), formPreface)


-- | 端末で起きたこと。
data Step = Shown | Asked RecoveryCheck | Mismatched
    deriving stock (Eq, Show)


wordAt :: Int -> RecoveryCode -> ByteString
wordAt n code = foldMap TE.encodeUtf8 (take 1 (drop (n - 1) (recoveryWords code)))


-- | 尋ねられるたびに @answers@ を順に使って答える。使い切ったら入力の終わり。
conversation
    :: RecoveryCode -> [RecoveryCheck -> (ByteString, ByteString)] -> IO (Bool, [Step])
conversation code answers = do
    steps <- newIORef []
    left <- newIORef answers
    confirmed <-
        confirmHidden (True <$ note steps Shown) (reply steps left) (True <$ note steps Mismatched) code
    (confirmed,) . reverse <$> readIORef steps
    where
        note :: IORef [Step] -> Step -> IO ()
        note steps step = modifyIORef' steps (step :)
        reply steps left check = do
            note steps (Asked check)
            readIORef left >>= \case
                [] -> pure Nothing
                next : rest -> Just (next check) <$ modifyIORef' left (const rest)


spec :: Spec
spec = describe "9.8.5 FR-BOOK-001 confirming the recovery code with the words hidden" $ do
    let
        right code check = (wordAt (askedFirst check) code, wordAt (askedSecond check) code)
        wrong _ = ("zzzz", "zzzz")
        kinds = map \case
            Shown -> 'S'
            Asked _ -> 'A'
            Mismatched -> 'R'
    it "asks once after hiding the words, and accepts the right ones" $ do
        code <- newRecoveryCode
        (confirmed, steps) <- conversation code [right code]
        (confirmed, kinds steps) `shouldBe` (True, "SA" :: String)
    it "shows the words again after a wrong answer, and asks for places chosen anew" $ do
        code <- newRecoveryCode
        (confirmed, steps) <- conversation code (replicate 20 wrong <> [right code])
        (confirmed, kinds steps) `shouldBe` (True, concat (replicate 20 "SAR") <> "SA")
        let
            asked = [c | Asked c <- steps]
        filter (/= foldr const (RecoveryCheck 0 0) asked) asked `shouldNotBe` []
    it "is not confirmed when the input ends at the question" $ do
        code <- newRecoveryCode
        (confirmed, steps) <- conversation code [wrong]
        (confirmed, kinds steps) `shouldBe` (False, "SARSA" :: String)
    it "asks nothing when the input ends while the words are shown or before showing them again" $ do
        code <- newRecoveryCode
        confirmHidden (pure False) (\_ -> fail "asked") (pure True) code `shouldReturn` False
        confirmHidden (pure True) (pure . Just . wrong) (pure False) code `shouldReturn` False
    it "shows every word on the first screen and none of them on the question" $ do
        code <- newRecoveryCode
        check <- chooseRecoveryCheck code
        let
            shown lang = foldMap T.words (recoveryPreface lang (recoveryWords code)) :: [Text]
            asking lang = formPreface lang (RecoveryForm code check mempty)
            languages = [minBound .. maxBound] :: [Language]
            numbered = concat [[T.show n <> ".", w] | (n, w) <- zip [1 :: Int ..] (recoveryWords code)]
        [(lang, w) | lang <- languages, w <- numbered, w `notElem` shown lang] `shouldBe` []
        map (null . asking) languages `shouldBe` map (const False) languages
        -- 尋ねる画面の文は語に依らない
        other <- newRecoveryCode
        map asking languages
            `shouldBe` [formPreface lang (RecoveryForm other check mempty) | lang <- languages]
    it "explains the keys: Enter hides the words, and Esc at the question shows them again" $ do
        let
            languages = [minBound .. maxBound] :: [Language]
        map (length . keyHints . shownRecoveryKeys) languages `shouldBe` map (const 2) languages
        [ lang
          | lang <- languages
          , describeKey (recoveryFormKeys lang) CancelForm
                `elem` [describeKey (recoveryFormKeys lang) k | k <- everyAction, k /= CancelForm]
          ]
            `shouldBe` []
