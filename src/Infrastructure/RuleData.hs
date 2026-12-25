{- | 同梱する法令の規則のデータ（設計書 6.19.1、@rules/<jurisdiction>/<rule-id>\@<version>.toml@）の読込。

規則は 1 版 1 ファイルの TOML で、組の版は同じフォルダーの @rule-set.toml@ に書く。
知らない鍵は誤りとして拒否する（書き間違いを黙って無視しない）。割合は 2 進の浮動小数点を通さず、10 進の文字列から正確に読む。
読み込んだ規則は 'mkRuleSet' で検査してから返す（出典・確認日・値の範囲・版の重複）。
-}
module Infrastructure.RuleData
    ( RuleDataError (..)
    , decodeRule
    , decodeRuleSetVersion
    , loadRuleSet
    , bundledRulesDir
    , documentKindNames
    , acquisitionMethodNames
    )
where

import Control.Exception (IOException, try)
import Data.List (sort)
import Data.Text (Text)
import System.Directory (listDirectory)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import Toml.Schema (FromValue (..))

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Toml qualified

import Domain.LegalRule
    ( LegalRule (..)
    , RuleSet
    , RuleSetVersion
    , mkRuleSet
    , ruleIdText
    , ruleVersionNumber
    )
import Infrastructure.DataFile (findDataFile)
import Infrastructure.RuleData.Applicability
import Infrastructure.RuleData.Failure
import Infrastructure.RuleData.Table


ruleSetFile :: FilePath
ruleSetFile = "rule-set.toml"


{- | 同梱の法令規則（日本）のフォルダ（'findDataFile'）。見つからなければ作業フォルダからの相対の場所を返し、
読込（'loadRuleSet'）の失敗として場所を示す。
-}
bundledRulesDir :: IO FilePath
bundledRulesDir = either (const bundledRules) takeDirectory <$> findDataFile (bundledRules </> "rule-set.toml")
    where
        bundledRules = "rules" </> "jp"


-- | フォルダーの規則を一つの組として読む。
loadRuleSet :: FilePath -> IO (Either RuleDataError RuleSet)
loadRuleSet dir = do
    listed <- try (listDirectory dir)
    case listed of
        Left e -> pure (Left (RuleDataUnreadable dir (T.show (e :: IOException))))
        Right names -> do
            version <- readWith decodeRuleSetVersion (dir </> ruleSetFile)
            rules <-
                traverse readRule [dir </> n | n <- sort names, takeExtension n == ".toml", n /= ruleSetFile]
            pure do
                v <- version
                rs <- sequenceA rules
                either (Left . RuleSetInvalid) Right (mkRuleSet v rs)
    where
        readRule path = do
            decoded <- readWith decodeRule path
            pure do
                rule <- decoded
                if takeFileName path
                    == T.unpack
                        (ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule)) <> ".toml")
                    then Right rule
                    else Left (RuleFileNameMismatch path (ruleId rule) (ruleVersion rule))
        readWith decoder path = do
            bytes <- try (BS.readFile path)
            pure case bytes of
                Left e -> Left (RuleDataUnreadable path (T.show (e :: IOException)))
                Right b -> case TE.decodeUtf8' b of
                    Left e -> Left (RuleDataUnreadable path (T.show e))
                    Right t -> either (Left . RuleFileInvalid path) Right (decoder t)


decodeRule :: Text -> Either [String] LegalRule
decodeRule = fmap (\(RuleFile r) -> r) . strictly


decodeRuleSetVersion :: Text -> Either [String] RuleSetVersion
decodeRuleSetVersion = fmap (\(SetFile v) -> v) . strictly


-- | 警告（知らない鍵など）も誤りとして扱う。
strictly :: FromValue a => Text -> Either [String] a
strictly t = case Toml.decode t of
    Toml.Failure es -> Left es
    Toml.Success [] a -> Right a
    Toml.Success ws _ -> Left ws
