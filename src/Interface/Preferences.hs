{- | 利用者設定（設計書 11.7.2）：画面の言語・カラーテーマ・通信の表示の行が消えるまでの秒数。

端末ごと・利用者ごとの設定で、帳簿（Canonical Store）には入れない。秘密を含まない。
読めない設定ファイルを黙って既定値に置き換えない（NFR-REL-005）。呼び出し側が知らせてから既定値を使う。
-}
module Interface.Preferences
    ( Preferences (..)
    , Theme (..)
    , PreferencesError (..)
    , defaultPreferences
    , pulseChoices
    , sessionChoices
    , sessionLength
    , loadPreferences
    , savePreferences
    , preferencesFile
    , resolveLanguage
    , loadLanguage
    , loadChosenPreferences
    , loadDefaultActor
    , saveDefaultActor
    )
where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import Haraglide.Locale (LocalePreference (..), mkLocale, resolveLocale)
import System.Directory
    ( XdgDirectory (..)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , renameFile
    )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T

import Interface.Catalog.Language (Language (..), languageOfLocale, localeOf)


-- | 画面の色の組。
data Theme
    = -- | 業務用標準（既定。落ち着いた青と白）
      Business
    | -- | 緑の燐光
      Phosphor
    | -- | 琥珀色の端末
      Amber
    | -- | レトロ（丸い罫線と鮮やかな札）
      Retro
    | -- | コバルトペーパー（青と白）
      CobaltPaper
    | -- | インディゴクリーム（濃い青とクリーム）
      IndigoCream
    | -- | バイオレットアプリコット（紫とアプリコット）
      VioletApricot
    | -- | ピンクノワール（桃と黒紫）
      PinkNoir
    | -- | ライムサーキット（ライムと黒）
      LimeCircuit
    | -- | エメラルドアイボリー（深緑と象牙）
      EmeraldIvory
    | -- | レモンインディゴ（黄と藍）
      LemonIndigo
    | -- | ラズベリースカイ（赤紫と淡い青）
      RaspberrySky
    | -- | ミントアビス（翠と深い青緑）
      MintAbyss
    | -- | パームシルバー（パーム緑と銀）
      PalmSilver
    | -- | 色を使わない（明るさと太さだけ）
      Monochrome
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Preferences = Preferences {
    prefLanguage :: Language
    , prefTheme :: Theme
    , prefPulseSeconds :: Int
    -- ^ 通信の表示の行が消えるまでの秒数（'pulseChoices' のどれか）
    , prefDefaultActor :: Maybe Text
    -- ^ この端末の既定の利用者（Actor ID、6.25.3）。秘密ではない
    , prefSignInAtStart :: Bool
    -- ^ 画面を開いたときにサインインを求める
    , prefSessionHours :: Int
    -- ^ サインインの長さ（'sessionChoices' のどれか）
    , prefSignOutAtExit :: Bool
    -- ^ 画面を閉じるときにサインアウトする
    }
    deriving stock (Eq, Show)


data PreferencesError
    = PreferencesUnreadable FilePath
    | PreferencesNotSaved FilePath
    deriving stock (Eq, Show)


defaultPreferences :: Preferences
defaultPreferences = Preferences English Business 6 Nothing True 12 False


-- | 選べる秒数（昇順）。
pulseChoices :: [Int]
pulseChoices = [2, 4, 6, 8, 10, 15, 20, 30]


-- | 選べるサインインの長さ（時間、昇順）。最大は 12 時間（6.25.3）。
sessionChoices :: [Int]
sessionChoices = [1, 2, 4, 8, 12]


sessionLength :: Preferences -> NominalDiffTime
sessionLength p = fromIntegral (prefSessionHours p) * 60 * 60


-- | 保存先：利用者の設定のフォルダ（Windows では @%APPDATA%\\owl@）。
preferencesFile :: IO FilePath
preferencesFile = (</> "settings.json") <$> getXdgDirectory XdgConfig "owl"


-- | まだ保存していなければ既定値。読めなければ 'PreferencesUnreadable'。
loadPreferences :: FilePath -> IO (Either PreferencesError Preferences)
loadPreferences file = do
    exists <- doesFileExist file
    if not exists
        then pure (Right defaultPreferences)
        else do
            bytes <- try (BS.readFile file) :: IO (Either IOException BS.ByteString)
            pure case Aeson.decodeStrict =<< either (const Nothing) Just bytes of
                Just (Stored p) -> Right p
                Nothing -> Left (PreferencesUnreadable file)


-- | 一時ファイルに書いてから置き換える（書きかけの設定を残さない）。
savePreferences :: FilePath -> Preferences -> IO (Either PreferencesError ())
savePreferences file p = do
    written <- try do
        createDirectoryIfMissing True (takeDirectory file)
        LBS.writeFile temporary (Aeson.encode (Stored p))
        renameFile temporary file
    pure (either (\(_ :: IOException) -> Left (PreferencesNotSaved file)) Right written)
    where
        temporary = file <> ".tmp"


-- | 保存の形式（版 1）。
newtype Stored = Stored Preferences


formatVersion :: Int
formatVersion = 1


instance ToJSON Stored where
    toJSON (Stored p) =
        object
            [ "version" .= formatVersion
            , "language" .= languageCode (prefLanguage p)
            , "theme" .= themeCode (prefTheme p)
            , "pulseSeconds" .= prefPulseSeconds p
            , "defaultActor" .= prefDefaultActor p
            , "signInAtStart" .= prefSignInAtStart p
            , "sessionHours" .= prefSessionHours p
            , "signOutAtExit" .= prefSignOutAtExit p
            ]


instance FromJSON Stored where
    parseJSON = withObject "preferences" \o -> do
        version <- o .: "version"
        if version /= formatVersion
            then fail "unsupported preferences version"
            else
                fmap Stored $
                    Preferences
                        <$> (o .: "language" >>= fromCode languageCode)
                        <*> (o .: "theme" >>= fromCode themeCode)
                        <*> (o .: "pulseSeconds" >>= \s -> if s `elem` pulseChoices then pure s else fail "duration")
                        <*> o .:? "defaultActor"
                        <*> o .:? "signInAtStart" .!= prefSignInAtStart defaultPreferences
                        <*> ( o .:? "sessionHours" .!= prefSessionHours defaultPreferences
                                >>= \h -> if h `elem` sessionChoices then pure h else fail "session length"
                            )
                        <*> o .:? "signOutAtExit" .!= prefSignOutAtExit defaultPreferences


fromCode :: (Bounded a, Enum a) => (a -> Text) -> Text -> Parser a
fromCode code t = maybe (fail "unknown code") pure (lookup t [(code v, v) | v <- [minBound .. maxBound]])


languageCode :: Language -> Text
languageCode = \case
    English -> "en"
    Japanese -> "ja"


themeCode :: Theme -> Text
themeCode = \case
    Business -> "business"
    Phosphor -> "phosphor"
    Amber -> "amber"
    Retro -> "retro"
    CobaltPaper -> "cobalt-paper"
    IndigoCream -> "indigo-cream"
    VioletApricot -> "violet-apricot"
    PinkNoir -> "pink-noir"
    LimeCircuit -> "lime-circuit"
    EmeraldIvory -> "emerald-ivory"
    LemonIndigo -> "lemon-indigo"
    RaspberrySky -> "raspberry-sky"
    MintAbyss -> "mint-abyss"
    PalmSilver -> "palm-silver"
    Monochrome -> "monochrome"


{- | 言語決定の一元化（設計書 11.7.2）：保存済み設定があればそれを優先し、
なければ環境（@OWL_LANG@、@LANG@、@LC_ALL@ の順）から解決し、最後は英語（DEC-040）。
解決は haraglide の 'resolveLocale' で入口に一度だけ行う。
-}
resolveLanguage :: Maybe Language -> [Text] -> Language
resolveLanguage saved environment =
    languageOfLocale
        ( resolveLocale
            [localeOf English, localeOf Japanese]
            LocalePreference {
                preferredExplicit = localeOf <$> saved
                , preferredEnvironment = mapMaybe environmentLocale environment
                , preferredFallback = localeOf (prefLanguage defaultPreferences)
                }
        )
    where
        environmentLocale raw =
            mkLocale (T.replace "_" "-" (T.takeWhile (/= '.') raw))


-- | 設定ファイルと環境から言語を決める（CLI・起動失敗の表示用）。
loadLanguage :: IO Language
loadLanguage = prefLanguage . fst <$> loadChosenPreferences


{- | 設定を読み、言語を一元化した規則で決めて返す。
設定ファイルがまだなければ環境から言語を決める。読めなければ既定値に
環境由来の言語を当て、エラーをそのまま返す（呼び出し側が知らせる）。
-}
loadChosenPreferences :: IO (Preferences, Either PreferencesError Preferences)
loadChosenPreferences = do
    file <- preferencesFile
    exists <- doesFileExist file
    loaded <- loadPreferences file
    environment <-
        mapMaybe id
            <$> traverse lookupEnv ["OWL_LANG", "LANG", "LC_ALL"]
    let
        saved = case loaded of
            Right p | exists -> Just (prefLanguage p)
            _ -> Nothing
        base = either (const defaultPreferences) id loaded
        chosen =
            base {
                prefLanguage =
                    resolveLanguage saved (map T.pack environment)
                }
    pure (chosen, loaded)


-- | 既定の利用者（Actor ID の文字列）。設定が読めなければ 'Nothing'。
loadDefaultActor :: IO (Maybe Text)
loadDefaultActor = do
    file <- preferencesFile
    loaded <- loadPreferences file
    pure (either (const Nothing) prefDefaultActor loaded)


{- | 既定の利用者を保存する。他の設定は今使っている値を保つ（まだ保存していなければ、言語は環境から決めた値）。
設定が読めなければ、上書きせずに理由を返す。
-}
saveDefaultActor :: Text -> IO (Either PreferencesError ())
saveDefaultActor actor =
    loadChosenPreferences >>= \case
        (_, Left unreadable) -> pure (Left unreadable)
        (chosen, Right _) -> do
            file <- preferencesFile
            savePreferences file chosen {prefDefaultActor = Just actor}
