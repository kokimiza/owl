-- | 画面・同期のプロセスの起動の構文（@owl [オプション] [帳簿]@・@owl serve@、設計書 11.7.1・9.9.1）。
module Interface.Cli.Launch
    ( Service (..)
    , serviceOptions
    , serviceCommand
    , Launch (..)
    , NetworkChoice (..)
    , parseLaunch
    )
where

import Control.Monad (guard)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Cli.Args
import Interface.Cli.Command


-- | 同期のプロセスの帳簿・待ち受けるアドレス・接続する相手（まだ読んでいない文字列）。
data Service = Service {
    serviceBook :: FilePath
    , serviceListen :: Text
    , serviceDial :: [Text]
    }
    deriving stock (Eq, Show)


-- | 帳簿のほかの引数。起動するプロセスに渡す（'parseInvocation' で読み戻せる）。
serviceOptions :: Service -> [String]
serviceOptions service =
    ["--listen", T.unpack (serviceListen service)]
        <> concat [["--dial", T.unpack peer] | peer <- serviceDial service]


serviceCommand :: [String] -> Maybe Service
serviceCommand args = do
    (book, a) <- parsed [] ["--dial"] ["--listen"] args
    guard (null (positional a))
    pure (Service book (fromMaybe defaultListen (text "--listen" a)) (many "--dial" a))


data Launch = Launch {
    launchBook :: FilePath
    , launchNetwork :: NetworkChoice
    }
    deriving stock (Eq, Show)


data NetworkChoice
    = NetworkOff
    | NetworkDemo
    | -- | 待ち受けるアドレスと、接続する相手のアドレス（まだ読んでいない文字列）
      NetworkLive Text [Text]
    deriving stock (Eq, Show)


parseLaunch :: [String] -> Either LaunchError Launch
parseLaunch = go (Chosen Nothing False False Nothing [])
    where
        go chosen = \case
            [] -> finish chosen
            "--offline" : rest -> go chosen {offline = True} rest
            "--network-demo" : rest -> go chosen {demo = True} rest
            "--listen" : value : rest -> case listen chosen of
                Nothing -> go chosen {listen = Just (T.pack value)} rest
                Just _ -> Left ConflictingOptions
            "--dial" : value : rest -> go chosen {dial = dial chosen <> [T.pack value]} rest
            [option@"--listen"] -> Left (MissingValue option)
            [option@"--dial"] -> Left (MissingValue option)
            option : _ | "--" `isPrefixOf` option -> Left (UnknownOption option)
            dir : rest -> case book chosen of
                Nothing -> go chosen {book = Just dir} rest
                Just _ -> Left (ExtraArgument dir)
        finish chosen
            | offline chosen && demo chosen = Left ConflictingOptions
            | (offline chosen || demo chosen) && (isJust (listen chosen) || not (null (dial chosen))) =
                Left ConflictingOptions
            | otherwise = Right (Launch (fromMaybe "." (book chosen)) network)
            where
                network
                    | offline chosen = NetworkOff
                    | demo chosen = NetworkDemo
                    | otherwise = NetworkLive (fromMaybe defaultListen (listen chosen)) (dial chosen)


-- | 同じ LAN の端末から届くよう、すべてのアドレスで待ち受ける（設計書 9.10.1）。
defaultListen :: Text
defaultListen = "0.0.0.0:4433"


data Chosen = Chosen {
    book :: Maybe FilePath
    , offline :: Bool
    , demo :: Bool
    , listen :: Maybe Text
    , dial :: [Text]
    }
