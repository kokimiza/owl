-- | 引数で受け取る秘密の値。
module Interface.Cli.Secret
    ( SecretText (..)
    )
where

import Data.Text (Text)


-- | 招待コード。中身を表示しない（設計書 11.5）。
newtype SecretText = SecretText {secretText :: Text}
    deriving stock Eq


instance Show SecretText where
    show _ = "<招待コード>"
