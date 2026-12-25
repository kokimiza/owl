-- | 書き出しの欄を出すか、伏せるか。
module Query.Export.Classification.Field
    ( FieldExport (..)
    , TypeFields
    , shown
    , partly
    )
where

import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map


{- | 欄を出すか、伏せるか。伏せた欄は欠落として示す（'Query.Export.OmissionAuthenticationMaterial'）。
認証の材料（パスキーの署名・公開鍵、招待の秘密のハッシュ）は会計の説明に要らず、出すと悪用の足掛かりになる。
-}
data FieldExport = ExportField | WithheldAuthentication
    deriving stock (Eq, Show)


-- | 型名（モジュール名を含む）と、その欄の扱い。
type TypeFields = (String, Map String FieldExport)


-- | すべての欄を出す型。
shown :: String -> [String] -> TypeFields
shown name exported = partly name exported []


-- | 認証の材料の欄（三つ目の引数）だけを伏せる型。
partly :: String -> [String] -> [String] -> TypeFields
partly name exported withheld =
    ( name
    , Map.fromList (map (,ExportField) exported <> map (,WithheldAuthentication) withheld)
    )
