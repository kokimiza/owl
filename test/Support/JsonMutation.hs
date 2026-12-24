-- | 保存形式の厳しさを確かめるための JSON の変異。
module Support.JsonMutation (fieldMutations) where

import Data.Aeson (Value (..), toJSON)
import Data.Foldable (toList)

import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap


-- | 中のどこかのオブジェクト一つに、知らない欄を足した値と、欄を一つ消した値のすべて（どこを変えたかの説明付き）。
fieldMutations :: Value -> [(String, Value)]
fieldMutations = go ""
    where
        go path = \case
            Object o ->
                (path <> "+unknown", Object (KeyMap.insert "unknown" Null o))
                    : [(path <> "-" <> Key.toString k, Object (KeyMap.delete k o)) | k <- KeyMap.keys o]
                        <> [ (place, Object (KeyMap.insert k changed o))
                           | (k, v) <- KeyMap.toList o
                           , (place, changed) <- go (path <> "." <> Key.toString k) v
                           ]
            Array xs ->
                [ (place, toJSON [if i == n then changed else x | (i, x) <- zip [0 ..] elements])
                | (n, v) <- zip [0 :: Int ..] elements
                , (place, changed) <- go (path <> "[" <> show n <> "]") v
                ]
                where
                    elements = toList xs
            _ -> []
