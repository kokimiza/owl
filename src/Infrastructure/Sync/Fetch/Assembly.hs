-- | 断片の組み立て（設計書 9.11.8）。
module Infrastructure.Sync.Fetch.Assembly
    ( EvidenceAssembly (..)
    , emptyEvidenceAssembly
    , addEvidenceChunk
    , assemblyComplete
    , assemblyBytes
    )
where

import Data.ByteString (ByteString)
import Data.Word (Word64)

import Data.ByteString qualified as BS


-- * 区切りの組み立て


{- | 取得中の原本。区切りは順にだけ受け付け、全体の長さは最初の区切りで固定する。
平文はメモリ上だけに持ち、完了してハッシュが合うまで保存しない。区切りは逆順に持つ。
-}
data EvidenceAssembly = EvidenceAssembly {
    assemblyChunks :: [ByteString]
    , assemblyNextOffset :: Word64
    , assemblyTotal :: Maybe Word64
    }
    deriving stock (Eq, Show)


emptyEvidenceAssembly :: EvidenceAssembly
emptyEvidenceAssembly = EvidenceAssembly [] 0 Nothing


{- | 復号した区切りを足す。位置が続きでない、全体の長さが変わる、
全体を超える、途中で空の区切りが来る場合は 'Nothing'。
-}
addEvidenceChunk
    :: EvidenceAssembly -> Word64 -> Word64 -> ByteString -> Maybe EvidenceAssembly
addEvidenceChunk assembly offset total chunk
    | offset /= assemblyNextOffset assembly = Nothing
    | maybe False (/= total) (assemblyTotal assembly) = Nothing
    | offset > total = Nothing
    | fromIntegral (BS.length chunk) > total - offset = Nothing
    | BS.null chunk && offset < total = Nothing
    | otherwise =
        Just
            EvidenceAssembly {
                assemblyChunks = chunk : assemblyChunks assembly
                , assemblyNextOffset = offset + fromIntegral (BS.length chunk)
                , assemblyTotal = Just total
                }


assemblyComplete :: EvidenceAssembly -> Bool
assemblyComplete assembly =
    assemblyTotal assembly == Just (assemblyNextOffset assembly)


assemblyBytes :: EvidenceAssembly -> ByteString
assemblyBytes = BS.concat . reverse . assemblyChunks
