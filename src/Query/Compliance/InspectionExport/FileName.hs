-- | 原本の出力ファイル名（設計書 6.20.8）。
module Query.Compliance.InspectionExport.FileName
    ( humanFileName
    )
where

import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Evidence (artifactMediaType, artifactOriginalName, originalArtifact)
import Query.EvidenceSearch (EvidenceSearchView (..))


{- | 原本の出力ファイル名：連番・取引年月日・取引先・元の名前・拡張子。
拡張子が元の名前になければメディア種別から付ける。
-}
humanFileName :: Int -> EvidenceSearchView -> Text
humanFileName index view =
    T.intercalate
        "_"
        (filter (not . T.null) [serial, datePart, partyPart, basePart])
        <> extension
    where
        e = original view
        artifact = originalArtifact e
        originalName = artifactOriginalName artifact
        serial = T.justifyRight 3 '0' (T.show index)
        datePart = maybe "日付未確認" T.show (transactionDay view)
        partyPart = sanitize (fromMaybe "" (counterparty view))
        (base, ext) = splitExtension originalName
        basePart = sanitize base
        extension
            | not (T.null ext) = "." <> sanitize ext
            | otherwise = mediaExtension (artifactMediaType artifact)
        splitExtension value = case T.breakOnEnd "." value of
            (before, after)
                | not (T.null before)
                , T.length after <= 10
                , T.all isAlphaNum after ->
                    (T.dropEnd 1 before, after)
            _ -> (value, "")
        sanitize =
            T.map (\c -> if c `elem` ("\\/:*?\"<>| \t\n\r" :: String) then '_' else c)
                . T.strip
        mediaExtension = \case
            "application/pdf" -> ".pdf"
            "image/png" -> ".png"
            "image/jpeg" -> ".jpg"
            "image/gif" -> ".gif"
            "text/csv" -> ".csv"
            "text/plain" -> ".txt"
            "application/json" -> ".json"
            "application/xml" -> ".xml"
            "text/xml" -> ".xml"
            _ -> ".bin"
