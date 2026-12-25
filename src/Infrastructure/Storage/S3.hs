{- | S3 互換オブジェクトストレージの Storage Provider（設計書 6.21.3・9.12.1）。

- 認証情報はここでは持たない。呼び出し側が OS の資格情報ストアから読み、
  'S3Credentials' として渡す（FR-STG-007）。識別情報・ログ・要求の見出しに秘密鍵を出さない。
- 署名は AWS Signature Version 4。輸送（'S3Transport'）を差し替えられるので、
  実 S3 なしに疑似 S3 で検証できる。
- 既定の輸送は HTTP/1.1。**https のエンドポイントは未対応として拒否する**
  （TLS の依存を足す判断はレビュー待ち。黙って平文に落とさない）。
  平文 HTTP では原本を暗号化して置くこと（9.12.2）が前提になる。
- 削除・移動は対応しない（capabilities に入れない。ST2）。
- 保持機能は確認できたものだけを 'S.ConfirmedAt' とし、他は未確認（ST5）。
-}
module Infrastructure.Storage.S3
    ( S3Config
    , mkS3Config
    , s3Endpoint
    , s3Region
    , s3Bucket
    , s3Prefix
    , s3Identity
    , s3Input
    , s3Capabilities
    , S3Credentials (..)
    , encodeCredentials
    , decodeCredentials
    , S3Request (..)
    , S3Response (..)
    , S3Transport (..)
    , signRequest
    , putObject
    , deleteObject
    , getObject
    , headObject
    , listObjects
    , checkRetention
    , httpTransport
    , parseHttpResponse
    , renderHttpRequest
    )
where

import Infrastructure.Storage.S3.Config
import Infrastructure.Storage.S3.Http
import Infrastructure.Storage.S3.Object
import Infrastructure.Storage.S3.Signature

