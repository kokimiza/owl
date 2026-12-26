{- | この端末が保存オブジェクトを検証したことの証明（設計書 9.13.1）。

ファイルのバイト列のハッシュを持つ。同じバイト列なら、復号の結果も署名と正規形の検証の結果も以前と同じなので、
検証を省いてよい（'Infrastructure.Store.Object.decodeKnownObject'）。

作ってよいのは次の二か所だけ（'LayerSpec' で import を確かめる）：

- 'Infrastructure.Store.Object'：署名と正規形を検証した直後
- 'Infrastructure.Store.AttestationCache'：この端末だけが持つ鍵で認証したキャッシュを読んだとき

ほかのモジュールは 'Infrastructure.Store.Object' が公開する抽象の型として受け渡すだけにする。
-}
module Infrastructure.Store.Attestation
    ( Attestation (..)
    )
where

import Domain.Shared.Digest (ObjectHash)


newtype Attestation = Attestation ObjectHash
    deriving stock (Eq, Show)
