{-# LANGUAGE MultiWayIf #-}

-- | 帳簿のファイルを一度に見た結果。読み直しが要るかを内容で比べる（9.5）。
module Infrastructure.Store.Tx.Observation
    ( Observation (..)
    , SeenFile (..)
    , observe
    , StoreSnapshot (..)
    , observedFiles
    , snapshotOf
    , sameObservation
    , describes
    )
where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist)

import Data.Set qualified as Set

import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (objectCandidates)
import Infrastructure.Store.Pack (packFiles)


{- | 正本の様子：オブジェクトの候補の一覧と、自端末の Manifest・受け入れた番号の記録（@manifest-seen.toml@）のバイト列。

正本を書く処理（追記・同期の受信と昇格・統合・解決）はすべてロックの中で書き、どれもこのどれかを変える。
オブジェクトは追記だけで消さず、Manifest の @seq@ と記録の番号は増えるだけなので、同じ様子が二度現れることはない。
Pack にまとめる・書き直す（'Infrastructure.Store.Pack'）と、新しい ID の Pack が増えるので、置き場所の変更も様子に現れる。
-}
data Observation = Observation {
    -- ばらのオブジェクトの候補
    observedObjects :: [(Maybe UUID, FilePath)]
    , observedPacks :: [FilePath]
    , observedManifest :: Maybe ByteString
    , observedSeen :: SeenFile
    }


data SeenFile = SeenAbsent | SeenBytes ByteString | SeenUnreadable
    deriving stock (Eq, Show)


{- | 名前の一覧と二つのファイルだけを読む（オブジェクトのファイルごとの属性は読まない。オブジェクトの数に比例する
問い合わせを追記のたびに払わないため。設計書 12.4）。
-}
observe :: FilePath -> UUID -> IO Observation
observe root peer = do
    objects <- objectCandidates root
    packs <- packFiles root
    let
        manifest = manifestPath root peer
    manifestExists <- doesFileExist manifest
    manifestBytes <- if manifestExists then Just <$> readStrict manifest else pure Nothing
    seenExists <- doesFileExist (seenFile root)
    seen <-
        if seenExists
            then either (const SeenUnreadable) SeenBytes <$> try @IOException (readStrict (seenFile root))
            else pure SeenAbsent
    pure (Observation objects packs manifestBytes seen)


{- | 正本を読み込んだときの様子（'Observation'）と、そのときの正本の末端。読込が作り、追記が書いたものから作り直す。

読込は、読む前と後の様子が同じときだけ結果を採るので、正本はその様子の時点の状態であり、オブジェクトは
この一覧のもの、Manifest と受け入れた番号の記録はこのバイト列から読んだものである（'loadBook'）。
追記（'appendKnown'）は、ロックの中の様子がこれと同じで、判断に使った末端がこの末端と同じときだけ、読み直さずに
読み込んだ正本で判断する。

既にあるオブジェクトの中身の差し替えはここでは見分けない（オブジェクトのファイルの中身は読まない）。新しい Tx は親を
検証済みの 'TxDigest' で参照するので、差し替えは次の読込・@owl check@ で親の不一致（'ParentDigestMismatch'）か、
読めないオブジェクトとして見つかる。直すには元のファイルを戻す（バックアップから復元するか、同期で取り直す。9.4.2）。
-}
data StoreSnapshot
    = StoreSnapshot (Set FilePath) (Maybe ByteString) SeenFile [Id 'KTx]
    | -- | 様子と結び付いていない正本（読込の途中の値）。どの様子とも一致しない
      Unobserved
    deriving stock (Eq, Show)


-- | 様子のファイルの集合：ばらのオブジェクトの候補と Pack。
observedFiles :: Observation -> Set FilePath
observedFiles o = Set.fromList (map snd (observedObjects o) <> observedPacks o)


snapshotOf :: Observation -> [Id 'KTx] -> StoreSnapshot
snapshotOf o = StoreSnapshot (observedFiles o) (observedManifest o) (observedSeen o)


-- | 様子が同じか（オブジェクトの一覧・Manifest・受け入れた番号の記録のバイト列）。
sameObservation :: Observation -> Observation -> Bool
sameObservation a b =
    observedFiles a == observedFiles b
        && observedManifest a == observedManifest b
        && observedSeen a == observedSeen b


-- | 読み込んだ正本が、この様子のもので、末端が @tips@ であるか。
describes :: StoreSnapshot -> Observation -> [Id 'KTx] -> Bool
describes snapshot o tips = case snapshot of
    StoreSnapshot files manifest seen recorded ->
        files == observedFiles o
            && manifest == observedManifest o
            && seen == observedSeen o
            && recorded == tips
    Unobserved -> False
