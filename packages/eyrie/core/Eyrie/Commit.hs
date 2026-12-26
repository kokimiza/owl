-- | 採否の計算が使う、コミットの欄（足跡、設計書 3.2）。本文は含まない。
module Eyrie.Commit
    ( CommitId
    , commitId
    , commitIdBytes
    , Principal (..)
    , Enrolment (..)
    , Control (..)
    , Signed (..)
    , Lineage (..)
    , Footprint (..)
    , parentsOf
    , signedBy
    , controlsOf
    , reliance
    )
where

import Data.ByteString (ByteString)
import Data.ByteString.Short (ShortByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set


-- | コミットの同一性。本文のダイジェスト（32 バイト）。
newtype CommitId = CommitId ShortByteString
    deriving newtype (Eq, Ord)


instance Show CommitId where
    show = LBS8.unpack . Builder.toLazyByteString . Builder.byteStringHex . BS.take 8 . commitIdBytes


-- | 長さが 32 バイトでなければ作らない。
commitId :: ByteString -> Maybe CommitId
commitId bytes
    | BS.length bytes == 32 = Just (CommitId (SBS.toShort bytes))
    | otherwise = Nothing


commitIdBytes :: CommitId -> ByteString
commitIdBytes (CommitId bytes) = SBS.fromShort bytes


-- | 登録されたもの（端末・利用者・鍵など）。登録したイベントの位置で識別する（FR-EYR-114）。
data Principal = Principal {
    enrolledIn :: CommitId
    , enrolledAt :: Int
    }
    deriving stock (Eq, Ord, Show)


data Enrolment permission = Enrolment {
    grants :: Set permission
    , succeeds :: Maybe Principal
    -- ^ 引き継ぐ元の登録。元が失効すれば、これも信頼を失う
    }
    deriving stock (Eq, Ord, Show)


-- | ほかのコミットの採否を変えるイベント。権限を足すものはない（足すときは、引き継ぐ登録をする）。
data Control permission
    = Enrol (Enrolment permission)
    | Revoke Principal
    | Withdraw Principal (Set permission)
    deriving stock (Eq, Ord, Show)


data Signed permission = Signed {
    author :: Principal
    , relies :: Map Principal (Set permission)
    -- ^ 著者を含む、頼る主体と、それぞれに要る権限
    }
    deriving stock (Eq, Show)


-- | 種類ごとの、親と固有の欄。支配イベントは、イベントの番号で引く。
data Lineage permission
    = Root (Signed permission) (Map Int (Control permission))
    | Events CommitId (Signed permission) (Map Int (Control permission))
    | Merge (Set CommitId)
    | -- | 親・外すコミット
      Resolution (Set CommitId) (Set CommitId) (Signed permission)
    deriving stock (Eq, Show)


data Footprint permission = Footprint {
    identity :: CommitId
    , lineage :: Lineage permission
    }
    deriving stock (Eq, Show)


parentsOf :: Lineage permission -> [CommitId]
parentsOf = \case
    Root _ _ -> []
    Events parent _ _ -> [parent]
    Merge parents -> Set.toAscList parents
    Resolution parents _ _ -> Set.toAscList parents


signedBy :: Lineage permission -> Maybe (Signed permission)
signedBy = \case
    Root signed _ -> Just signed
    Events _ signed _ -> Just signed
    Merge _ -> Nothing
    Resolution _ _ signed -> Just signed


controlsOf :: Lineage permission -> Map Int (Control permission)
controlsOf = \case
    Root _ controls -> controls
    Events _ _ controls -> controls
    Merge _ -> Map.empty
    Resolution {} -> Map.empty


-- | 著者は、要る権限がなくても、必ず頼る主体に数える。
reliance :: Ord permission => Signed permission -> Map Principal (Set permission)
reliance signed = Map.insertWith Set.union (author signed) Set.empty (relies signed)
