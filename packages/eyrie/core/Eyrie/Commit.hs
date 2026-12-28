{- | 採否の計算が使う、コミットの欄（足跡、設計書 3.2）。本文は含まない。

どの欄も、作るときに計算し終える。先送りした値が、読み終えた本文をつかまないようにするため（NFR-EYR-014）。
-}
module Eyrie.Commit
    ( DigestName (..)
    , CommitId
    , commitId
    , digestName
    , commitIdBytes
    , Principal (..)
    , KeyName
    , keyName
    , keyNameBytes
    , Enrolment (..)
    , Proof (..)
    , Enrollee (..)
    , Control (..)
    , Signed (..)
    , Lineage (..)
    , Footprint (..)
    , parentsOf
    , signedBy
    , signersOf
    , controlsOf
    , reliance
    )
where

import Data.ByteString (ByteString)
import Data.ByteString.Short (ShortByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.String (IsString)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set


-- | ダイジェストの方式の名前。用途と版を含む（FR-EYR-106）。
newtype DigestName = DigestName Text
    deriving newtype (Eq, IsString, Ord, Show)


-- | コミットの同一性。本文のダイジェスト（32 バイト）と、その方式。方式の名前、値の順に並ぶ（FR-EYR-107）。
data CommitId = CommitId !DigestName !ShortByteString
    deriving stock (Eq, Ord)


instance Show CommitId where
    show = LBS8.unpack . Builder.toLazyByteString . Builder.byteStringHex . BS.take 8 . commitIdBytes


-- | 長さが 32 バイトでなければ作らない。
commitId :: DigestName -> ByteString -> Maybe CommitId
commitId method bytes
    | BS.length bytes == 32 = Just (CommitId method (SBS.toShort bytes))
    | otherwise = Nothing


digestName :: CommitId -> DigestName
digestName (CommitId method _) = method


commitIdBytes :: CommitId -> ByteString
commitIdBytes (CommitId _ bytes) = SBS.fromShort bytes


-- | 登録されたもの（端末・利用者・鍵など）。登録したイベントの位置で識別する（FR-EYR-114）。
data Principal = Principal {
    enrolledIn :: !CommitId
    , enrolledAt :: !Int
    }
    deriving stock (Eq, Ord, Show)


-- | 記録の鍵の名前。鍵の中身から計算した 16 バイト（設計書 2.2）。番号と違い、別の鍵が同じ名前になることはない。
newtype KeyName = KeyName ShortByteString
    deriving newtype (Eq, Ord)


instance Show KeyName where
    show = LBS8.unpack . Builder.toLazyByteString . Builder.byteStringHex . keyNameBytes


-- | 長さが 16 バイトでなければ作らない。
keyName :: ByteString -> Maybe KeyName
keyName bytes
    | BS.length bytes == 16 = Just (KeyName (SBS.toShort bytes))
    | otherwise = Nothing


keyNameBytes :: KeyName -> ByteString
keyNameBytes (KeyName bytes) = SBS.fromShort bytes


data Enrolment permission = Enrolment {
    grants :: !(Set permission)
    , succeeds :: !(Maybe Principal)
    -- ^ 引き継ぐ元の登録。元が失効すれば、これも信頼を失う
    , proof :: !Proof
    }
    deriving stock (Eq, Ord, Show)


{- | この主体の権限を使ったことを、何で確かめるか（FR-EYR-142）。

権限を求めずに頼るなら、有効であることだけが条件になる。使える力は増えないので、どれでも署名は要らない。弱い順に並べる。
-}
data Proof
    = {- | 確かめるものがない。鍵を持たない主体（利用者、許しなど）に使う。頼ったことは何の証明にもならないので、
      ほかに何を求めるかは、利用側が決める
      -}
      NoProof
    | -- | その主体の署名。著者でないなら、連名の署名が要る
      ItsSignature
    | {- | 上と同じで、登録するコミットにも、その主体の署名が要る（FR-EYR-143）。鍵を持つ本人が、登録に同意したことを示す。
      権限には数えない。そのコミットの時点では、まだ登録がないからである
      -}
      ItsSignatureThroughout
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | コミットの中から指す、登録した主体。コミットは自分の識別子を本文に書けないので、同じコミットで登録したものはイベントの番号で指す。
data Enrollee
    = Enrolled !Principal
    | EnrolledHere !Int
    deriving stock (Eq, Ord, Show)


-- | ほかのコミットの採否を変えるイベント。権限を足すものはない（足すときは、引き継ぐ登録をする）。
data Control permission
    = Enrol !(Enrolment permission)
    | -- | 一度だけ使える主体。使うコミットは、必ず後継を一つ登録する（FR-EYR-132）
      EnrolForOneUse !(Set permission)
    | Revoke !Principal
    | Withdraw !Principal !(Set permission)
    | -- | 記録の鍵を渡した（FR-EYR-130）
      Entrust !KeyName !(Set Enrollee)
    deriving stock (Eq, Ord, Show)


data Signed permission = Signed {
    author :: !Principal
    , cosigners :: !(Set Principal)
    {- ^ 著者のほかに署名した主体。本文に書いてあり、履歴に入れる前に、全員の署名を確かめる。同じコミットで登録した
    主体も入る
    -}
    , relies :: !(Map Principal (Set permission))
    -- ^ 著者を含む、頼る主体と、それぞれに要る権限
    }
    deriving stock (Eq, Show)


-- | 種類ごとの、親と固有の欄。支配イベントは、イベントの番号で引く。
data Lineage permission
    = Root !(Signed permission) !(Map Int (Control permission))
    | Events !CommitId !(Signed permission) !(Map Int (Control permission))
    | Merge !(Set CommitId)
    | -- | 親・外すコミット
      Resolution !(Set CommitId) !(Set CommitId) !(Signed permission)
    deriving stock (Eq, Show)


data Footprint permission = Footprint {
    identity :: !CommitId
    , lineage :: !(Lineage permission)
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


-- | 署名した主体のすべて。
signersOf :: Signed permission -> Set Principal
signersOf signed = Set.insert (author signed) (cosigners signed)


controlsOf :: Lineage permission -> Map Int (Control permission)
controlsOf = \case
    Root _ controls -> controls
    Events _ _ controls -> controls
    Merge _ -> Map.empty
    Resolution {} -> Map.empty


-- | 著者は、要る権限がなくても、必ず頼る主体に数える。
reliance :: Ord permission => Signed permission -> Map Principal (Set permission)
reliance signed = Map.insertWith Set.union (author signed) Set.empty (relies signed)
