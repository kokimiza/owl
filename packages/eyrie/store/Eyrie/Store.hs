{- | 保存先（設計書 4.1、4.2）。暗号文を、eyrie が作った名前で置く。中身は知らない。

書く操作は 'Writer' が持ち、'exclusively' の中でしか手に入らない。排他を取らずに書く道はない。
-}
module Eyrie.Store
    ( Store (..)
    , Writer (..)
    , Creation (..)
    , Listing (..)
    , StoreFailure (..)
    , Folder (..)
    , Room (..)
    , Place
    , room
    , fileName
    , scratchPlace
    , Path (..)
    , placeIn
    , placeOf
    , pathWithin
    , pathNamed
    , folderName
    , copiesOf
    )
where

import Data.ByteString (ByteString)
import Data.Set (Set)

import Data.Text qualified as T

import Eyrie.Digest
import Eyrie.Name


-- | 'fetch' が返すのは、完成した全体か、ない（書きかけは見せない）。
data Store = Store {
    fetch :: Path -> IO (Either StoreFailure (Maybe ByteString))
    , list :: Folder -> IO (Either StoreFailure Listing)
    , exclusively :: forall a. (Writer -> IO a) -> IO (Either StoreFailure a)
    {- ^ 書き手を一つに限る。前の書き手が途中で止まっていれば、先に片付ける。
    渡した 'Writer' を外へ持ち出さないこと
    -}
    }


data Writer = Writer {
    createNew :: Path -> ByteString -> IO (Either StoreFailure Creation)
    , replace :: Path -> ByteString -> IO (Either StoreFailure ())
    -- ^ まとめたファイルなら、その写しを先に消す。中身の変わったファイルを、古い写しで開かないため
    , jot :: Path -> ByteString -> IO (Either StoreFailure ())
    -- ^ 置き換えるが、同期しない。電源断で消えても壊れてもよい、作り直せるものだけに使う
    , remove :: [Path] -> IO (Either StoreFailure ())
    -- ^ ないものは、消えたものと同じに扱う。途中で失敗すると、一部だけが消える
    }


data Creation
    = Created
    | -- | 同じ名前がすでにあり、何も書かなかった
      AlreadyThere
    | -- | 見えるようになったが、電源断で消えるかもしれない。失敗と扱うと、同じものを二重に書きうる
      MayVanish StoreFailure
    deriving stock (Eq, Show)


data Listing = Listing {
    found :: Set Path
    , strays :: [Place]
    -- ^ eyrie が作らないもの。消さずに知らせる
    , unfinished :: Bool
    {- ^ 前の書き手が、終える前に止まった跡がある。見えているものが、電源断で消えるかもしれない。
    'exclusively' に入れば、残るようにしてから片付ける。'Top' の一覧だけが調べる
    -}
    }
    deriving stock (Eq, Show)


data StoreFailure
    = Full
    | NotPermitted
    | -- | ほかの書き手が終わらない
      InUse
    | -- | OS の説明。中身は含まない
      Faulty String
    deriving stock (Eq, Show)


data Folder
    = Top
    | Commits
    | Packs
    | -- | 位置の証言
      Witnesses
    | -- | 付帯物
      Attached
    | -- | 届いたが、まだ確かめられないもの
      Waiting
    | -- | 届いたが、壊れているか、偽りのもの
      Refused
    | -- | 作り直せる写し。この端末だけのもの
      Local
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | ファイルを置く部屋。
data Room
    = Within Folder
    | -- | 書きかけを置く
      Scratch
    deriving stock (Eq, Ord, Show)


{- | 保存先の中の場所。OS のパスではないので、区切り文字を持たない。

'FilePath' で持つと、区切りの違う二つの名前が、同じ型のまま混ざる。OS のパスへは、ローカルの保存先だけが直す。
-}
data Place = Place Room String
    deriving stock (Eq, Ord, Show)


room :: Place -> Room
room (Place area _) = area


fileName :: Place -> String
fileName (Place _ name) = name


scratchPlace :: String -> Place
scratchPlace = Place Scratch


placeIn :: Folder -> String -> Place
placeIn = Place . Within


placeOf :: Path -> Place
placeOf = uncurry placeIn . pathWithin


-- | 外から届いた文字列は、パスにならない。名前は必ず 16 バイトの値である。
data Path
    = -- | 記録の識別
      Label
    | -- | 上限を超えて捨てたものの一覧
      DiscardsFile
    | CommitFile Name
    | PackFile Name
    | WitnessFile Name
    | AttachedFile Name
    | WaitingFile Name
    | RefusedFile Name
    | -- | 写し：足跡の索引
      IndexFile Name
    | -- | 写し：速く読める本文
      BodiesFile Name
    | -- | 写し：抹消できる値の中身。まとめたファイルの分だけを置く
      ValuesFile Name
    deriving stock (Eq, Ord, Show)


folderName :: Folder -> String
folderName = \case
    Top -> ""
    Commits -> "commits"
    Packs -> "packs"
    Witnesses -> "witnesses"
    Attached -> "attached"
    Waiting -> "waiting"
    Refused -> "refused"
    Local -> "local"


-- | 置くフォルダと、その中の名前。
pathWithin :: Path -> (Folder, String)
pathWithin = \case
    Label -> (Top, "record.json")
    DiscardsFile -> (Top, "discards")
    CommitFile name -> (Commits, hex name)
    PackFile name -> (Packs, hex name)
    WitnessFile name -> (Witnesses, hex name)
    AttachedFile name -> (Attached, hex name)
    WaitingFile name -> (Waiting, hex name)
    RefusedFile name -> (Refused, hex name)
    IndexFile name -> (Local, hex name <> indexEnding)
    BodiesFile name -> (Local, hex name <> bodiesEnding)
    ValuesFile name -> (Local, hex name <> valuesEnding)
    where
        hex = T.unpack . toHex . nameBytes


-- | フォルダの中で見つけた名前。eyrie が作る形でなければ、読まない。
pathNamed :: Folder -> String -> Maybe Path
pathNamed folder text = case folder of
    Top | text == "record.json" -> Just Label
    Top | text == "discards" -> Just DiscardsFile
    Top -> Nothing
    Commits -> CommitFile <$> name
    Packs -> PackFile <$> name
    Witnesses -> WitnessFile <$> name
    Attached -> AttachedFile <$> name
    Waiting -> WaitingFile <$> name
    Refused -> RefusedFile <$> name
    Local
        | Just stem <- T.stripSuffix (T.pack indexEnding) (T.pack text) -> IndexFile <$> named stem
        | Just stem <- T.stripSuffix (T.pack bodiesEnding) (T.pack text) -> BodiesFile <$> named stem
        | Just stem <- T.stripSuffix (T.pack valuesEnding) (T.pack text) -> ValuesFile <$> named stem
        | otherwise -> Nothing
    where
        name = named (T.pack text)
        named stem = fromHex stem >>= mkName


indexEnding, bodiesEnding, valuesEnding :: String
indexEnding = ".index"
bodiesEnding = ".bodies"
valuesEnding = ".values"


{- | そのファイルの写しでありうるもの。まとめたファイルの写しは、同じ名前で置く。まとめていないファイルの写しは、いくつかを
合わせて別の名前で置き、元のハッシュを確かめずには使わないので、ここには入らない。値の中身も、そちらには置かない。
-}
copiesOf :: Path -> [Path]
copiesOf = \case
    PackFile name -> [ValuesFile name, IndexFile name, BodiesFile name]
    _ -> []
