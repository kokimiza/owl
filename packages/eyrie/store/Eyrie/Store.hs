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
    , Path (..)
    , pathWithin
    , pathNamed
    , folderName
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
    , strays :: [FilePath]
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
    deriving stock (Bounded, Enum, Eq, Ord, Show)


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
    deriving stock (Eq, Ord, Show)


folderName :: Folder -> FilePath
folderName = \case
    Top -> ""
    Commits -> "commits"
    Packs -> "packs"
    Witnesses -> "witnesses"
    Attached -> "attached"
    Waiting -> "waiting"
    Refused -> "refused"


-- | 置くフォルダと、その中の名前。
pathWithin :: Path -> (Folder, FilePath)
pathWithin = \case
    Label -> (Top, "record.json")
    DiscardsFile -> (Top, "discards")
    CommitFile name -> (Commits, hex name)
    PackFile name -> (Packs, hex name)
    WitnessFile name -> (Witnesses, hex name)
    AttachedFile name -> (Attached, hex name)
    WaitingFile name -> (Waiting, hex name)
    RefusedFile name -> (Refused, hex name)
    where
        hex = T.unpack . toHex . nameBytes


-- | フォルダの中で見つけた名前。eyrie が作る形でなければ、読まない。
pathNamed :: Folder -> FilePath -> Maybe Path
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
    where
        name = fromHex (T.pack text) >>= mkName
