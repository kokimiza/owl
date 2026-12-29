{- | 環境の診断の入口（@owl doctor@、UX-022）。

この端末の ID・一緒に配る実行ファイル・帳簿の鍵と正本・残った書込のロック・同期のプロセスを調べ、項目ごとに示す。
何も変えない（ロックの解除も行わず、直し方を示すだけ）。業務規則は持たない。
-}
module Interface.Controller.Book.Doctor
    ( Environment (..)
    , examineEnvironment
    , runDoctor
    )
where

import Data.Maybe (isNothing)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist, makeAbsolute)

import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Book.Maintenance (MaintenanceMessage (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Presenter.Book.Doctor (Component (..), Finding (..), presentDoctor)
import Interface.Presenter.Book.Maintenance (Outcome, integrityWarnings)
import Query.NetworkPulse (TrustCheck (..))
import Query.SyncView (SyncReport (..))


{- | 起動の組み立てが調べた、帳簿の外の環境：この端末の ID（読めなければそのファイル）と、
一緒に配る実行ファイルとその場所。
-}
data Environment = Environment {
    environmentDevice :: Either FilePath UUID
    , environmentComponents :: [(Component, FilePath)]
    }


{- | 調べた項目を、端末の ID・実行ファイル・帳簿の順に返す。端末の ID が読めなければ、それを使う帳簿の検査は省く
（省いたことは端末の ID の項目の案内が示す）。
-}
examineEnvironment :: KeyStore -> Environment -> FilePath -> IO [Finding]
examineEnvironment keys env root = do
    components <- traverse component (environmentComponents env)
    case environmentDevice env of
        Left file -> pure (DeviceBroken file : components)
        Right peer -> do
            book <- examineBook keys peer root
            pure (DeviceFound peer : components <> book)
    where
        component (name, path) = do
            found <- doesFileExist path
            pure (if found then ComponentPresent name path else ComponentAbsent name path)


-- | 帳簿の鍵と正本（開いて分かること）、残った書込のロック、同期のプロセス。
examineBook :: KeyStore -> UUID -> FilePath -> IO [Finding]
examineBook keys peer root = do
    folder <- makeAbsolute root
    opened <- openBook keys peer (declaredUser defaultActorName) root
    lock <- maybe NoLockLeft LockRemains <$> loadLock root
    serving <- reportServing <$> syncReport root
    let
        book = case opened of
            Left err -> [BookFailed (NotSaved err)]
            Right b
                | isNothing (openedRepository b) -> [NoBookHere]
                | otherwise -> KeysFound : examineBookReport b
    pure (BookAt folder : book <> [lock, if serving then SyncServing else SyncIdle])


-- | 正本の読込で見つかった問題と警告。どちらもないときだけ、問題がないとする。
examineBookReport :: OpenBook -> [Finding]
examineBookReport b
    | null problems && null warnings = [StoreSound]
    | otherwise =
        [StoreDamaged (length problems) | not (null problems)]
            <> [StoreSuspect warnings | not (null warnings)]
    where
        report = openedReport b
        problems = reportProblems report
        warnings =
            integrityWarnings report
                <> [[SyncToCheck] | BehindControlFound `elem` openedChecks b]


runDoctor :: Language -> KeyStore -> Environment -> FilePath -> IO Outcome
runDoctor lang keys env root = presentDoctor lang <$> examineEnvironment keys env root
