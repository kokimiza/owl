{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE OverloadedRecordDot #-}

import Control.Applicative ((<|>))
import Control.Monad (filterM, unless)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Distribution.PackageDescription
    ( BuildInfo (..)
    , Library (libBuildInfo)
    , PackageDescription (library, testSuites)
    , TestSuite (testBuildInfo)
    )
import Distribution.Parsec (simpleParsec)
import Distribution.Simple
    ( UserHooks (buildHook)
    , defaultMainWithHooks
    , simpleUserHooks
    )
import Distribution.Simple.LocalBuildInfo (LocalBuildInfo (hostPlatform, localPkgDescr))
import Distribution.System (Arch (..), OS (Windows), Platform (..))
import Distribution.Types.Version (Version)
import Distribution.Utils.Path (makeSymbolicPath)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (dropTrailingPathSeparator, (</>))


main :: IO ()
main =
    defaultMainWithHooks
        simpleUserHooks {
            buildHook = \package localBuildInfo hooks flags -> do
                -- hostPlatform is a pattern synonym field, so dot syntax cannot read it.
                addSDK <- windowsSDKPaths (hostPlatform localBuildInfo)
                let
                    extended = addToComponents addSDK package
                buildHook
                    simpleUserHooks
                    extended
                    localBuildInfo {localPkgDescr = extended}
                    hooks
                    flags
            }


{- | Apply a change to the library and the test suite: both compile the C++
bridge. The build info returned from preBuild cannot do this, because Cabal
accepts only the library and executables there and refuses a test suite.
-}
addToComponents :: (BuildInfo -> BuildInfo) -> PackageDescription -> PackageDescription
addToComponents change package =
    package {
        library = extendLibrary <$> package.library
        , testSuites = extendTestSuite <$> package.testSuites
        }
    where
        extendLibrary component =
            component {libBuildInfo = change component.libBuildInfo}
        extendTestSuite component =
            component {testBuildInfo = change component.testBuildInfo}


{- | Add the C++/WinRT include and library directories when building for
Windows. The platform is the one the package is built for, not the one
running this script.
-}
windowsSDKPaths :: Platform -> IO (BuildInfo -> BuildInfo)
windowsSDKPaths = \case
    Platform architecture Windows -> do
        directory <- sdkArchitecture architecture
        (headers, libraries) <- findWindowsSDK directory
        pure $ \info ->
            info {
                includeDirs = makeSymbolicPath headers : info.includeDirs
                , extraLibDirs = makeSymbolicPath libraries : info.extraLibDirs
                }
    _ -> pure id


-- | The name of the library directory the SDK uses for an architecture.
sdkArchitecture :: Arch -> IO FilePath
sdkArchitecture = \case
    X86_64 -> pure "x64"
    I386 -> pure "x86"
    AArch64 -> pure "arm64"
    other -> fail ("Unsupported Windows architecture for BLE support: " <> show other)


{- | The header and library directories of the newest SDK that has both the
C++/WinRT Bluetooth headers and WindowsApp.lib. An incomplete newer SDK does
not hide a complete older one.
-}
findWindowsSDK :: FilePath -> IO (FilePath, FilePath)
findWindowsSDK architecture = do
    root <- findSDKRoot
    let
        includeRoot = root </> "Include"
        directories version =
            ( includeRoot </> version </> "cppwinrt"
            , root </> "Lib" </> version </> "um" </> architecture
            )
    includeRootExists <- doesDirectoryExist includeRoot
    unless includeRootExists $
        fail
            ( "Windows BLE support requires the Windows SDK headers. "
                <> "Install the Windows 10/11 SDK or set WindowsSdkDir."
            )
    versions <- sortOn (Down . versionNumber) <$> listDirectory includeRoot
    filterM isComplete (directories <$> versions) >>= \case
        newest : _ -> pure newest
        [] ->
            fail
                ( "No Windows SDK with both the C++/WinRT Bluetooth headers and WindowsApp.lib for "
                    <> architecture
                    <> " was found under "
                    <> root
                )
    where
        -- Compared as numbers; a name that is not a version sorts last.
        versionNumber name = simpleParsec name :: Maybe Version
        isComplete (headers, libraries) =
            (&&)
                <$> doesFileExist (headers </> "winrt" </> "Windows.Devices.Bluetooth.Advertisement.h")
                <*> doesFileExist (libraries </> "WindowsApp.lib")


findSDKRoot :: IO FilePath
findSDKRoot = do
    configured <- lookupEnv "WindowsSdkDir"
    programFiles <- lookupEnv "ProgramFiles(x86)"
    let
        fallback = "C:\\Program Files (x86)" </> kits
    pure
        $ dropTrailingPathSeparator
        $ fromMaybe fallback
        $ configured <|> ((</> kits) <$> programFiles)
    where
        kits = "Windows Kits\\10"
