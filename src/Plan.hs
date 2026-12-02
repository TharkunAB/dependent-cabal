{-# LANGUAGE OverloadedStrings #-}

-- | Resolve a library interface using a completed Cabal plan and registration.
module Plan (
    Compiler (..),
    Entry (..),
    Plan (..),
    readPlan,
    libraryEntry,
    selectLibrary,
    resolveInterface,
    runChecked,
) where

import Control.Monad (filterM, unless, when)
import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict', withObject, (.!=), (.:), (.:?))
import Data.Foldable (toList)
import Data.List (isPrefixOf, nub)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Distribution.InstalledPackageInfo as IPI
import qualified Distribution.ModuleName as ModuleName
import Distribution.Package (pkgName, pkgVersion)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode (ExitSuccess), die)
import System.FilePath (isAbsolute, isRelative, makeRelative, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))
import System.Process (readProcessWithExitCode)

-- | Identity and executable paths for the compiler selected by the user.
data Compiler = Compiler
    { ghc :: FilePath
    , packageTool :: FilePath
    , numericVersion :: String
    }

-- | The per-component entries required by the resolver.
data Plan = Plan
    { planPath :: FilePath
    , components :: [Entry]
    }

-- | One component and its direct dependency units.
data Entry = Entry
    { unit :: String
    , package :: String
    , packageVersion :: String
    , component :: String
    , entryType :: String
    , style :: String
    , distDir :: Maybe FilePath
    , dependencies :: [String]
    }

instance FromJSON Entry where
    parseJSON = withObject "plan component" $ \o ->
        Entry
            <$> o .: "id"
            <*> o .: "pkg-name"
            <*> o .: "pkg-version"
            <*> o .:? "component-name" .!= ""
            <*> o .: "type"
            <*> o .:? "style" .!= ""
            <*> o .:? "dist-dir"
            <*> o .:? "depends" .!= []

-- | Run a compiler tool and retain its diagnostic on failure.
runChecked :: FilePath -> [String] -> IO String
runChecked cmd args = do
    (result, stdout, stderr) <- readProcessWithExitCode cmd args ""
    case result of
        ExitSuccess -> pure stdout
        _ -> die (cmd ++ ": " ++ if null stderr then show result else stderr)

-- | Read only the documented plan identity and the fields used for lookup.
readPlan :: Compiler -> FilePath -> IO Plan
readPlan compiler file = do
    path <- canonicalizePath file
    unless (takeFileName path == "plan.json" && takeFileName (takeDirectory path) == "cache") $
        die "expected BUILD_DIR/cache/plan.json"
    PlanFields actual entries <- either die pure =<< eitherDecodeFileStrict' path
    let expected = compilerId compiler
    unless (actual == expected) $ die ("compiler mismatch: plan uses " ++ actual ++ ", supplied " ++ expected)
    pure (Plan path entries)

-- | Fields parsed from the Cabal plan.
data PlanFields = PlanFields String [Entry]

instance FromJSON PlanFields where
    parseJSON = withObject "plan" $ \o -> PlanFields <$> o .: "compiler-id" <*> o .: "install-plan"

compilerId :: Compiler -> String
compilerId compiler = "ghc-" ++ numericVersion compiler

-- | Limit lookups to materialized library components.
libraryEntry :: Entry -> Bool
libraryEntry entry =
    entryType entry `elem` ["configured", "installed"]
        && style entry `elem` ["local", "global"]
        && libraryComponent (component entry)

libraryComponent :: String -> Bool
libraryComponent name = name == "lib" || "lib:" `isPrefixOf` name

-- | Select one unambiguous library component.
selectLibrary :: Plan -> String -> String -> IO Entry
selectLibrary plan name kind = do
    unless (libraryComponent kind) $ die "expected a library component: lib or lib:NAME"
    let candidates = filter ((== name) . package) (components plan)
        target = name ++ ":" ++ kind
    case filter (\entry -> component entry == kind && libraryEntry entry) candidates of
        [entry] -> pure entry
        []
            | any ((== "pre-existing") . entryType) candidates ->
                die ("pre-existing compiler units are outside this resolver: " ++ target)
        [] -> die ("no supported per-component plan entry for " ++ target)
        _ -> die ("ambiguous per-component plan entry for " ++ target)

-- | Read the exact registration and bound a selected interface to its component.
resolveInterface :: Compiler -> Plan -> Maybe FilePath -> Entry -> Bool -> String -> IO FilePath
resolveInterface compiler plan store entry defining name = do
    let expectedUnit = unit entry
    when (null expectedUnit || expectedUnit `elem` [".", ".."] || takeFileName expectedUnit /= expectedUnit || '*' `elem` expectedUnit) $
        die "invalid unit id in plan"
    (database, componentDir) <- case style entry of
        "local" -> do
            directory <- maybe (die "local plan entry has no dist-dir") pure (distDir entry)
            pure (takeDirectory (takeDirectory (planPath plan)) </> "packagedb" </> compilerId compiler, directory)
        _ -> do
            db <- maybe (die ("a store dependency requires --store-db for " ++ package entry ++ ":" ++ component entry)) canonicalizePath store
            unless (takeFileName db == "package.db") $ die "expected the Cabal compiler store's package.db directory"
            pure (db, takeDirectory db </> expectedUnit)
    unlessM (doesDirectoryExist database) $ die ("package registration directory is missing: " ++ database)
    description <-
        runChecked
            (packageTool compiler)
            ["--no-user-package-db", "--package-db=" ++ database, "--expand-pkgroot", "--unit-id", "describe", expectedUnit]
    when ("---" `elem` lines description) $ die "ambiguous package registration"
    (_, info) <- either (die . unlines . toList) pure (IPI.parseInstalledPackageInfo (Text.encodeUtf8 (Text.pack description)))
    let source = IPI.sourcePackageId info
    unless
        ( prettyShow (IPI.installedUnitId info) == expectedUnit
            && prettyShow (pkgName source) == package entry
            && prettyShow (pkgVersion source) == packageVersion entry
            && prettyShow (IPI.sourceComponentName info) == component entry
        )
        $ die "package registration identity does not match the selected plan component"
    when (IPI.indefinite info || not (null (IPI.instantiatedWith info))) $
        die "Backpack registrations are outside this resolver"
    path <- registeredInterface defining info name
    root <- canonicalizePath componentDir
    let relative = makeRelative root path
    unless (isRelative relative && ".." `notElem` splitDirectories relative) $
        die ("registered interface is outside the planned component directory: " ++ path)
    pure path
  where
    unlessM operation action = operation >>= \result -> unless result action

registeredInterface :: Bool -> IPI.InstalledPackageInfo -> String -> IO FilePath
registeredInterface defining info name = do
    mdl <- maybe (die ("invalid module name: " ++ name)) pure (simpleParsec name)
    let exposed = filter ((== mdl) . IPI.exposedName) (IPI.exposedModules info)
        hidden = if defining then filter (== mdl) (IPI.hiddenModules info) else []
    case (exposed, hidden) of
        ([], [_]) -> pure ()
        ([], []) -> die ("module is not exposed by the selected component: " ++ name)
        ([IPI.ExposedModule _ Nothing], []) -> pure ()
        ([IPI.ExposedModule _ (Just origin)], []) ->
            die ("module is a reexport from " ++ prettyShow origin ++ ": " ++ name)
        _ -> die ("ambiguous exposed module: " ++ name)
    let roots = IPI.importDirs info
    unless (all isAbsolute roots) $ die "registration contains a relative import directory"
    let relative = ModuleName.toFilePath mdl <.> "hi"
    existing <- filterM doesFileExist [dir </> relative | dir <- roots]
    paths <- nub <$> traverse canonicalizePath existing
    case paths of
        [] | defining -> die ("origin interface is missing: " ++ name)
        [] -> die ("compiled interface is missing for exposed module: " ++ name)
        [path] -> pure path
        _ -> die ("ambiguous compiled interfaces for exposed module: " ++ unwords paths)
