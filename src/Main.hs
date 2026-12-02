{-# LANGUAGE OverloadedStrings #-}

-- | Cabal external command for recorded totality verdicts.
module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, encode, object, (.=))

import qualified Data.ByteString.Lazy.Char8 as BS
import Data.Char (isSpace)
import Data.List (dropWhileEnd, foldl', nub)
import Data.Maybe (catMaybes)
import qualified GHC
import GHC.Driver.Env (HscEnv)
import GHC.Types.Name (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Unit.Module.ModIface (ModIface, mi_module, mi_semantic_module)
import GHC.Unit.Types (Module, moduleName, moduleNameString, moduleUnitId, unitIdString)
import Interface
import Plan
import System.Console.GetOpt (ArgDescr (..), ArgOrder (Permute), OptDescr (Option), getOpt, usageInfo)
import System.Directory (findExecutable, makeAbsolute)
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitFailure), die, exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStr, hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

-- | Options common to a direct interface read or a planned package read.
data Options = Options
    { compilerPath :: FilePath
    , planFile :: Maybe FilePath
    , storeDb :: Maybe FilePath
    , packageName :: Maybe String
    , componentName :: Maybe String
    , targetModule :: Maybe String
    , requirements :: [String]
    , requireLocated :: Bool
    }

main :: IO ()
main = do
    setEnv "GHC_ENVIRONMENT" "-"
    unsetEnv "GHC_PACKAGE_PATH"
    args <- getArgs
    case args of
        ["--help"] -> putStr summary
        "doctor" : rest -> command "doctor" [compilerOption] doctor rest
        "inspect" : rest -> command "inspect" (lookupOptions ++ [inspectRequirement]) inspect rest
        "locate" : rest -> command "locate" (lookupOptions ++ [locateRequirement]) locate rest
        _ -> hPutStr stderr summary >> exitWith (ExitFailure 2)
  where
    summary = "Usage: cabal dependent {doctor|inspect|locate} [OPTIONS]\n"

command :: String -> [OptDescr (Options -> Options)] -> (Compiler -> Options -> [String] -> IO ()) -> [String] -> IO ()
command name options action args =
    case getOpt Permute options args of
        (_, _, _) | args == ["--help"] -> putStr usage
        (updates, operands, []) -> do
            let chosen = foldl' (flip ($)) (Options "ghc" Nothing Nothing Nothing Nothing Nothing [] False) updates
            compiler <- selectCompiler (compilerPath chosen)
            action compiler chosen operands
        (_, _, errors) -> hPutStr stderr (concat errors ++ usage) >> exitWith (ExitFailure 2)
  where
    usage = usageInfo ("Usage: cabal dependent " ++ name ++ " [OPTIONS]") options

compilerOption :: OptDescr (Options -> Options)
compilerOption = Option ['w'] ["with-compiler"] (ReqArg (\value o -> o{compilerPath = value}) "GHC") "selected compiler"

lookupOptions :: [OptDescr (Options -> Options)]
lookupOptions =
    [ compilerOption
    , arg "plan" "FILE" (\value o -> o{planFile = Just value}) "completed Cabal plan.json"
    , arg "store-db" "DIR" (\value o -> o{storeDb = Just value}) "store package.db for an installed dependency"
    , arg "package" "PACKAGE" (\value o -> o{packageName = Just value}) "selected package"
    , arg "component" "COMPONENT" (\value o -> o{componentName = Just value}) "library component (lib or lib:NAME)"
    , arg "module" "MODULE" (\value o -> o{targetModule = Just value}) "exposed module"
    ]
  where
    arg option label update = Option [] [option] (ReqArg update label)

inspectRequirement :: OptDescr (Options -> Options)
inspectRequirement = Option [] ["require-total"] (ReqArg (\value o -> o{requirements = value : requirements o}) "EXPORT") "require an unconditional verdict for this export"

locateRequirement :: OptDescr (Options -> Options)
locateRequirement = Option [] ["require-total"] (NoArg (\o -> o{requireLocated = True})) "require an unconditional verdict for the selected export"

selectCompiler :: FilePath -> IO Compiler
selectCompiler path = do
    selected <- maybe (die ("compiler not found: " ++ path)) makeAbsolute =<< findExecutable path
    version <- trim <$> runChecked selected ["--numeric-version"]
    pure (Compiler selected (takeDirectory selected </> "ghc-pkg") version)

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

emit :: Value -> IO ()
emit value = BS.hPutStrLn stdout (encode value)

doctor :: Compiler -> Options -> [String] -> IO ()
doctor compiler _ operands = do
    unless (null operands) $ die "doctor takes no operand"
    raw <- runChecked (ghc compiler) ["--info"]
    info <- maybe (die "cannot read compiler --info") pure (readMaybe raw :: Maybe [(String, String)])
    extensions <- lines <$> runChecked (ghc compiler) ["--supported-languages"]
    options <- lines <$> runChecked (ghc compiler) ["--show-options"]
    cabal <- lookupEnv "CABAL_EXTERNAL_CABAL_PATH"
    let flags =
            [ ("export_totality", "-fwrite-totality")
            , ("explain_totality", "-ddump-totality")
            , ("reject_unverified_bindings", "-Werror=non-total-bindings")
            , ("reject_non_positive_datatypes", "-Werror=non-positive-datatypes")
            , ("reject_termination_assumptions", "-Werror=terminating-pragmas")
            , ("retain_runtime_proofs", "-fno-erase-total-proofs")
            ]
        capabilities = ("dependent_types", "DependentTypes" `elem` extensions) : [(name, flag `elem` options) | (name, flag) <- flags]
    emit $
        object
            [ "compiler" .= ghc compiler
            , "numeric_version" .= numericVersion compiler
            , "reported_unit_id" .= lookup "Project Unit Id" info
            , "reported_git_commit" .= lookup "Project Git commit id" info
            , "cabal_executable" .= cabal
            , "capabilities" .= object [name .= value | (name, value) <- capabilities]
            ]
    unless (all snd capabilities) $ exitWith (ExitFailure 1)

withReader :: Compiler -> (HscEnv -> IO ()) -> IO ()
withReader compiler action = do
    libdir <- trim <$> runChecked (ghc compiler) ["--print-libdir"]
    GHC.runGhc (Just libdir) (GHC.getSession >>= liftIO . action)

inspect :: Compiler -> Options -> [String] -> IO ()
inspect compiler opts operands = do
    source <- case (planFile opts, operands) of
        (Nothing, [path]) -> do
            unless (null (catMaybes [packageName opts, componentName opts, targetModule opts, storeDb opts])) $
                die "package, component, module and store arguments require --plan"
            pure (path, Nothing)
        (Just path, []) -> do
            (plan, entry, name) <- planned compiler opts path
            location <- resolveInterface compiler plan (storeDb opts) entry False name
            pure (location, Just (entry, name))
        _ -> die "supply one interface file or a completed --plan"
    withReader compiler $ \env -> do
        let (location, selected) = source
        iface <- readInterface env location
        let report = inspectInterface iface
        case selected of
            Nothing -> emit report
            Just (entry, name) -> do
                verifyInterface entry False name iface
                emit $
                    object
                        [ "schema" .= (2 :: Int)
                        , "path" .= location
                        , "package" .= package entry
                        , "component" .= component entry
                        , "inspection" .= report
                        ]
        let verify name = case namedExports name iface of
                [] -> Just "absent export"
                [found] -> requirementFailure (metadata iface found)
                _ -> Just "ambiguous export"
            failures = [(name, reason) | name <- nub (reverse (requirements opts)), Just reason <- [verify name]]
        mapM_ (\(name, reason) -> hPutStrLn stderr (name ++ ": " ++ reason)) failures
        unless (null failures) $ exitWith (ExitFailure 1)

locate :: Compiler -> Options -> [String] -> IO ()
locate compiler opts operands = do
    (planPath', occurrence) <- case (planFile opts, operands) of
        (Just path, [name]) -> pure (path, name)
        _ -> die "locate requires --plan and one export"
    (plan, entry, name) <- planned compiler opts planPath'
    location <- resolveInterface compiler plan (storeDb opts) entry False name
    withReader compiler $ \env -> do
        iface <- readInterface env location
        verifyInterface entry False name iface
        let facade = ["schema" .= (2 :: Int), "facade_interface" .= interfacePath (mi_module iface) location]
            report fields failure = do
                emit (object (facade ++ fields))
                case failure of
                    Just reason | requireLocated opts -> hPutStrLn stderr (occurrence ++ ": " ++ reason) >> exitWith (ExitFailure 1)
                    _ -> pure ()
            observed exported owner path verdict =
                report
                    [ "status" .= entryKind verdict
                    , "name" .= nameJSON exported
                    , "origin_interface" .= interfacePath owner path
                    , "metadata" .= infoJSON verdict
                    ]
                    (requirementFailure verdict)
            missingOrigin exported = unavailable exported "unavailable-origin" "no unique defining export in the origin interface"
            unavailable exported status reason =
                report
                    ["name" .= nameJSON exported, "status" .= (status :: String), "reason" .= (reason :: String)]
                    (Just reason)
        case namedExports occurrence iface of
            [] -> report ["status" .= ("not-exported" :: String), "occurrence" .= occurrence] (Just "not-exported")
            [exported] -> case metadata iface exported of
                External -> case nameModule_maybe exported of
                    Nothing -> unavailable exported "unsupported-origin" "external name has no defining module"
                    Just owner -> do
                        let ownerUnit = unitIdString (moduleUnitId owner)
                            ownerModule = moduleNameString (moduleName owner)
                        case filter ((== ownerUnit) . unit) (components plan) of
                            [] -> unavailable exported "unsupported-origin" "defining unit is absent from the plan"
                            [origin]
                                | entryType origin == "pre-existing" -> unavailable exported "unsupported-origin" "pre-existing compiler unit"
                                | not (libraryEntry origin) -> unavailable exported "unsupported-origin" "defining unit has no supported library plan row"
                                | ownerUnit /= unit entry && ownerUnit `notElem` dependencies entry -> unavailable exported "unsupported-origin" "defining unit is not a direct dependency"
                                | otherwise -> do
                                    originPath <- resolveInterface compiler plan (storeDb opts) origin True ownerModule
                                    defining <- readInterface env originPath
                                    verifyInterface origin True ownerModule defining
                                    case filter (== exported) (exportedNames defining) of
                                        [originName] -> case metadata defining originName of
                                            External -> missingOrigin exported
                                            verdict -> observed exported owner originPath verdict
                                        _ -> missingOrigin exported
                            _ -> die ("ambiguous defining unit in plan: " ++ ownerUnit)
                verdict -> observed exported (mi_module iface) location verdict
            matches -> report ["status" .= ("ambiguous-export" :: String), "candidates" .= map nameJSON matches] (Just "ambiguous-export")

planned :: Compiler -> Options -> FilePath -> IO (Plan, Entry, String)
planned compiler opts path = case (packageName opts, componentName opts, targetModule opts) of
    (Just pkg, Just kind, Just name) -> do
        plan <- readPlan compiler path
        entry <- selectLibrary plan pkg kind
        pure (plan, entry, name)
    _ -> die "--plan requires --package, --component and --module"

verifyInterface :: Entry -> Bool -> String -> ModIface -> IO ()
verifyInterface entry defining name iface = do
    let mdl = mi_module iface
    unless (unitIdString (moduleUnitId mdl) == unit entry && moduleNameString (moduleName mdl) == name) $
        die ("binary interface identity does not match " ++ unit entry ++ ":" ++ name)
    unless (not defining || mi_semantic_module iface == mdl) $ die "binary interface has a different semantic defining module"

namedExports :: String -> ModIface -> [Name]
namedExports occurrence = filter ((== occurrence) . occNameString . nameOccName) . exportedNames

interfacePath :: Module -> FilePath -> Value
interfacePath mdl path =
    object
        ( [ "path" .= path
          , "unit" .= unitIdString (moduleUnitId mdl)
          , "module" .= moduleNameString (moduleName mdl)
          ] ::
            [Pair]
        )
