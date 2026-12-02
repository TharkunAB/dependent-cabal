{-# LANGUAGE OverloadedStrings #-}

-- | Read totality metadata with the GHC API linked into this executable.
module Interface (
    readInterface,
    inspectInterface,
    exportedNames,
    metadata,
    Metadata (..),
    infoJSON,
    entryKind,
    requirementFailure,
    moduleIdentity,
    nameJSON,
) where

import Data.Aeson (Value, object, (.=))
import Data.List (sort, sortBy)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Data.FastString (unpackFS)
import GHC.Driver.DynFlags (targetProfile)
import GHC.Driver.Env (HscEnv (hsc_NC), hsc_dflags)
import GHC.Iface.Binary (CheckHiWay (CheckHiWay), TraceBinIFace (QuietBinIFace), readBinIface)
import GHC.Iface.Syntax (IfaceDecl (IfaceData, IfaceId, ifCons, ifIdTotality, ifName), ifConFields, visibleIfConDecls)
import GHC.Types.Avail (availNames)
import GHC.Types.FieldLabel (FieldLabel (..), FieldSelectors (NoFieldSelectors))
import GHC.Types.Name (Name, nameModule_maybe, nameNameSpace, nameOccName, stableNameCmp)
import GHC.Types.Name.Occurrence (fieldOcc_maybe, isDataConNameSpace, isFieldNameSpace, isTcClsNameSpace, isTermVarOrFieldNameSpace, occNameString)
import GHC.Types.Totality (TotalityInfo (..), TotalityProvenance (..), TotalityVerdict (..))
import GHC.Unit.Module.ModIface (ModIface, mi_decls, mi_exports, mi_module, mi_semantic_module)
import GHC.Unit.Types (Module, moduleName, moduleNameString, moduleUnitId, unitIdString)
import GHC.Utils.Outputable (showPprUnsafe)

-- | Refuse interfaces with the wrong format or compilation way.
readInterface :: HscEnv -> FilePath -> IO ModIface
readInterface env = readBinIface (targetProfile (hsc_dflags env)) (hsc_NC env) CheckHiWay QuietBinIFace

-- | Report source exports and the metadata recorded in this interface.
inspectInterface :: ModIface -> Value
inspectInterface iface =
    object
        [ "schema" .= (2 :: Int)
        , "interface" .= moduleIdentity (mi_module iface)
        , "semantic_module" .= moduleIdentity (mi_semantic_module iface)
        , "exports" .= [object ["name" .= nameJSON name, "metadata" .= infoJSON entry] | (name, entry) <- entries iface]
        ]

-- | Exported values and fields. Unselected record labels have no value binding.
exportedNames :: ModIface -> [Name]
exportedNames iface =
    sortBy stableNameCmp . Set.toList . Set.fromList $
        [ name
        | available <- mi_exports iface
        , name <- availNames available
        , isTermVarOrFieldNameSpace (nameNameSpace name)
        , name `Set.notMember` labels
        ]
  where
    labels =
        Set.fromList
            [ flSelector field
            | (_, IfaceData{ifCons = cons}) <- mi_decls iface
            , con <- visibleIfConDecls cons
            , field <- ifConFields con
            , flHasFieldSelector field == NoFieldSelectors
            ]

-- The owner of a reexport can differ from the interface where it is visible.
entries :: ModIface -> [(Name, Metadata)]
entries iface = [(name, entry name) | name <- exportedNames iface]
  where
    records = Map.fromList [(name, info) | (_, IfaceId{ifName = name, ifIdTotality = info}) <- mi_decls iface]
    entry name
        | nameModule_maybe name /= Just (mi_semantic_module iface) = External
        | otherwise = maybe NoId Recorded (Map.lookup name records)

-- | Metadata for a known exported name.
metadata :: ModIface -> Name -> Metadata
metadata iface name = maybe NoId id (lookup name (entries iface))

-- | The reason a value fails an unconditional totality requirement.
requirementFailure :: Metadata -> Maybe String
requirementFailure entry = case entry of
    Recorded (TotalityFun (VerdictTotal _)) -> Nothing
    Recorded (TotalityFun (VerdictTotalAssuming _)) -> Just "assumed"
    Recorded (TotalityFun (VerdictNotTotal _ _)) -> Just "not-total"
    Recorded (TotalityFun (VerdictUnknown _ _)) -> Just "unknown"
    _ -> Just (entryKind entry)

-- | Whether a verdict belongs to this interface or must be found elsewhere.
data Metadata = External | NoId | Recorded TotalityInfo

entryKind :: Metadata -> String
entryKind entry = case entry of
    External -> "external"
    NoId -> "no-id-declaration"
    Recorded TotalityUnchecked -> "unchecked"
    Recorded (TotalityFun _) -> "value"
    Recorded (TotalityDFun _) -> "dictionary"
    Recorded (TotalityDefault _ _) -> "default-method"

-- | Report the verdict of a value, dictionary, or default method.
infoJSON :: Metadata -> Value
infoJSON entry = object (("kind" .= entryKind entry) : fields)
  where
    fields = case entry of
        Recorded (TotalityFun verdict) -> ["verdict" .= verdictJSON verdict]
        Recorded (TotalityDFun verdicts) -> ["fields" .= map verdictJSON verdicts]
        Recorded (TotalityDefault verdict selects) -> ["verdict" .= verdictJSON verdict, "selects" .= selects]
        _ -> []

verdictJSON :: TotalityVerdict -> Value
verdictJSON verdict = case verdict of
    VerdictTotal provenance -> status "checked-total" ["origin" .= origin provenance]
    VerdictTotalAssuming assumptions -> status "assumed" ["assumptions" .= map nameJSON assumptions]
    VerdictNotTotal reason culprit -> status "not-total" (explain reason culprit)
    VerdictUnknown reason culprit -> status "unknown" (explain reason culprit)
  where
    status tag fields = object (("status" .= (tag :: String)) : fields)
    origin CoreTotalityProv = object ["kind" .= ("builtin" :: String)]
    origin (PluginTotalityProv names) = object ["kind" .= ("plugin" :: String), "names" .= sort names]
    explain reason culprit = ["reason" .= showPprUnsafe reason, "culprit" .= fmap nameJSON culprit]

-- | Source occurrence, namespace, and defining module recorded by GHC.
nameJSON :: Name -> Value
nameJSON name =
    object
        [ "occurrence" .= occNameString occurrence
        , "namespace" .= (namespace :: String)
        , "origin" .= fmap moduleIdentity (nameModule_maybe name)
        , "field_constructor" .= fmap unpackFS (fieldOcc_maybe occurrence)
        ]
  where
    occurrence = nameOccName name
    ns = nameNameSpace name
    namespace
        | isFieldNameSpace ns = "field"
        | isTermVarOrFieldNameSpace ns = "value"
        | isTcClsNameSpace ns = "type"
        | isDataConNameSpace ns = "constructor"
        | otherwise = "other"

-- | The unit and module that identify a compiled interface.
moduleIdentity :: Module -> Value
moduleIdentity mdl = object ["unit" .= unitIdString (moduleUnitId mdl), "module" .= moduleNameString (moduleName mdl)]
