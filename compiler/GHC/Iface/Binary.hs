--
--  (c) The University of Glasgow 2002-2006
--

{-# OPTIONS_GHC -O2 #-}
-- We always optimise this, otherwise performance of a non-optimised
-- compiler is severely affected

-- | Binary interface file support.
module GHC.Iface.Binary (
        -- * Public API for interface file serialisation
        writeBinIface,
        readBinIface,
        readBinIfaceWith,
        readBinIfaceHeader,
        CompressionIFace(..),
        getSymtabName,
        CheckHiWay(..),
        TraceBinIFace(..),
        getIfaceWithExtFields,
        putIfaceWithExtFields,
        sourceTableLocations,
        installedProofDeps,
        installedProofUnits,
        getWithUserData,
        putWithUserData,

        -- * Internal serialisation functions
        getSymbolTable,
        putName,
        putSymbolTable,
        BinSymbolTable(..),
        initWriteIfaceType, initReadIfaceTypeTable,
        putAllTables,
    ) where

import GHC.Prelude

import GHC.Builtin   ( knownKeyOccMap, wiredInNamesMap )
import GHC.Builtin.Uniques( knownUniqueTupleName )

import GHC.Utils.Panic
import GHC.Utils.Binary as Binary
import GHC.Utils.Outputable

import GHC.Types.Name
import GHC.Types.Unique
import GHC.Types.SrcLoc
import GHC.Types.Name.Cache
import GHC.Types.Unique.FM
import GHC.Types.Id.Info (LogicalResultStatus(..))
import GHC.Types.Totality (TotalityInfo(..))

import GHC.Unit
import GHC.Unit.Module.ModIface
import GHC.Unit.Module.Deps (Dependencies, Usage(..), dep_rule_mods, dep_rule_mods_update)
import GHC.Core.Coercion.Axiom (BranchIndex)

import GHC.Platform.Profile
import GHC.Platform
import GHC.Settings.Constants
import GHC.Iface.Ext.Fields ( ExtensibleFields(..), readFieldWith, writeFieldWith, deleteField
                            , definitionStampsField, sourceRuleHeadsField
                            , ReadDefinitions(..), getIfaceFields, reusableDefinitionsField
                            , charTablesField, installedProofDepsField, installedProofUnitsField )
import GHC.Utils.Fingerprint (Fingerprint, fingerprint0, fingerprintData, fingerprintFingerprints)
import GHC.Iface.Syntax ( IfaceAxBranch(..), IfaceCharTable(..), IfaceCharTableKind(..)
                        , IfaceDecl(..), IfaceClassBody(..), IfaceAT(..), IfaceSourceProofRule )
import GHC.Iface.Type ( IfaceAppArgs(..), IfaceForAllTyFlag(..), IfaceTyLit(..), IfaceType(..),
                        getIfaceType, putIfaceType, ifaceTypeSharedByte )
import GHC.Types.Var ( ForAllTyFlag(Required) )
import GHC.Utils.Misc ( lengthAtLeast, withAtomicRename )

import GHC.Data.FastMutInt
import GHC.Data.Maybe( orElse )

import Control.Monad
import Data.Array
import Data.Array.IO
import Data.Array.Unsafe
import qualified Data.ByteString as BS
import Data.Char
import Data.IORef
import Data.Functor.Identity (Identity(..))
import Foreign.ForeignPtr (withForeignPtr)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word
import System.IO.Unsafe
import Data.Typeable (Typeable)
import qualified GHC.Data.Strict as Strict
import Data.Function ((&))
import GHC.Types.Name.Env
import Data.Maybe

-- ---------------------------------------------------------------------------
-- Reading and writing binary interface files
--

data CheckHiWay = CheckHiWay | IgnoreHiWay
    deriving Eq

data TraceBinIFace
   = TraceBinIFace (SDoc -> IO ())
   | QuietBinIFace

-- | The compression/deduplication level of 'ModIface' files.
--
-- A 'ModIface' contains many duplicated symbols and names. To keep interface
-- files small, we deduplicate them during serialisation.
-- It is impossible to write an interface file with *no* compression/deduplication.
--
-- We support different levels of compression/deduplication, with different
-- trade-offs for run-time performance and memory usage.
-- If you don't have any specific requirements, then 'SafeExtraCompression' is a good default.
data CompressionIFace
  = NormalCompression
  -- ^ Perform the normal compression operations,
  -- such as deduplicating 'Name's and 'FastString's
  | SafeExtraCompression
  -- ^ Perform some extra compression steps that have minimal impact
  -- on the run-time of 'ghc'.
  --
  -- This reduces the size of '.hi' files significantly in some cases
  -- and reduces overall memory usage in certain scenarios.
  | MaximumCompression
  -- ^ Try to compress as much as possible.
  --
  -- Yields the smallest '.hi' files but at the cost of additional run-time.
  deriving (Show, Eq, Ord, Bounded, Enum)

instance Outputable CompressionIFace where
  ppr = text . show

-- | Read the installed body dependencies of this interface and its imports.
-- See Note [Installed proof dependencies] in GHC.Iface.Make.
installedProofDeps :: NameCache -> ModIface_ phase -> IO [(Module, Fingerprint)]
installedProofDeps nc iface =
    maybe [] id <$> readFieldWith installedProofDepsField (getWithUserData nc) (mi_ext_fields iface)

-- | Read the installed unit library hashes recorded for closed-call proofs
-- in this interface and its imports.
-- See Note [Installed proof dependencies] in GHC.Iface.Make.
installedProofUnits :: NameCache -> ModIface_ phase -> IO [(UnitId, Fingerprint)]
installedProofUnits nc iface =
    maybe [] id <$> readFieldWith installedProofUnitsField (getWithUserData nc) (mi_ext_fields iface)

-- | Read an interface file header, checking the magic number, version, and
-- way. Returns a BinHandle which points at the start of the rest of the
-- interface file data.
readBinIfaceHeader
  :: Profile
  -> NameCache
  -> CheckHiWay
  -> TraceBinIFace
  -> FilePath
  -> IO ReadBinHandle
readBinIfaceHeader profile _name_cache checkHiWay traceBinIFace hi_path = do
    let platform = profilePlatform profile

        wantedGot :: String -> a -> a -> (a -> SDoc) -> IO ()
        wantedGot what wanted got ppr' =
            case traceBinIFace of
               QuietBinIFace         -> return ()
               TraceBinIFace printer -> printer $
                     text what <> text ": " <>
                     vcat [text "Wanted " <> ppr' wanted <> text ",",
                           text "got    " <> ppr' got]

        errorOnMismatch :: (Eq a, Show a) => String -> a -> a -> IO ()
        errorOnMismatch what wanted got =
            -- This will be caught by readIface which will emit an error
            -- msg containing the iface module name.
            when (wanted /= got) $ throwGhcExceptionIO $ ProgramError
                         (what ++ " (wanted " ++ show wanted
                               ++ ", got "    ++ show got ++ ")")
    bh <- Binary.readBinMem hi_path

    -- Read the magic number to check that this really is a GHC .hi file
    -- (This magic number does not change when we change
    --  GHC interface file format)
    magic <- get bh
    wantedGot "Magic" (binaryInterfaceMagic platform) magic (ppr . unFixedLength)
    errorOnMismatch "magic number mismatch: old/corrupt interface file?"
        (unFixedLength $ binaryInterfaceMagic platform) (unFixedLength magic)

    -- Check the interface file version and profile tag.
    check_ver  <- get bh
    let our_ver = show hiVersion
    wantedGot "Version" our_ver check_ver text
    errorOnMismatch "mismatched interface file versions" our_ver check_ver

    check_tag <- get bh
    let tag = profileBuildTag profile
    wantedGot "Way" tag check_tag text
    when (checkHiWay == CheckHiWay) $
        errorOnMismatch "mismatched interface file profile tag" tag check_tag

    return bh

-- | Read an interface file.
--
-- See Note [Deduplication during iface binary serialisation] for details.
readBinIface
  :: Profile
  -> NameCache
  -> CheckHiWay
  -> TraceBinIFace
  -> FilePath
  -> IO ModIface
readBinIface = readBinIfaceWith ReadDefinitions

-- | Read an interface. Importers can omit the local definition cache.
readBinIfaceWith
  :: ReadDefinitions -> Profile -> NameCache -> CheckHiWay -> TraceBinIFace
  -> FilePath -> IO ModIface
readBinIfaceWith mode profile name_cache checkHiWay traceBinIface hi_path = do
    bh <- readBinIfaceHeader profile name_cache checkHiWay traceBinIface hi_path
    getIfaceFieldsAndBody mode name_cache bh

{- Note [Reading stored definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The interface reader reads the file once. It must not reopen the file to
fetch a cache that could now belong to another compilation.

Read the field directory first. Each ordinary field has its own buffer.
On import, skip the local definition cache entirely. If the file contains
one, copy only the main interface before we decode any lazy declarations.
This releases the original buffer, including the cache. Discard the saved
serialisation too. Its directory still refers to the omitted field.

For inspection or for the previous compilation of this module, keep a
bounded view of the cache in the existing buffer. Only the reuse check
decodes the field. See Note [Stored definitions] in GHC.Tc.Reuse.File.
-}

getIfaceWithExtFields :: NameCache -> ReadBinHandle -> IO ModIface
getIfaceWithExtFields = getIfaceFieldsAndBody ReadDefinitions

-- | See Note [Reading stored definitions].
getIfaceFieldsAndBody :: ReadDefinitions -> NameCache -> ReadBinHandle -> IO ModIface
getIfaceFieldsAndBody mode name_cache bh = do
  -- Start offset for the byte array that contains the serialised 'ModIface'.
  start <- tellBinReader bh
  extFields_p_rel <- getRelBin bh
  evidence_hash <- get bh

  body <- tellBinReader bh
  seekBinReaderRel bh extFields_p_rel
  (extFields, skipped) <- getIfaceFields mode bh
  (reader, saved) <- if skipped
    then do
      seekBinReaderRel bh extFields_p_rel
      prefix <- copyBinPrefix bh
      pure (prefix, Strict.Nothing)
    else do
      bytes <- freezeBinHandle bh start
      reader <- thawBinHandle bytes
      pure (reader, Strict.Just bytes)
  seekBinReader reader body
  bare_iface <- getWithUserData name_cache reader
  mod_iface <- readEvidence name_cache evidence_hash extFields bare_iface
  stored_chars <- readFieldWith charTablesField (getWithUserData name_cache) extFields
  let char_restored_iface = case stored_chars of
        Nothing -> mod_iface
        Just entries ->
          let char_tables = mkOccEnv (entries :: [(OccName, IfaceCharTable)])
              restore_char (fp, decl@IfaceAxiom{ifName = name, ifAxBranches = []})
                | Just tbl <- lookupOccEnv char_tables (nameOccName name)
                = (fp, decl { ifAxBranches = decompressCharAxiom tbl })
              restore_char other = other
          in set_mi_decls (map restore_char (mi_decls mod_iface)) mod_iface
  stored <- readFieldWith sourceTableField (getWithUserData name_cache) extFields
  let located_iface = case stored of
        Nothing -> char_restored_iface
        Just entries ->
          let locations = mkOccEnv (entries :: [(OccName, [BinSrcSpan])])
              restore (fp, decl@IfaceAxiom{ifName = name, ifAxBranches = branches})
                | Just locs <- lookupOccEnv locations (nameOccName name)
                = let spans = case locs of
                        [single] -> replicate (length branches) (unBinSrcSpan single)
                        _        -> map unBinSrcSpan locs
                  in (fp, decl { ifAxSourceSpans = spans })
              restore other = other
          in set_mi_decls (map restore (mi_decls char_restored_iface)) char_restored_iface
  -- Store the 'ModIface' byte array, so that we can avoid serialisation if
  -- the 'ModIface' isn't modified.
  -- See Note [Sharing of ModIface]
  pure $ located_iface
    & set_mi_ext_fields extFields
    & set_mi_hi_bytes (FullIfaceBinHandle saved)

-- | This performs a get action after reading the dictionary and symbol
-- table. It is necessary to run this before trying to deserialise any
-- Names or FastStrings.
getWithUserData :: Binary a => NameCache -> ReadBinHandle -> IO a
getWithUserData name_cache bh = do
  bh <- getTables name_cache bh
  get bh

-- | Setup a BinHandle to read something written using putWithTables
--
-- Reading names has the side effect of adding them into the given NameCache.
getTables :: NameCache -> ReadBinHandle -> IO ReadBinHandle
getTables name_cache bh = do
    bhRef <- newIORef (error "used too soon")
    -- It is important this is passed to 'getTable'
    -- See Note [Lazy ReaderUserData during IfaceType serialisation]
    ud <- unsafeInterleaveIO (readIORef bhRef)

    fsReaderTable <- initFastStringReaderTable
    nameReaderTable <- initNameReaderTable name_cache
    ifaceTypeReaderTable <- initReadIfaceTypeTable ud

    let -- For any 'ReaderTable', we decode the table that is found at the location
        -- the forward reference points to.
        -- After decoding the table, we create a 'BinaryReader' and immediately
        -- add it to the 'ReaderUserData' of 'ReadBinHandle'.
        decodeReaderTable :: Typeable a => ReaderTable a -> ReadBinHandle -> IO ReadBinHandle
        decodeReaderTable tbl bh0 = do
          table <- Binary.forwardGetRel bh (getTable tbl bh0)
          let binaryReader = mkReaderFromTable tbl table
          pure $ addReaderToUserData binaryReader bh0

    -- Decode all the tables and populate the 'ReaderUserData'.
    bhFinal <- foldM (\bh0 act -> act bh0) bh
      -- The order of these deserialisation matters!
      --
      -- See Note [Order of deduplication tables during iface binary serialisation] for details.
      [ decodeReaderTable fsReaderTable
      , decodeReaderTable nameReaderTable
      , decodeReaderTable ifaceTypeReaderTable
      ]

    writeIORef bhRef (getReaderUserData bhFinal)
    pure bhFinal

-- | Write an interface file.
--
-- See Note [Deduplication during iface binary serialisation] for details.
writeBinIface :: Profile -> TraceBinIFace -> CompressionIFace -> FilePath -> ModIface -> IO ()
writeBinIface profile traceBinIface compressionLevel hi_path mod_iface = do
    case traceBinIface of
      QuietBinIFace -> pure ()
      TraceBinIFace printer ->
        printer (text "writeBinIface compression level:" <+> ppr compressionLevel)

    bh <- openBinMem initBinMemSize
    put_ bh (binaryInterfaceMagic (profilePlatform profile))
    put_ bh (show hiVersion)
    put_ bh (profileBuildTag profile)
    putIfaceWithExtFields traceBinIface compressionLevel bh mod_iface
    if Map.member reusableDefinitionsField (getExtensibleFields (mi_ext_fields mod_iface))
      then withAtomicRename hi_path (\tmp -> withBinBuffer bh (BS.writeFile tmp))
      else writeBinMem bh hi_path

-- | Puts the 'ModIface' to the 'WriteBinHandle'.
--
-- This avoids serialisation of the 'ModIface' if the fields 'mi_hi_bytes' contains a
-- 'Just' value. This field is populated by reading the 'ModIface' using
-- 'getIfaceWithExtFields' and not modifying it in any way afterwards.
putIfaceWithExtFields :: TraceBinIFace -> CompressionIFace -> WriteBinHandle -> ModIface -> IO ()
putIfaceWithExtFields traceBinIface compressionLevel bh mod_iface =
  case mi_hi_bytes mod_iface of
    FullIfaceBinHandle Strict.Nothing -> do
      let fields = mi_ext_fields mod_iface
          (stripped_decls, char_tables) = compressCharAxioms (mi_decls mod_iface)
          compact_iface
            | null char_tables = mod_iface
            | otherwise        = set_mi_decls stripped_decls mod_iface
          (iface_to_write, evidence) = splitEvidence compact_iface
      fields1 <- case sourceTableLocations (mi_decls mod_iface) of
        []   -> pure (deleteField sourceTableField fields)
        locs -> writeFieldWith sourceTableField
                    (\h -> putWithUserData QuietBinIFace NormalCompression h locs) fields
      fields2 <- case char_tables of
        [] -> pure (deleteField charTablesField fields1)
        ts -> writeFieldWith charTablesField
                    (\h -> putWithUserData QuietBinIFace NormalCompression h ts) fields1
      fields' <- if noEvidence evidence
        then pure (deleteField evidenceField fields2)
        else writeFieldWith evidenceField
               (\h -> putWithUserData QuietBinIFace NormalCompression h evidence) fields2
      evidence_hash <- evidenceFingerprint fields'
      forwardPutRel_ bh (\_ -> put_ bh fields') $ do
        put_ bh evidence_hash
        putWithUserData traceBinIface compressionLevel bh iface_to_write
    FullIfaceBinHandle (Strict.Just binData) ->
      putFullBinData bh binData

{- Note [Declaration evidence in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Compute fingerprints on the full declarations, dependencies and usages.
The ordinary and full fingerprints must still distinguish the same changes.
Only split out the evidence when writing a complete interface. Keep the
Binary instances used for fingerprinting unchanged. In particular, compress
character axioms before removing their proof rules. Otherwise an axiom
with rules could incorrectly qualify for compression.

A missing proof rule, trust assumption or usage can invalidate a proof.
Record a fingerprint of the proof fields in the main stream. Include
the rule heads, installed proofs and definition stamps in fixed slots.
Keep the field directory pointer first, then write this fingerprint.
The optional definition cache has its own checksum. An importer skips
that field. See Note [Reading stored definitions]. Check the fingerprint
of the proof fields before exposing the interface, even if the caller
needs no declarations.
This check reads bytes only. Decode the field with its own name tables
and the same NameCache on demand. A declaration lookup reads the index
but leaves each payload lazy until the caller asks for its evidence.

Keep ordinary fingerprint overrides in the same declaration order as
'mi_decls'. Restore the cache with them. Preserve the order of the usage
list, including full-interface checks interspersed with ordinary imports.
An installed interface can omit the whole self-recompilation record.
Keep installed proof dependencies independent of that record. See
Note [Installed proof dependencies] in GHC.Iface.Make.
-}

-- | The field for proof information and fingerprint overrides.
evidenceField :: String
evidenceField = "ghc.declaration-evidence.v1"

-- | Each section is independent. A recompilation check need not load
-- the declaration evidence.
data IfaceEvidence = IfaceEvidence
  { evidenceDecls    :: [(OccName, DeclEvidence)]
  , evidenceHashes   :: [(Int, Fingerprint)]
  , evidenceRuleMods :: [Module]
  , evidenceUsages   :: [(Int, Maybe (Module, Fingerprint))]
  }

instance Binary IfaceEvidence where
  put_ bh (IfaceEvidence decls hashes mods usages) = do
    lazyPut bh decls
    lazyPut bh hashes
    lazyPut bh mods
    lazyPut bh usages
  get bh = IfaceEvidence <$> lazyGet bh <*> lazyGet bh <*> lazyGet bh <*> lazyGet bh

-- | Omit the field for an interface with no proof information.
noEvidence :: IfaceEvidence -> Bool
noEvidence (IfaceEvidence decls hashes mods usages) =
  null decls && null hashes && null mods && null usages

-- | Information that the checker needs from a single declaration.
data DeclEvidence
  = IdEvidence [IfaceSourceProofRule] TotalityInfo LogicalResultStatus
  | SynonymEvidence [IfaceSourceProofRule]
  | AxiomEvidence [(BranchIndex, [IfaceSourceProofRule])]
  | LogicalFamily
  | TrustedData

instance Binary DeclEvidence where
  put_ = lazyPut' putEvidence
    where
      putEvidence bh (IdEvidence rules verdict result) = do
        putByte bh $ case result of
          NoLogicalResult        -> 0
          FiniteArgumentsResult  -> 1
          DeclaredPremisesResult -> 2
        put_ bh rules
        put_ bh verdict
      putEvidence bh (SynonymEvidence rules) = putByte bh 3 >> put_ bh rules
      putEvidence bh (AxiomEvidence rules)   = putByte bh 4 >> put_ bh rules
      putEvidence bh LogicalFamily           = putByte bh 5
      putEvidence bh TrustedData             = putByte bh 6
  get = lazyGet' $ \bh -> do
    let getId result = IdEvidence <$> get bh <*> get bh <*> pure result
    tag <- getByte bh
    case tag of
      0 -> getId NoLogicalResult
      1 -> getId FiniteArgumentsResult
      2 -> getId DeclaredPremisesResult
      3 -> SynonymEvidence <$> get bh
      4 -> AxiomEvidence <$> get bh
      5 -> pure LogicalFamily
      6 -> pure TrustedData
      _ -> fail "Invalid declaration evidence tag"

-- | Check the proof fields without decoding any name tables.
evidenceFingerprint :: ExtensibleFields -> IO (Maybe Fingerprint)
evidenceFingerprint fields
  | all isNothing entries = pure Nothing
  | otherwise = Just . fingerprintFingerprints <$> mapM (maybe (pure fingerprint0) hash) entries
  where
    entries = [ Map.lookup key (getExtensibleFields fields)
              | key <- [evidenceField, sourceRuleHeadsField, installedProofDepsField,
                        installedProofUnitsField, definitionStampsField] ]
    hash (BinData size bytes) = withForeignPtr bytes (\ptr -> fingerprintData ptr size)

-- | Separate the evidence after semantic fingerprinting.
splitEvidence :: ModIface -> (ModIface, IfaceEvidence)
splitEvidence iface =
  ( iface & set_mi_decls decls
          & set_mi_ordinary_hashes []
          & set_mi_deps (withRuleMods [] (mi_deps iface))
          & set_mi_self_recomp (fmap (\sr -> sr { mi_sr_usages = usages }) (mi_self_recomp_info iface))
  , IfaceEvidence (concat entries) (mi_abi_ordinary_hashes (mi_abi_hashes iface))
                  (dep_rule_mods (mi_deps iface)) changes )
  where
    (decls, entries) = unzip [ ((fp, bare), es)
                             | (fp, d) <- mi_decls iface
                             , let (bare, es) = splitDecl d ]
    (usages, changes) = foldr split ([], []) (zip [0..] (fromMaybe [] (mi_usages iface)))
    split (i, UsageHomeModuleInterface m h) ~(us, cs) = (us, (i, Just (m, h)) : cs)
    split (i, u@UsageHomeModule{usg_ordinary = True}) ~(us, cs) =
      (u { usg_ordinary = False } : us, (i, Nothing) : cs)
    split (_, u) ~(us, cs) = (u : us, cs)

-- | Include associated families. Their names share the module namespace.
splitDecl :: IfaceDecl -> (IfaceDecl, [(OccName, DeclEvidence)])
splitDecl d = case d of
  IfaceId{ifIdTotality = tot, ifIdLogicalResult = lr, ifIdSourceProofRules = rules}
    | tot /= TotalityUnchecked || lr /= NoLogicalResult || not (null rules) ->
      ( d { ifIdTotality = TotalityUnchecked, ifIdLogicalResult = NoLogicalResult
          , ifIdSourceProofRules = [] }, entry (IdEvidence rules tot lr) )
  IfaceSynonym{ifSynSourceProofRules = rules@(_:_)} ->
    (d { ifSynSourceProofRules = [] }, entry (SynonymEvidence rules))
  IfaceAxiom{ifAxSourceProofRules = rules@(_:_)} ->
    (d { ifAxSourceProofRules = [] }, entry (AxiomEvidence rules))
  IfaceData{ifAssumedTrusted = True} ->
    (d { ifAssumedTrusted = False }, entry TrustedData)
  IfaceFamily{ifFamLogicalResult = True} ->
    (d { ifFamLogicalResult = False }, entry LogicalFamily)
  IfaceClass{ifBody = body@IfConcreteClass{ifATs = ats@(_:_)} } ->
    let (bare, entries) = unzip [ (IfaceAT decl def, es)
                                | IfaceAT at def <- ats
                                , let (decl, es) = splitDecl at ]
    in (d { ifBody = body { ifATs = bare } }, concat entries)
  _ -> (d, [])
  where
    entry e = [(getOccName d, e)]

-- | Set the cross-module rule dependencies in canonical order.
withRuleMods :: [Module] -> Dependencies -> Dependencies
withRuleMods mods deps = runIdentity (dep_rule_mods_update deps (const (Identity mods)))

-- | Check presence and integrity before installing lazy evidence.
readEvidence :: NameCache -> Maybe Fingerprint -> ExtensibleFields -> ModIface -> IO ModIface
readEvidence nc expected fields iface = do
  actual <- evidenceFingerprint fields
  when (actual /= expected) $
    throwGhcExceptionIO (ProgramError "Missing or inconsistent declaration evidence. Rebuild the module.")
  stored <- readFieldWith evidenceField (\h -> unsafeInterleaveIO (getWithUserData nc h)) fields
  pure $ case stored of
    Nothing -> iface
    Just evidence ->
      let table = mkOccEnv (evidenceDecls evidence)
          decls = [ (fp, restoreDecl table d) | (fp, d) <- mi_decls iface ]
          restore sr = sr { mi_sr_usages = restoreUsages 0 (evidenceUsages evidence) (mi_sr_usages sr) }
      in iface & set_mi_decls decls
               & set_mi_ordinary_hashes (evidenceHashes evidence)
               & set_mi_deps (withRuleMods (evidenceRuleMods evidence) (mi_deps iface))
               & set_mi_self_recomp (fmap restore (mi_self_recomp_info iface))

-- | Read a row only when the corresponding metadata is needed.
restoreDecl :: OccEnv DeclEvidence -> IfaceDecl -> IfaceDecl
restoreDecl table d@IfaceClass{ifBody = body@IfConcreteClass{ifATs = ats}} =
  d { ifBody = body { ifATs = [ IfaceAT (restoreDecl table at) def | IfaceAT at def <- ats ] } }
restoreDecl table d = case lookupOccEnv table (getOccName d) of
  Nothing -> d
  Just row -> case d of
    IfaceId{} ->
      let (rules, tot, lr) = case row of
            IdEvidence rs t l -> (rs, t, l)
            _ -> invalid
      in d { ifIdSourceProofRules = rules, ifIdTotality = tot, ifIdLogicalResult = lr }
    IfaceSynonym{} -> d { ifSynSourceProofRules = case row of SynonymEvidence rs -> rs; _ -> invalid }
    IfaceAxiom{} -> d { ifAxSourceProofRules = case row of AxiomEvidence rs -> rs; _ -> invalid }
    IfaceFamily{} -> d { ifFamLogicalResult = case row of LogicalFamily -> True; _ -> invalid }
    IfaceData{} -> d { ifAssumedTrusted = case row of TrustedData -> True; _ -> invalid }
    _ -> invalid
  where
    invalid = throwGhcException (ProgramError "Declaration evidence does not match the declaration.")

-- | A position either inserts a full-interface check or marks a home usage
-- as ordinary. Positions refer to the original, complete list.
restoreUsages :: Int -> [(Int, Maybe (Module, Fingerprint))] -> [Usage] -> [Usage]
restoreUsages _ [] us = us
restoreUsages i changes@((j, change) : rest) us
  | i == j, Just (m, h) <- change =
      UsageHomeModuleInterface m h : restoreUsages (i+1) rest us
  | i == j, Nothing <- change, u@UsageHomeModule{} : more <- us =
      u { usg_ordinary = True } : restoreUsages (i+1) rest more
  | i < j, u : more <- us = u : restoreUsages (i+1) changes more
  | otherwise = throwGhcException (ProgramError "Invalid position in interface usage evidence.")

{- Note [Source table locations in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A source table supplies a checked equation for each constructor clause.
Keep its producer location for diagnostics in a separately compiled client.
Source coordinates do not affect type equality. IfaceAxiom's Binary instance
therefore excludes ifAxSourceSpans from the declaration and its ABI hash.
Store them in an optional field keyed by the local axiom name, in branch order.
This also keeps the interface format compatible with compilers without this
field. Use the ordinary interface dictionary within the field to share file
names as recorded in the source spans.

Include these locations in the full interface hash. This allows the producer
to rewrite its interface when a clause moves, even with -fno-write-if-self-recomp.
A client still checks the unchanged ABI of the equations. See addFingerprints
in GHC.Iface.Recomp.
-}

sourceTableField :: String
sourceTableField = "ghc.source-table-locations.v1"

-- | Collect locations from the interface declarations, which are in OccName order.
-- Collapse uniform span lists (for example character tables where every branch
-- shares the owner span) to a single entry.
sourceTableLocations :: [(a, IfaceDecl)] -> [(OccName, [BinSrcSpan])]
sourceTableLocations decls =
    [ (nameOccName name, compress spans)
    | (_, IfaceAxiom{ifName = name, ifAxSourceSpans = spans}) <- decls, not (null spans) ]
  where
    compress (s : ss) | all (== s) ss = [BinSrcSpan s]
    compress ss = map BinSrcSpan ss

{- Note [Compact character tables in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Large unary character mappings (such as Unicode case-mapping tables with ~1,500
equations) otherwise serialise ~1,500 full `IfaceAxBranch` ASTs into `mi_decls`,
consuming ~60 KB per module.

When writing an interface, `compressCharAxioms` detects any `IfaceAxiom` with
more than 64 literal unary `Char` branches followed by a unary variable default
branch (and no source proof rules):

* It replaces `ifAxBranches` with `[]` in the written `IfaceAxiom` and stores a
  compact delta/run-length encoded `IfaceCharTable` in the optional
  `charTablesField` (`"ghc.char-tables.v1"`) extensible field.
* `IfaceCharToCharRuns` encodes contiguous code-point runs with a constant
  delta (`(start, len, delta)`). `IfaceCharToEnumRuns` encodes runs over a
  palette of up to 64 distinct RHS `IfaceType`s (for `Char -> Bool` or enum
  mappings).
* The trailing default branch drops its redundant `ifaxbIncomps` list (which
  `GHC.IfaceToCore` recomputes in `computeAxiomIncomps` anyway).
* On read (`getIfaceWithExtFields`), `decompressCharAxiom` restores
  `ifAxBranches` lazily, so runtime-only importers never allocate the expanded
  branch list, while nominal type-family equality, forwarding aliases, and
  `-fno-code` work unchanged.
-}

-- | Extract compact character tables from large unary Char axioms before
-- serialising `mi_decls`.
compressCharAxioms :: [(a, IfaceDecl)] -> ([(a, IfaceDecl)], [(OccName, IfaceCharTable)])
compressCharAxioms decls = foldr step ([], []) decls
  where
    step entry@(fp, decl@IfaceAxiom{ ifName = name
                                   , ifAxBranches = brs
                                   , ifAxSourceProofRules = [] }) (ds, ts)
      | Just tbl <- compressCharAxiom brs
      = ((fp, decl { ifAxBranches = [] }) : ds, (nameOccName name, tbl) : ts)
    step entry (ds, ts) = (entry : ds, ts)

-- | Delta/run-length encode a large unary Char closed-family axiom (> 64
-- literal branches plus one trailing variable default branch).
compressCharAxiom :: [IfaceAxBranch] -> Maybe IfaceCharTable
compressCharAxiom brs
  | lengthAtLeast brs 65
  , Just (lit_brs, def_br) <- splitLast brs
  , is_unary_var_default def_br
  , Just pairs <- traverse extract_char_row lit_brs
  = let def_clean = def_br { ifaxbIncomps = [] }
    in case traverse extract_char_rhs pairs of
         Just char_pairs ->
           Just (IfaceCharTable (IfaceCharToCharRuns (encode_runs char_pairs)) def_clean)
         Nothing ->
           case encode_enum_palette pairs of
             Just (pal, idx_pairs) ->
               Just (IfaceCharTable (IfaceCharToEnumRuns pal (encode_runs idx_pairs)) def_clean)
             Nothing -> Nothing
  | otherwise = Nothing
  where
    splitLast []     = Nothing
    splitLast [x]    = Just ([], x)
    splitLast (x:xs) = do { (ys, z) <- splitLast xs; Just (x : ys, z) }

    is_unary_var_default IfaceAxBranch{ ifaxbTyVars = [_]
                                      , ifaxbEtaTyVars = []
                                      , ifaxbCoVars = []
                                      , ifaxbLHS = IA_Arg (IfaceTyVar _) (IfaceForAllTyFlag Required) IA_Nil }
      = True
    is_unary_var_default _ = False

    extract_char_row IfaceAxBranch{ ifaxbTyVars = []
                                  , ifaxbEtaTyVars = []
                                  , ifaxbCoVars = []
                                  , ifaxbRoles = []
                                  , ifaxbIncomps = []
                                  , ifaxbLHS = IA_Arg (IfaceLitTy (IfaceCharTyLit c)) (IfaceForAllTyFlag Required) IA_Nil
                                  , ifaxbRHS = rhs }
      = Just (ord c, rhs)
    extract_char_row _ = Nothing

    extract_char_rhs (cp, IfaceLitTy (IfaceCharTyLit c_out)) = Just (cp, ord c_out - cp)
    extract_char_rhs _ = Nothing

    encode_runs :: [(Int, Int)] -> [(Int, Int, Int)]
    encode_runs [] = []
    encode_runs ((cp0, val0) : rest) = go cp0 1 val0 rest
      where
        go !start !len !val [] = [(start, len, val)]
        go !start !len !val ((cp, v) : xs)
          | cp == start + len && v == val = go start (len + 1) val xs
          | otherwise                     = (start, len, val) : go cp 1 v xs

    encode_enum_palette :: [(Int, IfaceType)] -> Maybe ([IfaceType], [(Int, Int)])
    encode_enum_palette = go Map.empty [] 0 []
      where
        go _ rev_pal _ rev_pairs [] = Just (reverse rev_pal, reverse rev_pairs)
        go !pal_map rev_pal !next_idx rev_pairs ((cp, rhs) : xs) =
          case Map.lookup rhs pal_map of
            Just idx -> go pal_map rev_pal next_idx ((cp, idx) : rev_pairs) xs
            Nothing
              | next_idx >= 64 -> Nothing
              | otherwise ->
                  go (Map.insert rhs next_idx pal_map)
                     (rhs : rev_pal)
                     (next_idx + 1)
                     ((cp, next_idx) : rev_pairs)
                     xs

-- | Expand a compact 'IfaceCharTable' back into its ordered 'IfaceAxBranch' list.
decompressCharAxiom :: IfaceCharTable -> [IfaceAxBranch]
decompressCharAxiom (IfaceCharTable kind def_br) = lit_branches ++ [def_br]
  where
    mk_br !cp rhs = IfaceAxBranch
      { ifaxbTyVars    = []
      , ifaxbEtaTyVars = []
      , ifaxbCoVars    = []
      , ifaxbLHS       = IA_Arg (IfaceLitTy (IfaceCharTyLit (chr cp))) (IfaceForAllTyFlag Required) IA_Nil
      , ifaxbRoles     = []
      , ifaxbRHS       = rhs
      , ifaxbIncomps   = []
      }
    lit_branches = case kind of
      IfaceCharToCharRuns runs ->
        [ mk_br cp (IfaceLitTy (IfaceCharTyLit (chr (cp + delta))))
        | (start, len, delta) <- runs
        , cp <- [start .. start + len - 1] ]
      IfaceCharToEnumRuns pal runs ->
        let pal_arr = listArray (0, length pal - 1) pal
        in [ mk_br cp (pal_arr ! idx)
           | (start, len, idx) <- runs
           , cp <- [start .. start + len - 1] ]

-- | Put a piece of data with an initialised `UserData` field. This
-- is necessary if you want to serialise Names or FastStrings.
-- It also writes a symbol table and the dictionary.
-- This segment should be read using `getWithUserData`.
putWithUserData :: Binary a => TraceBinIFace -> CompressionIFace -> WriteBinHandle -> a -> IO ()
putWithUserData traceBinIface compressionLevel bh payload = do
  (name_count, fs_count, ifacetype_count, _b) <- putWithTables compressionLevel bh (\bh' -> put bh' payload)

  case traceBinIface of
    QuietBinIFace         -> return ()
    TraceBinIFace printer -> do
       printer (text "writeBinIface:" <+> int name_count
                                      <+> text "Names")
       printer (text "writeBinIface:" <+> int fs_count
                                      <+> text "dict entries")
       printer (text "writeBinIface:" <+> int ifacetype_count
                                      <+> text "iface type entries")

-- | Write name/symbol/ifacetype tables
--
-- 1. setup the given BinHandle with Name/FastString/IfaceType table handling
-- 2. write the following
--    - FastString table pointer
--    - Name table pointer
--    - IfaceType table pointer
--    - payload
--    - IfaceType table
--    - Name table
--    - FastString table
--
-- It returns (number of names, number of FastStrings, number of IfaceTypes, payload write result)
--
-- See Note [Order of deduplication tables during iface binary serialisation]
putWithTables :: CompressionIFace -> WriteBinHandle -> (WriteBinHandle -> IO b) -> IO (Int, Int, Int, b)
putWithTables compressionLevel bh' put_payload = do
  -- Initialise deduplicating tables.
  (fast_wt, fsWriter) <- initFastStringWriterTable
  (name_wt, nameWriter) <- initNameWriterTable
  (ifaceType_wt, ifaceTypeWriter) <- initWriteIfaceType compressionLevel

  -- Initialise the 'WriterUserData'.
  --
  -- Similar to how 'getTables' calls 'addReaderToUserData', here we
  -- call 'addWriterToUserData' instead of 'setWriterUserData', to
  -- avoid overwriting existing writers of other types in bh'.
  let bh =
        addWriterToUserData fsWriter
          $ addWriterToUserData nameWriter
          -- We sometimes serialise binding and non-binding names differently, but
          -- not during 'ModIface' serialisation. Here, we serialise both to the same
          -- deduplication table.
          --
          -- See Note [Binary UserData]
          $ addWriterToUserData
            (mkWriter $ \bh name -> putEntry nameWriter bh $ getBindingName name)
          $ addWriterToUserData ifaceTypeWriter bh'

  ([fs_count, name_count, ifacetype_count] , r) <-
    -- The order of these entries matters!
    --
    -- See Note [Order of deduplication tables during iface binary serialisation] for details.
    putAllTables bh [fast_wt, name_wt, ifaceType_wt] $ do
      put_payload bh

  return (name_count, fs_count, ifacetype_count, r)

-- | Write all deduplication tables to disk after serialising the
-- main payload.
--
-- Writes forward pointers to the deduplication tables before writing the payload
-- to allow deserialisation *before* the payload is read again.
putAllTables :: WriteBinHandle -> [WriterTable] -> IO b -> IO ([Int], b)
putAllTables _ [] act = do
  a <- act
  pure ([], a)
putAllTables bh (x : xs) act = do
  (r, (res, a)) <- forwardPutRel bh (const $ putTable x bh) $ do
    putAllTables bh xs act
  pure (r : res, a)

-- | Initial ram buffer to allocate for writing interface files
initBinMemSize :: Int
initBinMemSize = 1024 * 1024

binaryInterfaceMagic :: Platform -> FixedLengthEncoding Word32
binaryInterfaceMagic platform
 | target32Bit platform = FixedLengthEncoding 0x1face
 | otherwise            = FixedLengthEncoding 0x1face64


{-
Note [Deduplication during iface binary serialisation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When we serialise a 'ModIface', many symbols are redundant.
For example, there can be many duplicated 'FastString's and 'Name's.
To save space, we deduplicate duplicated symbols, such as 'FastString' and 'Name',
by maintaining a table of already seen symbols.

Besides saving a lot of disk space, this additionally enables us to automatically share
these symbols when we read the 'ModIface' from disk, without additional mechanisms such as 'FastStringTable'.

The general idea is, when serialising a value of type 'Name', we first have to create a deduplication
table (see 'putWithTables.initNameWriterTable' for example). Then, we create a 'BinaryWriter' function
which we add to the 'WriterUserData'. When this 'BinaryWriter' is used to serialise a value of type 'Name',
it looks up whether we have seen this value before. If so, we write an index to disk.
If we haven't seen the value before, we add it to the deduplication table and produce a new index.

Both the 'ReaderUserData' and 'WriterUserData' can contain many 'BinaryReader's and 'BinaryWriter's
respectively, which can each individually be tweaked to use a deduplication table, or to serialise
the value without deduplication.

After the payload (e.g., the 'ModIface') has been serialised to disk, we serialise the deduplication tables
to disk. This happens in 'putAllTables', where we serialise all tables that we use during 'ModIface'
serialisation. See 'initNameWriterTable' and 'putSymbolTable' for an implementation example.
This uses the 'real' serialisation function, e.g., 'serialiseName'.
However, these tables need to be deserialised before we can read the 'ModIface' from disk.
Thus, we write before the 'ModIface' a forward pointer to the deduplication table, so we can
read this table before deserialising the 'ModIface'.

To add a deduplication table for a type, let us assume 'IfaceTyCon', you need to do the following:

* The 'Binary' instance 'IfaceTyCon' needs to dynamically look up the serialiser function instead of
  serialising the value of 'IfaceTyCon'. It needs to look up the serialiser in the 'ReaderUserData' and
  'WriterUserData' respectively.
  This allows us to change the serialisation of 'IfaceTyCon' at run-time.
  We can still serialise 'IfaceTyCon' to disk directly, or use a deduplication table to reduce the size of
  the .hi file.

  For example:

  @
    instance Binary IfaceTyCon where
      put_ bh ty = case findUserDataWriter (Proxy @IfaceTyCon) bh of
        tbl -> putEntry tbl bh ty
      get bh     = case findUserDataReader (Proxy @IfaceTyCon) bh of
        tbl -> getEntry tbl bh
  @

  We include the signatures of 'findUserDataWriter' and 'findUserDataReader' to make this code example
  easier to understand:

  @
    findUserDataReader :: Typeable a => Proxy a -> ReadBinHandle -> BinaryReader a
    findUserDataWriter :: Typeable a => Proxy a -> WriteBinHandle -> BinaryWriter a
  @

  where 'BinaryReader' and 'BinaryWriter' correspond to the 'Binary' class methods
  'get' and 'put_' respectively, thus:

  @
    newtype BinaryReader s = BinaryReader { getEntry :: ReadBinHandle -> IO s }

    newtype BinaryWriter s = BinaryWriter { putEntry :: WriteBinHandle -> s -> IO () }
  @

  'findUserData*' looks up the serialisation function for 'IfaceTyCon', which we then subsequently
  use to serialise said 'IfaceTyCon'. If no such serialiser can be found, 'findUserData*'
  crashes at run-time.

* Whenever a value of 'IfaceTyCon' needs to be serialised, there are two serialisation functions involved:

  * The literal serialiser that puts/gets the value to/from disk:
      Writes or reads a value of type 'IfaceTyCon' from the 'Write/ReadBinHandle'.
      This serialiser is primarily used to write the values stored in the deduplication table.
      It is also used to read the values from disk.

  * The deduplicating serialiser:
      Replaces the serialised value of 'IfaceTyCon' with an offset that is stored in the
      deduplication table.
      This serialiser is used while serialising the payload.

  We need to add the deduplicating serialiser to the 'ReaderUserData' and 'WriterUserData'
  respectively, so that 'findUserData*' can find them.

  For example, adding a serialiser for writing 'IfaceTyCon's:

  @
    let bh0 :: WriteBinHandle = ...
        putIfaceTyCon = ... -- Serialises 'IfaceTyCon' to disk
        bh = addWriterToUserData (mkSomeBinaryWriter putIfaceTyCon) bh0
  @

  Naturally, you have to do something similar for reading values of 'IfaceTyCon'.

  The provided code example implements the previous behaviour:
  serialise all values of type 'IfaceTyCon' directly. No deduplication is happening.

  Now, instead of literally putting the value, we can introduce a deduplication table!
  Instead of specifying 'putIfaceTyCon', which writes a value of 'IfaceTyCon' directly to disk,
  we provide a function that looks up values in a table and provides an index of each value
  we have already seen.
  If the particular 'IfaceTyCon' we want to serialise isn't already in the de-dup table,
  we allocate a new index and extend the table.

  See the definition of 'initNameWriterTable' and 'initNameReaderTable' for example deduplication tables.

* Storing the deduplication table.

  After the deduplicating the elements in the payload (e.g., 'ModIface'), we now have a deduplication
  table full with all the values.
  We serialise this table to disk using the real serialiser (e.g., 'putIfaceTyCon').

  When serialisation is complete, we write out the de-dup table in 'putAllTables',
  serialising each 'IfaceTyCon' in the table.  Of course, doing so might in turn serialise
  another de-dup'd thing (e.g. a FastString), thereby extending its respective de-dup table.

Note [Order of deduplication tables during iface binary serialisation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Serialisation of 'ModIface' uses tables to deduplicate symbols that occur often.
See Note [Deduplication during iface binary serialisation].

After 'ModIface' has been written to disk, we write the deduplication tables.
Writing a table may add additional entries to *other* deduplication tables, thus
we need to make sure that the symbol table we serialise only depends on
deduplication tables that haven't been written to disk yet.

For example, assume we maintain deduplication tables for 'FastString' and 'Name'.
The symbol 'Name' depends on 'FastString', so serialising a 'Name' may add a 'FastString'
to the 'FastString' deduplication table.
Thus, 'Name' table needs to be serialised to disk before the 'FastString' table.

When we read the 'ModIface' from disk, we consequentially need to read the 'FastString'
deduplication table from disk, before we can deserialise the 'Name' deduplication table.
Therefore, before we serialise the tables, we write forward pointers that allow us to jump ahead
to the table we need to deserialise first.
What deduplication tables exist and the order of serialisation is currently statically specified
in 'putWithTables'. 'putWithTables' also takes care of the serialisation of used deduplication tables.
The deserialisation of the deduplication tables happens 'getTables', using 'Binary' utility
functions such as 'forwardGetRel'.

Here, a visualisation of the table structure we currently have (ignoring 'ExtensibleFields'):

┌──────────────┐
│   Headers    │
├──────────────┤
│   Ptr FS     ├────────┐
├──────────────┤        │
│   Ptr Name   ├─────┐  │
├──────────────┤     │  │
│              │     │  │
│   ModIface   │     │  │
│   Payload    │     │  │
│              │     │  │
├──────────────┤     │  │
│              │     │  │
│  Name Table  │◄────┘  │
│              │        │
├──────────────┤        │
│              │        │
│   FS Table   │◄───────┘
│              │
└──────────────┘

-}

{-
Note [Lazy ReaderUserData during IfaceType serialisation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Serialising recursive data types, such as 'IfaceType', requires some trickery
to inject the deduplication table at the right moment.

When we serialise a value of 'IfaceType', we might encounter new 'IfaceType' values.
For example, 'IfaceAppTy' has an 'IfaceType' field, which we want to deduplicate as well.
Thus, when we serialise an 'IfaceType', we might add new 'IfaceType's to the 'GenericSymbolTable'
(i.e., the deduplication table). These 'IfaceType's are then subsequently also serialised to disk,
and uncover new 'IfaceType' values, etc...
In other words, when we serialise an 'IfaceType' we write it out using a post-order traversal.
See 'putGenericSymbolTable' for the implementation.

Now, when we deserialise the deduplication table, reading the first element of the deduplication table
will fail, as deserialisation requires that we read the child elements first. Remember, we wrote them to disk
using a post-order traversal.
To make this work, we therefore use 'lazyGet'' to lazily read the parent 'IfaceType', but delay the actual
deserialisation. We just assume that once you need to force a value, the deduplication table for 'IfaceType'
will be available.

That's where 'bhRef' comes into play:

@
    bhRef <- newIORef (error "used too soon")
    ud <- unsafeInterleaveIO (readIORef bhRef)
    ...
    ifaceTypeReaderTable <- initReadIfaceTypeTable ud
    ...
    writeIORef bhRef (getReaderUserData bhFinal)
@

'ud' is the 'ReaderUserData' that will eventually contain the deduplication table for 'IfaceType'.
As deserialisation of the 'IfaceType' needs the deduplication table, we provide a
promise that it will exist in the future (represented by @unsafeInterleaveIO (readIORef bhRef)@).
We pass 'ud' to 'initReadIfaceTypeTable', so the deserialisation will use the promised deduplication table.

Once we have "read" the deduplication table, it will be available in 'bhFinal', and we fulfill the promise
that the deduplication table for 'IfaceType' exists when forced.
-}

-- -----------------------------------------------------------------------------
-- The symbol table
--

initReadIfaceTypeTable :: ReaderUserData -> IO (ReaderTable IfaceType)
initReadIfaceTypeTable ud = do
  pure $
    ReaderTable
      { getTable = getGenericSymbolTable (\bh -> lazyGet' getIfaceType (setReaderUserData bh ud))
      , mkReaderFromTable = \tbl -> mkReader (getGenericSymtab tbl)
      }

initWriteIfaceType :: CompressionIFace -> IO (WriterTable, BinaryWriter IfaceType)
initWriteIfaceType compressionLevel = do
  sym_tab <- initGenericSymbolTable @(Map IfaceType)
  pure
    ( WriterTable
        { putTable = putGenericSymbolTable sym_tab (lazyPut' putIfaceType)
        }
    , mkWriter $ ifaceWriter sym_tab
    )
  where
    ifaceWriter sym_tab = case compressionLevel of
      NormalCompression -> literalIfaceTypeSerialiser
      SafeExtraCompression -> ifaceTyConAppSerialiser sym_tab
      MaximumCompression -> fullIfaceTypeSerialiser sym_tab

    ifaceTyConAppSerialiser sym_tab bh ty = case ty of
      IfaceTyConApp {} -> do
        put_ bh ifaceTypeSharedByte
        putGenericSymTab sym_tab bh ty
      _ -> putIfaceType bh ty

    fullIfaceTypeSerialiser sym_tab bh ty = do
      put_ bh ifaceTypeSharedByte
      putGenericSymTab sym_tab bh ty

    literalIfaceTypeSerialiser = putIfaceType


initNameReaderTable :: NameCache -> IO (ReaderTable Name)
initNameReaderTable cache = do
  return $
    ReaderTable
      { getTable = \bh -> getSymbolTable bh cache
      , mkReaderFromTable = \tbl -> mkReader (getSymtabName tbl)
      }

data BinSymbolTable = BinSymbolTable {
        bin_symtab_next :: !FastMutInt,
                        -- ^ The next index to use
        bin_symtab_map  :: !(IORef (NameEnv Int, ModuleEnv [(Int,Name)]))
                        -- ^ Deduplication indexed by Name
                        -- ; Group table data by module for serialization
  }

initNameWriterTable :: IO (WriterTable, BinaryWriter Name)
initNameWriterTable = do
  symtab_next <- newFastMutInt 0
  symtab_map <- newIORef (emptyNameEnv, emptyModuleEnv)
  let bin_symtab =
        BinSymbolTable
          { bin_symtab_next = symtab_next
          , bin_symtab_map  = symtab_map
          }

  let put_symtab bh = do
        name_count <- readFastMutInt symtab_next
        (_, symtab_tbl) <- readIORef symtab_map
        putSymbolTable bh name_count symtab_tbl
        pure name_count

  return
    ( WriterTable
        { putTable = put_symtab
        }
    , mkWriter $ putName bin_symtab
    )


{- |
The symbol table payload will look like:

  <total name count>
  $modules.size
  for (mod, names) in $modules:
    $mod
    $names.size
    for table_ix, occ in $names
      $table_ix
      $name.occ
      $name.is_known_key
-}
putSymbolTable :: WriteBinHandle -> Int -> ModuleEnv [(Int, Name)] -> IO ()
putSymbolTable bh name_count symtab = do
    put_ bh name_count
    put_ bh (sizeModuleEnv symtab)
    forM_ (moduleEnvToList symtab) $ \(mod,names) -> do
      put_ bh mod
      put_ bh (length names)
      forM_ names $ \(table_ix, name) -> do
        let occ = assertPpr (isExternalName name) (ppr name) (nameOccName name)
        put_ bh table_ix
        put_ bh occ
        put_ bh (isKnownKeyName name)

-- | Decode the symbol table -- layout set by 'putSymbolTable'.
getSymbolTable :: ReadBinHandle -> NameCache -> IO (SymbolTable Name)
-- Create an array of Names for the symbols and add them to the NameCache
getSymbolTable bh name_cache = do
    sz <- get bh :: IO Int
    updateNameCache' name_cache $ \cache0 -> do
      mut_arr <- newArray_ (0, sz-1) :: IO (IOArray Int Name)
      mods_sz <- get bh :: IO Int
      cache <-
        foldGet' (fromIntegral mods_sz) bh cache0 $ \_mod_ix (mod,mod_nms_sz) cache1 ->
          foldGet' (fromIntegral (mod_nms_sz::Int)) bh cache1 (deserialise_one mut_arr mod)
      arr <- unsafeFreeze mut_arr
      return (cache, arr)
  where
    deserialise_one :: (IOArray Int Name)
                    -> Module
                    -> Word -> (Int, OccName, Bool)
                    -> OrigNameCache -> IO OrigNameCache
    deserialise_one mut_arr mod _mod_nms_ix (table_ix, occ, is_known_key) cache2 = do
      case lookupOrigNameCache cache2 mod occ of
        Just name -> do
          writeArray mut_arr table_ix name
          return cache2
        Nothing
          | is_known_key -> do
              let uniq = lookupOccEnv knownKeyOccMap occ `orElse`
                           pprPanic "getSymbolTable" (ppr occ)
              extend_cache_with (mkKnownKeyName uniq mod occ noSrcSpan)
          | otherwise -> do
              uniq <- takeUniqFromNameCache name_cache
              extend_cache_with (mkExternalName uniq mod occ noSrcSpan)
      where
        extend_cache_with name = do
          let cache3 = extendOrigNameCache cache2 mod occ name
          writeArray mut_arr table_ix name
          return cache3


{-
Note [Symbol table representation of names]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For serialisation we divide Names into two classes:
  * Compact     Names are serialised simply as their unique.
  * Non-compact Names are entered into the Symbol Table of the interface file,
                      and serialised as the index into that table

In more detail:
* Compact Names comprise
  - All WiredIn Names
  - All Names related to tuples, whether WiredIn or not.  See (ST2) below.

* The key property of a compact Name is that GHC can compute the Name from
  its Unique, via `lookupCompactName`:
    - For most wired-in names, we look up in the `wiredInNameMap`.
    - For names related to tuples, we use `knownUniqueTupleName`
  Tuples aren't included in the wired-in names map: see (ST1) below

* Serialisation is done by `putName`:
  - When we serialise a compact Name,
    we serialise it as a single 32-bit word:
      10xxxxxx xxyyyyyy yyyyyyyy yyyyyyyy
    where xxxx is the tag, and yyyy is the payload.
    The function `wiredInNamesOkay` checks that the wired-in names all have
    uniques that fit into the `yyy` field.

  - When we serialise a non-compact name:
      - We look it up in the (stateful, growing) symbol table
      - If it not there we add it to the symbol table
      - We serialise the occurrenc to a single 32-bit word:
          00xxxxxx xxxxxxxx xxxxxxxx xxxxxxxx
        where `xxxxx` is an index into the symbol table.

* Deserialision is done by `getName`.  We read a 32-bit word
  - If the MSB is `10` it must be a compact name, so we use
    `lookupCompactName` to get from the Unique to the Name.
  - If the MSB is `00` it must be a non-compact Name,
    so we look it up in the symbol table.

Wrinkles:

(ST1) There are many, many tuple types and constructors, so we don't put
  them in the wiredInNameMap. Instead we put them in a distinct part of the
  Unique namespace, and provide
     knownUniqueTupleName :: Unique -> Maybe Name
  to identify such a Unique and map it to the corresponding Name.
  See Note [Infinite families of known-key names].

(ST2) A wired-in data constructor, like (#,#) has a related, also wired-in
  (promoted) type constructor; see `mkPromotedDataCon`.  That type constructor
  in turn contains its `TyConRepName` (e.g. $tc'(#,#)) to support Typeable.

  That `TyConRepName` is built by `mkPrelTyConRepName`, but it is /not/
  wired-in.  Why not? Because its definition involves fingerprints etc.  (Maybe
  it could be made wired-in, but it would tricky, and there is no point.)

  Nevertheless, although it is not wired-in, it is /compact/; that is, we can
  serialise and de-serialise it using the mechanisms above.

  This idea is, however, entirely optional.  You could delete the line in
  `isCompactName` that tests for `knownUniqueTupleName` and then the
  TyConRepNames would be serialised as non-compact names, and everything would
  work. Fewer tests, but Typeable-heavy code might have bigger interface files.
-}

isCompactName :: Name -> Bool
-- See Note [Symbol table representation of names]
isCompactName n
  | isWiredInName n                              = True   -- This will catch tuples too!
  | isJust (knownUniqueTupleName (nameUnique n)) = True   -- Optional: see wrinkle (ST2)
  | otherwise                                    = False

lookupCompactName :: Unique -> Name
-- See Note [Symbol table representation of names]
lookupCompactName u
  | Just n <- knownUniqueTupleName u               = n    -- See wrinkle (ST1)
  | Just n <- lookupUFM_Directly wiredInNamesMap u = n
  | otherwise = pprPanic "lookupCompactName" (ppr u $$ char tag $$ ppr ix)
  where
     (tag, ix) = unpkUniqueGrimily u

-- See Note [Symbol table representation of names]
putName :: BinSymbolTable -> WriteBinHandle -> Name -> IO ()
putName BinSymbolTable{
               bin_symtab_map = symtab_map_ref,
               bin_symtab_next = symtab_next }
        bh name
  | isCompactName name
  , let (c, u) = unpkUniqueGrimily (nameUnique name) -- INVARIANT: (ord c) fits in 8 bits
  = -- assert (u < 2^(22 :: Int))
    put_ bh (0x80000000
             .|. (fromIntegral (ord c) `shiftL` 22)
             .|. (fromIntegral u :: Word32))

  | otherwise
  = do (symtab_map,symtab_tbl) <- readIORef symtab_map_ref
       case lookupNameEnv symtab_map name of
         Just off -> put_ bh (fromIntegral off :: Word32)
         Nothing -> do
          off <- freshIndex
          let mod = nameModule name
          let mod_nms = fromMaybe [] (lookupModuleEnv symtab_tbl mod)

          let !symtab_map' = extendNameEnv symtab_map name off
          let !symtab_tbl' = extendModuleEnv symtab_tbl mod ((off,name):mod_nms)
          writeIORef symtab_map_ref $! ( symtab_map',  symtab_tbl' )

          put_ bh (fromIntegral off :: Word32)
  where
    freshIndex :: IO Int
    freshIndex = do
      off <- readFastMutInt symtab_next
      -- massert (off < 2^(30 :: Int))
      writeFastMutInt symtab_next (off+1)
      return off

-- See Note [Symbol table representation of names]
getSymtabName :: SymbolTable Name
              -> ReadBinHandle -> IO Name
getSymtabName symtab bh = do
    i :: Word32 <- get bh
    case i .&. 0xC0000000 of
      0x00000000 -> return $! symtab ! fromIntegral i
      0x80000000 -> return $! lookupCompactName u
        where
          tag = chr (fromIntegral ((i .&. 0x3FC00000) `shiftR` 22))
          ix  = fromIntegral i .&. 0x003FFFFF
          u   = mkUniqueGrimilyWithTag tag ix

      _ -> pprPanic "getSymtabName:unknown name tag" (ppr i)
