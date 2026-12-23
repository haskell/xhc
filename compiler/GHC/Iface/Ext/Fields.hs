module GHC.Iface.Ext.Fields
   ( ExtensibleFields (..)
   , FieldName
   , emptyExtensibleFields
   -- * Reading
   , readField
   , readFieldWith
   , ReadDefinitions(..)
   , getIfaceFields
   -- * Writing
   , writeField
   , writeFieldWith
   -- * Deletion
   , deleteField
   -- * Known field names
   , sourceRuleHeadsField
   , typeEvalBodiesField
   , structuralTablesField
   , installedProofDepsField
   , installedProofUnitsField
   , definitionStampsField
   , reusableDefinitionsField
   , charTablesField
   )
where

import GHC.Prelude
import GHC.Utils.Binary

import Control.Monad
import Data.List (partition)
import Data.Map         ( Map )
import qualified Data.Map as Map
import Control.DeepSeq

type FieldName = String

newtype ExtensibleFields = ExtensibleFields { getExtensibleFields :: (Map FieldName BinData) }

instance Binary ExtensibleFields where
  put_ bh (ExtensibleFields fs) = do
    put_ bh (Map.size fs :: Int)

    -- Put the names of each field, and reserve a space
    -- for a payload pointer after each name:
    -- Write the optional cache last. Damage to its payload must not
    -- truncate a field that importers need.
    let (cache, ordinary) = partition ((== reusableDefinitionsField) . fst) (Map.toList fs)
    header_entries <- forM (ordinary ++ cache) $ \(name, dat) -> do
      put_ bh name
      field_p_p <- tellBinWriter bh
      put_ bh field_p_p
      return (field_p_p, dat)

    -- Now put the payloads and use the reserved space
    -- to point to the start of each payload:
    forM_ header_entries $ \(field_p_p, dat) -> do
      field_p <- tellBinWriter bh
      putAtRel bh field_p_p field_p
      seekBinWriter bh field_p
      put_ bh dat

  get bh = fst <$> getIfaceFields ReadDefinitions bh

-- | Only the previous compilation of the module itself can supply results
-- for reuse. An importer has no use for them.
data ReadDefinitions = ReadDefinitions | SkipDefinitions

-- | Read all the requested fields. Report whether we dropped a field so
-- the caller can release its storage. See Note [Reading stored definitions]
-- in GHC.Iface.Binary.
getIfaceFields :: ReadDefinitions -> ReadBinHandle -> IO (ExtensibleFields, Bool)
getIfaceFields mode bh = do
    n <- get bh :: IO Int

    -- Get the names and field pointers:
    header_entries <- replicateM n $
      (,) <$> get bh <*> getRelBin bh

    -- Seek to and get each field's payload:
    let wanted = case mode of
          ReadDefinitions -> header_entries
          SkipDefinitions -> filter ((/= reusableDefinitionsField) . fst) header_entries
    fields <- forM wanted $ \(name, field_p) -> do
      seekBinReaderRel bh field_p
      dat <- if name == reusableDefinitionsField then getBinDataView bh else get bh
      return (name, dat)

    let !result = Map.fromList fields
    -- Never use a cache from an ambiguous directory.
    return $ if Map.size result == n
      then (ExtensibleFields result, False)
      else (ExtensibleFields (Map.delete reusableDefinitionsField result), True)

instance NFData ExtensibleFields where
  rnf (ExtensibleFields fs) = rnf fs

emptyExtensibleFields :: ExtensibleFields
emptyExtensibleFields = ExtensibleFields Map.empty

--------------------------------------------------------------------------------
-- | Reading

readField :: Binary a => FieldName -> ExtensibleFields -> IO (Maybe a)
readField name = readFieldWith name get

readFieldWith :: FieldName -> (ReadBinHandle -> IO a) -> ExtensibleFields -> IO (Maybe a)
readFieldWith name read fields = sequence $ ((read =<<) . dataHandle) <$>
  Map.lookup name (getExtensibleFields fields)

--------------------------------------------------------------------------------
-- | Writing

writeField :: Binary a => FieldName -> a -> ExtensibleFields -> IO ExtensibleFields
writeField name x = writeFieldWith name (`put_` x)

writeFieldWith :: FieldName -> (WriteBinHandle -> IO ()) -> ExtensibleFields -> IO ExtensibleFields
writeFieldWith name write fields = do
  bh <- openBinMem 4096
  write bh
  --
  bd <- handleData bh
  return $ ExtensibleFields (Map.insert name bd $ getExtensibleFields fields)

deleteField :: FieldName -> ExtensibleFields -> ExtensibleFields
deleteField name (ExtensibleFields fs) = ExtensibleFields $ Map.delete name fs

-- | Extensible interface field recording active non-auto rule head 'Name's,
-- preserved when @-fno-code@ or @-fomit-interface-pragmas@ strips 'mi_rules'.
sourceRuleHeadsField :: FieldName
sourceRuleHeadsField = "ghc.source-rule-heads.v1"

-- | Extensible interface field recording type-level evaluation bodies and
-- ground dictionary method maps for non-withheld definitions, independent of
-- runtime @-O1@ unfoldings.
-- See Note [Type-level evaluation bodies in interfaces] in GHC.Iface.Make.
typeEvalBodiesField :: FieldName
typeEvalBodiesField = "ghc.type-eval-bodies.v1"

-- | Installed interfaces used by proofs, even without self-recompilation data.
-- See Note [Installed proof dependencies] in GHC.Iface.Make.
installedProofDepsField :: FieldName
installedProofDepsField = "ghc.installed-proof-deps.v1"

-- | Installed units whose compiled libraries were linked by compile-time
-- closed evaluation in types, even without self-recompilation data.
-- See Note [Installed proof dependencies] in GHC.Iface.Make.
installedProofUnitsField :: FieldName
installedProofUnitsField = "ghc.installed-proof-units.v1"

-- | The definitions that the stored proofs of a module use, with fingerprints.
-- See Note [Definition stamps] in GHC.Iface.DefinitionStamp.
definitionStampsField :: FieldName
definitionStampsField = "ghc.definition-stamps.v1"

-- | Local results for -freuse-definitions. See Note [Stored definitions]
-- in GHC.Tc.Reuse.File.
reusableDefinitionsField :: FieldName
reusableDefinitionsField = "ghc.reusable-definitions.v1"

-- | The functions whose tables have the form that the certifier of their callers
-- asks for. See Note [Ordinary fingerprints] in GHC.Iface.Recomp.Tables.
structuralTablesField :: FieldName
structuralTablesField = "ghc.structural-tables.v1"

-- | Extensible interface field storing delta/run-length encoded large unary
-- Char closed type-family axioms.
-- See Note [Compact character tables in interfaces] in GHC.Iface.Binary.
charTablesField :: FieldName
charTablesField = "ghc.char-tables.v1"
