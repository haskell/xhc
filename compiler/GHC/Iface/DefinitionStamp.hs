-- | Record which definitions a stored proof used, and check them later.
-- See Note [Definition stamps].
module GHC.Iface.DefinitionStamp
  ( DefinitionUse(..), DefinitionStamps, noDefinitionStamps, stampedNames, stampedUses
  , StampedDefinitions(..), stampDefinitions
  , DefinitionChange(..), ChangeReason(..), changedDefinition, changedStamp
  , definitionStamps, loadDefinitionStamps, writeDefinitionStamps
  ) where

import GHC.Prelude

import GHC.Core.TyCon (TyCon, closedFamilyTyConCoAxiom_maybe, tyConName)
import GHC.Driver.Env (HscEnv, hsc_NC, hsc_all_home_unit_ids, lookupIfaceByModuleHsc)
import GHC.Iface.Binary (CompressionIFace(NormalCompression), TraceBinIFace(QuietBinIFace), getWithUserData, putWithUserData)
import GHC.Iface.Env (lookupNameCache)
import GHC.Iface.Ext.Fields (ExtensibleFields, definitionStampsField, readFieldWith, writeFieldWith)
import GHC.Iface.Load (findAndReadIfaceRaw)
import GHC.Iface.Recomp.Tables (followsTable, functionTable_maybe, reachedFamilies)
import GHC.Tc.Utils.Env (lookupGlobal_maybe)
import GHC.Types.Name
  ( Name, OccName, isExternalName, isWiredInName, mkTcOcc, nameModule, nameModule_maybe, nameOccName, occNameString
  , sourceTableTermOcc, mkSourceTableOcc, stableNameCmp, uninterpretedTermOcc )
import GHC.Types.TyThing (TyThing(ATyCon))
import GHC.Types.TypeEnv (TypeEnv, lookupTypeEnv)
import GHC.Unit.Module (Module, getModuleInstantiation, moduleUnitId)
import GHC.Unit.Module.Env (ModuleEnv, emptyModuleEnv, extendModuleEnv, lookupModuleEnv)
import GHC.Unit.Module.ModIface (ModIface, ModIface_, mi_boot, mi_ext_fields, mi_hash_fn, mi_iface_hash, ordinaryFingerprint)
import GHC.Unit.Types (IsBootInterface(IsBoot, NotBoot))
import GHC.Data.Maybe (MaybeErr(..))
import GHC.Utils.Binary (Binary(..), getByte, putByte)
import GHC.Utils.Fingerprint (Fingerprint, fingerprint0)
import GHC.Utils.Monad (mapAccumLM)
import GHC.Utils.Outputable (Outputable(..), text, vcat, (<+>))
import GHC.Utils.Panic (panic)

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData(..))
import Data.Array (Array, elems, listArray, (!))
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (isPrefixOf, partition, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Semigroup ((<>))
import qualified Data.Set as Set

{- Note [Definition stamps]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
An interface can store a proof. A later compilation that uses the proof must
know if the definitions that the proof used are still the same. A stamp holds
the name of one definition and its fingerprint at the time of the use.

* 'stampDefinitions' makes the stamps. It works at each time of a compilation,
  also after the desugarer and after the optimiser.
* An interface has one field with all stamps of its module. It stores each
  definition once, and for each listed use the positions of the stamps that the
  use needs. So 'changedDefinition' checks the uses of one proof, and a change
  that another proof depends on does not matter.
* The field is part of the hash of the interface. It is not part of the ABI hash
  or of the hash of a declaration, so a new stamp does not compile an importer
  again.
* 'GHC.Iface.Recomp.checkVersions' checks the stamps of a module after its
  usages. If one does not match, GHC compiles the module again. So a stamp needs
  no usage. If the usages are unchanged, then each stamped module is still below
  this module, also if only optimised code mentions the name.
* A stamp reads only the interface of the module that defines the name. A
  fingerprint from another module on the path can be out of date. So a use of a
  body needs one stamp for each function that its equations reach.
* A use of a declaration stamps the ordinary fingerprint, which does not cover
  the body. See Note [Ordinary fingerprints] in GHC.Iface.Recomp.Tables.
* A stamp does not tell that a definition below its own has changed. If f uses
  g, and g uses h, then the stamp that f has for g does not cover h. Read the
  stamps of the module of g with 'loadDefinitionStamps' for that.
* GHC can build the equations of a function from the simplified Core of a module
  of another unit. No fingerprint of a declaration covers that Core, but the
  hash of the whole interface does. See Note [Installed proof dependencies] in
  GHC.Iface.Make. The stamp of such a function holds that hash.
* The equations of an exported function can call a private function. Without
  optimisation, its interface has only the family of the private function and not
  the function itself. The stamp of such a function also holds the hash of the
  whole interface.
* The compiler defines a wired-in name, and no interface declares it. Its stamp
  always matches. The version of the interface file covers a change.
* A boot file gives no stamp. With --make a later check would read the boot file,
  and with -c it would read the interface of the module itself.
* Stamps and checks use the interface that this session has loaded. Only if a
  module is not loaded do they read its file. GHCi writes no interface for an
  interpreted module, and an older file can be next to it.
-}

-- | What a client took from a definition.
data DefinitionUse
  = DeclarationUse  -- ^ What its interface declares: its type, its certificates,
                    --   its constructors or the right-hand side of a synonym.
  | BodyUse         -- ^ Also its equations, and those of every function that
                    --   they reach.
  deriving (Eq, Ord, Enum)

-- | A definition and its fingerprint at the time of the use.
data DefinitionStamp = DefinitionStamp !Name !StampedPart !Fingerprint

-- | The stamps of one module. See Note [Definition stamps].
data DefinitionStamps = DefinitionStamps
  { dss_stamps :: Array Int DefinitionStamp           -- in a stable order, without duplicates
  , dss_uses   :: [((Name, DefinitionUse), [Int])]    -- the positions of the stamps of each use
  , dss_index  :: Map.Map (Name, DefinitionUse) [Int] -- 'dss_uses', to find one use
  }

mkDefinitionStamps :: [DefinitionStamp] -> [((Name, DefinitionUse), [Int])] -> DefinitionStamps
mkDefinitionStamps stamps uses =
    DefinitionStamps (listArray (0, length stamps - 1) stamps) uses (Map.fromList uses)

-- | No stamps.
noDefinitionStamps :: DefinitionStamps
noDefinitionStamps = mkDefinitionStamps [] []

-- | What the fingerprint of a stamp covers.
data StampedPart
  = StampedWiredIn      -- ^ Nothing. The compiler defines the name.
  | StampedDeclaration  -- ^ The declaration in the interface.
  | StampedBody         -- ^ The declaration and the body in the interface.
  | StampedInterface    -- ^ The whole interface of the module.
  deriving (Eq, Ord, Enum)

-- | The definitions that the stamps describe. This includes the definitions that
-- the body of a stamped function reaches.
stampedNames :: DefinitionStamps -> [Name]
stampedNames stamps = [name | DefinitionStamp name _ _ <- elems (dss_stamps stamps)]

-- | The uses that the module stamped. Another module can give them to
-- 'stampDefinitions' to stamp the same definitions.
stampedUses :: DefinitionStamps -> [(Name, DefinitionUse)]
stampedUses = map fst . dss_uses

-- | The result of 'stampDefinitions'.
data StampedDefinitions = StampedDefinitions
  { sd_stamps :: DefinitionStamps
  , sd_own    :: [Name]
    -- ^ Definitions of the module itself. They have no stamp. The interface that
    --   stores the stamps declares them, so both change together.
  }

-- | Stamp the definitions that the stored proofs of a module use. Make one call
-- for all proofs, so that the interface stores each definition once.
--
-- The 'TypeEnv' describes the module that GHC compiles now. GHC can remove the
-- equations of a function after the simplifier, so give the current one.
--
-- * Each name of a declaration in an interface is valid: a function, datatype,
--   constructor, synonym, family, class, method, field, pattern synonym, or the
--   axiom of a family instance. The family `T:f` or `U:f` of a checked type
--   stands for the function `f`. No stamp notices an instance that is added.
-- * 'BodyUse' covers the declaration too. The equations are those of `T:f`, or
--   those of `U:f` if `f` calls a function without a table. It gives a stamp for each imported
--   function that the equations reach, so the result can contain names that are
--   not in the argument. A closed call that runs compiled code is not covered.
-- * A name with both uses has two entries. The check of its 'DeclarationUse' does
--   not look at its body.
-- * 'Left' gives the first name that no interface declares, that only a boot file
--   declares, or that has no equations for a 'BodyUse'. Do not store the proof
--   then. Do not try the name again as a 'DeclarationUse': equations can appear
--   later while the ABI hash of the module stays the same.
stampDefinitions :: HscEnv -> Module -> TypeEnv -> [(Name, DefinitionUse)]
                 -> IO (Either Name StampedDefinitions)
stampDefinitions hsc_env this_mod type_env uses = go emptyModuleEnv [] [] uses
  where
    go _ found own [] = pure (Right (StampedDefinitions (pool (reverse found)) (reverse own)))
    go ifaces found own (use@(listed, mode) : rest) = do
      name <- functionName hsc_env listed
      covered <- case mode of
        DeclarationUse -> pure (Just [(name, Nothing)])
        BodyUse        -> bodies name
      case covered of
        Nothing -> pure (Left listed)
        Just ds -> do
          let (here, imported) = partition (is_own . fst) ds
          (ifaces', stamps) <- mapAccumLM (stampDefinition hsc_env) ifaces imported
          case sequence stamps of
            Nothing -> pure (Left listed)
            Just ss
              | is_own name, DeclarationUse <- mode -> go ifaces' found (name : own) rest
              | otherwise -> go ifaces' (((name, snd use), ss) : found) (map fst here ++ own) rest

    is_own name = nameModule_maybe name == Just this_mod

    -- Store each stamp once. The hash of the interface covers the result, so its
    -- order must not depend on the order of the argument.
    pool found = mkDefinitionStamps stamps [(use, map position ss) | (use, ss) <- sortBy use_order (nubOrdOn fst found)]
      where
        use_order ((n, u), _) ((m, v), _) = stableNameCmp n m <> compare u v
        order (DefinitionStamp n p _) (DefinitionStamp m q _) = stableNameCmp n m <> compare p q
        key (DefinitionStamp n p _) = (n, p)
        stamps    = sortBy order (nubOrdOn key (concatMap snd found))
        positions = Map.fromList (zip (map key stamps) [0 ..])
        position  = fromMaybe (panic "stampDefinitions") . (`Map.lookup` positions) . key

    sibling name occ = lookupNameCache (hsc_NC hsc_env) (nameModule name) occ

    -- The definitions that the equations of a function reach, each with the
    -- family that holds its equations.
    bodies name
      | not (isExternalName name) = pure Nothing
      | otherwise = do
          let occ = nameOccName name
          tables <- mapM (equations name) [mkSourceTableOcc occ, mkTcOcc ("U:" ++ occNameString occ)]
          case catMaybes tables of
            tc : _ -> Just . concat <$> mapM definition (reachedFamilies (followsTable hsc_env) [tc])
            []     -> pure Nothing

    equations name occ = do
      family <- sibling name occ
      table <- if nameModule name == this_mod
        then pure (lookupTypeEnv type_env family)
        else lookupGlobal_maybe hsc_env family >>= \case
          Succeeded thing -> pure (Just thing)
          Failed _        -> pure Nothing
      pure $ case table of
        Just (ATyCon tc) | isJust (closedFamilyTyConCoAxiom_maybe tc) -> Just tc
        _ -> Nothing

    -- The hash of a function covers the companions of its table, because all of
    -- them are in one module.
    definition :: TyCon -> IO [(Name, Maybe Name)]
    definition tc
      | Just occ <- functionOcc_maybe (nameOccName name) = (\fun -> [(fun, Just name)]) <$> sibling name occ
      | isJust (functionTable_maybe (nameOccName name)) || "$" `isPrefixOf` occNameString (nameOccName name) = pure []
      | otherwise = pure [(name, Just name)]
      where name = tyConName tc

-- | The name whose declaration a client means: `f` for the family `T:f` or `U:f`.
functionName :: HscEnv -> Name -> IO Name
functionName hsc_env name
  | isExternalName name, Just occ <- functionOcc_maybe (nameOccName name)
  = lookupNameCache (hsc_NC hsc_env) (nameModule name) occ
  | otherwise = pure name

-- | The function of a family `T:f` or `U:f`. A companion such as `T:#guard:f` has
-- no function of its own.
functionOcc_maybe :: OccName -> Maybe OccName
functionOcc_maybe occ = do
    _ <- functionTable_maybe occ
    function <- sourceTableTermOcc occ <|> uninterpretedTermOcc occ
    case occNameString function of
      '#' : rest | ':' `elem` rest -> Nothing
      _                            -> Just function

-- | Stamp one definition of another module. A use of the body also gives the
-- family that holds the equations. Return 'Nothing' if no interface declares the
-- definition.
stampDefinition :: HscEnv -> Interfaces -> (Name, Maybe Name) -> IO (Interfaces, Maybe DefinitionStamp)
stampDefinition hsc_env ifaces (name, table) = do
    (ifaces', mb_iface) <- if isWiredInName name then pure (ifaces, Nothing) else currentInterface hsc_env ifaces name
    let undeclared n = case mb_iface of
          Just iface -> isNothing (mi_hash_fn iface (nameOccName n))
          Nothing    -> False
        part = case table of
          _ | isWiredInName name -> StampedWiredIn
          Nothing                -> StampedDeclaration
          Just family | other_unit && undeclared family || undeclared name -> StampedInterface
                      | otherwise                     -> StampedBody
    (ifaces'', hash) <- currentFingerprint hsc_env ifaces' part name
    pure (ifaces'', DefinitionStamp name part <$> hash)
  where
    other_unit = moduleUnitId (nameModule name) `Set.notMember` hsc_all_home_unit_ids hsc_env

-- | A stamp that does not match.
data DefinitionChange = DefinitionChange
  { dc_changed :: Name  -- ^ The definition. For a 'BodyUse', it can be a function
                        --   that the listed one reaches.
  , dc_reason  :: ChangeReason }

-- | Why a check fails.
data ChangeReason
  = DefinitionMissing   -- ^ No interface declares the name now.
  | DefinitionChanged   -- ^ The fingerprint is another one.
  | DefinitionUnstamped -- ^ The module did not stamp this use.
  deriving Eq

-- | Check some uses against the stamps of the module that made them. Return the
-- first use that fails, with the reason. This does not check the other stamps.
--
-- The stamps of a module do not contain a 'DeclarationUse' of its own names. Such
-- a use fails with 'DefinitionUnstamped', like each use that has no stamp. A
-- 'DeclarationUse' of a name that has only a stamp for its 'BodyUse' checks that.
--
-- This can run while GHC reads the interface that stores the stamps. It adds
-- nothing to the external package table. It also works with an empty home package
-- table (-c).
changedDefinition :: HscEnv -> DefinitionStamps -> [(Name, DefinitionUse)]
                  -> IO (Maybe (Name, DefinitionChange))
changedDefinition hsc_env stamps = go emptyModuleEnv
  where
    go _ [] = pure Nothing
    go ifaces ((listed, mode) : rest) = do
      name <- functionName hsc_env listed
      let entry m = Map.lookup (name, m) (dss_index stamps)
      case entry mode <|> entry BodyUse of
        Nothing -> pure (Just (listed, DefinitionChange name DefinitionUnstamped))
        Just positions -> firstChange hsc_env ifaces [dss_stamps stamps ! i | i <- positions] >>= \case
          (_, Just change) -> pure (Just (listed, change))
          (ifaces', Nothing) -> go ifaces' rest

-- | The first of all stamps of a module that does not match.
changedStamp :: HscEnv -> DefinitionStamps -> IO (Maybe DefinitionChange)
changedStamp hsc_env = fmap snd . firstChange hsc_env emptyModuleEnv . elems . dss_stamps

firstChange :: HscEnv -> Interfaces -> [DefinitionStamp] -> IO (Interfaces, Maybe DefinitionChange)
firstChange _ ifaces [] = pure (ifaces, Nothing)
firstChange hsc_env ifaces (DefinitionStamp name part old : stamps) = do
    (ifaces', new) <- currentFingerprint hsc_env ifaces part name
    case new of
      Just hash | hash == old -> firstChange hsc_env ifaces' stamps
                | otherwise   -> pure (ifaces', Just (DefinitionChange name DefinitionChanged))
      Nothing                 -> pure (ifaces', Just (DefinitionChange name DefinitionMissing))

-- | The stamps that an interface stores.
definitionStamps :: HscEnv -> ModIface_ phase -> IO DefinitionStamps
definitionStamps hsc_env iface =
    fromMaybe noDefinitionStamps <$> readFieldWith definitionStampsField (getWithUserData (hsc_NC hsc_env)) (mi_ext_fields iface)

-- | The stamps that another module stores. 'Nothing' if it has no interface.
loadDefinitionStamps :: HscEnv -> Module -> IO (Maybe DefinitionStamps)
loadDefinitionStamps hsc_env mod = moduleInterface hsc_env mod >>= traverse (definitionStamps hsc_env)

-- | Add the field with the stamps to an interface.
writeDefinitionStamps :: DefinitionStamps -> ExtensibleFields -> IO ExtensibleFields
writeDefinitionStamps stamps fields
  | null (dss_uses stamps) = pure fields
  | otherwise =
    writeFieldWith definitionStampsField (\bh -> putWithUserData QuietBinIFace NormalCompression bh stamps) fields

-- | The interfaces that one check already looked up.
type Interfaces = ModuleEnv (Maybe ModIface)

-- | The fingerprint of a definition now.
currentFingerprint :: HscEnv -> Interfaces -> StampedPart -> Name -> IO (Interfaces, Maybe Fingerprint)
currentFingerprint _ ifaces StampedWiredIn _ = pure (ifaces, Just fingerprint0)
currentFingerprint hsc_env ifaces part name  = fmap (>>= fingerprint) <$> currentInterface hsc_env ifaces name
  where
    fingerprint iface
      | StampedInterface <- part   = Just (mi_iface_hash iface)
      | StampedDeclaration <- part = ordinaryFingerprint iface (nameOccName name)
      | otherwise                  = snd <$> mi_hash_fn iface (nameOccName name)

-- | The interface that declares a name now.
currentInterface :: HscEnv -> Interfaces -> Name -> IO (Interfaces, Maybe ModIface)
currentInterface hsc_env ifaces name
  | not (isExternalName name) = pure (ifaces, Nothing)
  | Just known <- lookupModuleEnv ifaces mod = pure (ifaces, known)
  | otherwise = do
      found <- moduleInterface hsc_env mod
      pure (extendModuleEnv ifaces mod found, found)
  where
    mod = nameModule name

moduleInterface :: HscEnv -> Module -> IO (Maybe ModIface)
moduleInterface hsc_env mod = do
    loaded <- lookupIfaceByModuleHsc hsc_env mod
    found <- case loaded of
      Just iface -> pure (Just iface)
      Nothing -> findAndReadIfaceRaw hsc_env (text "stamped definition")
                   (fst (getModuleInstantiation mod)) mod NotBoot >>= \case
        Succeeded (iface, _) -> pure (Just iface)
        Failed _             -> pure Nothing
    pure $ case found of
      Just iface | IsBoot <- mi_boot iface -> Nothing
      _ -> found

instance Outputable DefinitionStamps where
  ppr stamps = vcat [ ppr name <+> part <+> ppr hash | DefinitionStamp name p hash <- elems (dss_stamps stamps)
                                                    , let part = text (show_part p) ]
    where
      show_part StampedWiredIn     = "wired in"
      show_part StampedDeclaration = "declaration"
      show_part StampedBody        = "body"
      show_part StampedInterface   = "interface"

instance Binary StampedPart where
  put_ bh = putByte bh . fromIntegral . fromEnum
  get bh = toEnum . fromIntegral <$> getByte bh

instance Binary DefinitionUse where
  put_ bh = putByte bh . fromIntegral . fromEnum
  get bh = toEnum . fromIntegral <$> getByte bh

instance Binary DefinitionStamp where
  put_ bh (DefinitionStamp name part hash) = put_ bh name >> put_ bh part >> put_ bh hash
  get bh = DefinitionStamp <$> get bh <*> get bh <*> get bh

instance Binary DefinitionStamps where
  put_ bh stamps = put_ bh (elems (dss_stamps stamps)) >> put_ bh (dss_uses stamps)
  get bh = mkDefinitionStamps <$> get bh <*> get bh

instance NFData DefinitionStamps where
  rnf stamps =
    rnf [ rnf name `seq` part `seq` hash `seq` () | DefinitionStamp name part hash <- elems (dss_stamps stamps) ] `seq`
    rnf [ rnf name `seq` mode `seq` rnf positions | ((name, mode), positions) <- dss_uses stamps ]
