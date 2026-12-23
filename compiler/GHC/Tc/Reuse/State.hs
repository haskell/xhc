-- | The state of one module for -freuse-definitions.
module GHC.Tc.Reuse.State
  ( ReuseState, newReuseState
  , addGroupEvidence, takeGroupEvidence
  , recordLocalBodies, takeLocalBodies
  , SourceHashes(..), DefinitionSource(..), setSourceHashes, sourceHashes
  , isReusableSource, isCheckedAlone, isStorableCheck, CoreForm(..), addCoreForm, coreForms
  , StoredDefinition(..), StoredUses(..), setStoredDefinitions, storedDefinition, setReused, reusedDefinitions
  , addTopIds, topIds, topIdsClosed
  , setNewDefinitions, newDefinitions
  , rs_thing_hashes
  , SourceUses(..), CheckedDefinition(..), addCheckedDefinition, checkedDefinitions, whyCheckNotStored
  , setFamInstModules, countedFamInsts
  ) where

import GHC.Prelude

import GHC.Core.Coercion.Axiom (coAxiomName)
import GHC.Core.FamInstEnv
import GHC.Data.Bag (Bag, emptyBag, unionBags)
import GHC.Driver.Backend (backendWritesFiles)
import GHC.Driver.DynFlags
import GHC.Hs.Expr (SourceFacts)
import GHC.Iface.Syntax (IfaceExpr)
import qualified GHC.LanguageExtensions as LangExt
import GHC.Platform.Ways (Way(WayProf), hasWay)
import GHC.Tc.Types.Evidence (EvBind)
import GHC.Types.Id (Id, idName)
import GHC.Types.Name (Name, OccName, SourceProofRule, isExternalName, nameIsLocalOrFrom, nameModule_maybe, nameOccName, occNameString)
import GHC.Types.Name.Env (NameEnv, delFromNameEnv, elemNameEnv, emptyNameEnv, isEmptyNameEnv, extendNameEnv, extendNameEnvList, lookupNameEnv, mkNameEnv, nonDetNameEnvElts)
import GHC.Types.Name.Reader (GlobalRdrElt)
import GHC.Types.Name.Set (NameSet, emptyNameSet, extendNameSetList, nameSetElemsStable)
import GHC.Types.SourceFile (HscSource(..))
import GHC.Types.TyThing (TyThing)
import GHC.Types.Unique.FM (sizeUFM)
import GHC.Unit.Module (Module, ModuleSet, elemModuleSet, emptyModuleSet, mkModuleSet)
import GHC.Unit.Types (isInteractiveModule)
import GHC.Utils.Fingerprint (Fingerprint)

import Data.IORef
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set

{- Note [Family instances that count for a reused definition]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The external package state has the family instances of all interfaces that GHC
loaded in this session. With -freuse-definitions, GHC also loads the interfaces that
the last compilation needed. If a definition has changed, one of them can be a module
that is not below this one any more. An instance of that module could reduce a type,
and GHC would accept a program that a new build refuses.

So with the flag, only an instance of a module in 'imp_finsts' counts. This list is
transitive. 'countedFamInsts' keeps the result. GHC only adds to the external package
state, so the number of its instances tells if the result is still valid.

Rules have a similar restriction, also without the flag. See
Note [Rules that count for a module] in GHC.Iface.RuleScope.
-}

-- | The state of one module. A module where GHC can never reuse a definition has none.
data ReuseState = ReuseState
  { rs_fam_modules :: !(IORef ModuleSet)            -- ^ The modules of 'imp_finsts'.
  , rs_fam_insts   :: !(IORef (Int, FamInstEnv))
    -- ^ The external instances that count, with the number of all external instances.
  , rs_evidence    :: !(IORef (Bag EvBind))
    -- ^ The evidence of the groups that GHC solved, until 'tcTopBinds' takes it.
  , rs_source      :: !(IORef (Maybe SourceHashes))
    -- ^ The hashes of the renamed source, after the renamer.
  , rs_local_bodies :: !(IORef NameSet)
    -- ^ The functions of this module whose body GHC read, for -ddump-reused-definitions.
    -- 'scs_read_bodies' has only imported functions.
  , rs_stored      :: !(IORef (NameEnv StoredDefinition))
    -- ^ The results of the last compilation for functions with the same source.
  , rs_reused      :: !(IORef (NameEnv StoredDefinition))
    -- ^ The ones that GHC reuses. With -dcheck-reused-definitions, it checks these
    -- functions again and compares the results.
  , rs_new         :: !(IORef [StoredDefinition])
    -- ^ The results of this compilation that GHC can store.
  , rs_top_ids     :: !(IORef (Bool, NameEnv Id))
    -- ^ The functions of the module that GHC checked or reused. In an early round, the
    -- type environment does not have them yet. The flag records whether all
    -- inferred types were closed when their groups finished.
  , rs_thing_hashes :: !(IORef (NameEnv (TyThing, Fingerprint)))
    -- ^ The hash of each entry of the type environment that 'visibleState' hashed last.
  , rs_core_forms  :: !(IORef (NameEnv [Either String CoreForm]))
    -- ^ The different stored forms of the Core of each function, or why it has none.
    -- See Note [Core in the form that GHC stores] in GHC.HsToCore.Reuse.
  , rs_checked     :: !(IORef [CheckedDefinition])
    -- ^ The definitions that GHC checked alone, the last one first.
  }

-- | Make the state, if the flags and the kind of the module allow a reuse. The
-- second argument tells if there are plugins: GHC does not know what they read.
newReuseState :: DynFlags -> Bool -> HscSource -> Module -> IO (Maybe ReuseState)
newReuseState dflags has_plugins hsc_src this_mod
  | not (gopt Opt_ReuseDefinitions dflags) = pure Nothing
  | allowed   = Just <$> (ReuseState <$> newIORef emptyModuleSet <*> newIORef (-1, emptyFamInstEnv) <*> newIORef emptyBag <*> newIORef Nothing <*> newIORef emptyNameSet <*> newIORef emptyNameEnv <*> newIORef emptyNameEnv <*> newIORef [] <*> newIORef (True, emptyNameEnv) <*> newIORef emptyNameEnv <*> newIORef emptyNameEnv <*> newIORef [])
  | otherwise = pure Nothing
  where
    allowed = hsc_src == HsSrcFile
      && not (isInteractiveModule this_mod)
      && not has_plugins
      && not (any (`xopt` dflags) [LangExt.TemplateHaskell, LangExt.TemplateHaskellQuotes, LangExt.QuasiQuotes])
      && not (ways dflags `hasWay` WayProf) && debugLevel dflags == 0
      && backendWritesFiles (backend dflags)
      && not (any (`gopt` dflags)
               [ Opt_Hpc, Opt_WriteHie, Opt_InsertBreakpoints
               , Opt_DeferTypeErrors, Opt_DeferTypedHoles, Opt_DeferOutOfScopeVariables ])

-- | Keep the evidence of a group. See Note [Solving the constraints of a group with
-- the group] in GHC.Tc.Gen.Bind.
addGroupEvidence :: ReuseState -> Bag EvBind -> IO ()
addGroupEvidence st evs = modifyIORef' (rs_evidence st) (`unionBags` evs)

-- | Take the evidence that was kept since the last call.
takeGroupEvidence :: Maybe ReuseState -> IO (Bag EvBind)
takeGroupEvidence Nothing   = pure emptyBag
takeGroupEvidence (Just st) = do
  evs <- readIORef (rs_evidence st)
  writeIORef (rs_evidence st) emptyBag
  pure evs

{- Note [When GHC can reuse a definition]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The result of a check depends on the source of the definition and on everything that
the check reads. The check reads the local type environment in many places, so a list
of what it read can miss something. A wrong reuse can be a false proof. So GHC does
not record what a check read. It reuses the result of a function only if all of this
is the same as in the last compilation:

1. Everything outside the module. The recompilation check of the old interface
   answers this: it must accept the interface, apart from the hash of the source.
2. Everything in the module that is not a function with a complete signature: the
   imports and exports, types, classes, instances, rules, families, and so on
   ('sh_rest').
3. The function and all functions that it reaches ('ds_hash'). The renamer tells
   which names a definition mentions. The check can use the other declarations of the
   module without a name, for example an instance. So each function also reaches the
   functions that those declarations mention.

A name that GHC does not know costs a reuse and not a proof: if a function, or
something that it reaches, mentions a name of the module that no declaration binds,
then it has no hash. The table `T:f` or `U:f` stands for the function `f`.
Before storage, 'untrackedUses' in GHC.Tc.Reuse.Group checks the uses that
the type checker recorded and the free names of the Core. If either shows a
local function outside the source hash, omit the definition and its callers.
The source check must also cover changes that introduce a new use.

4. What the check sees of the module ('cd_visible'). GHC checks the functions of a
   module in rounds, and between the rounds it adds tables and certified instance
   methods. Another function decides the round of a function if it uses it, see
   Note [Ordering local source tables] in GHC.Rename.Module. So a function that uses f
   can change which tables and methods the check of f sees, and f does not reach it.

5. If the Core of the function contains a position of the source, for example in the
   message of a failed match: the layout of the function ('ds_layout'). The other
   hashes have no positions, so GHC can reuse a function that moved.

By 3, two functions that call each other are always checked together. This matters for
the totality check: if one of them changes, the verdict of the other one can change.

After a change of a local type, GHC checks the whole module again. After a change of a
function, it checks the functions again that reach it. This is more than necessary.

In a module above the edited one, GHC often reuses nothing. A proof records the full
interface hash of each home module that its check asked ('UsageHomeModuleInterface').
This hash covers the hash of the source, so condition 1 fails after each edit there. See
Note [Installed proof dependencies] in GHC.Iface.Make.
-}

-- | The hashes of the renamed source of a module.
-- See Note [When GHC can reuse a definition].
data SourceHashes = SourceHashes
  { sh_rest        :: !(Maybe Fingerprint)
    -- ^ Everything that is not in 'sh_definitions'. 'Nothing' if it contains syntax
    -- that has no hash.
  , sh_definitions :: ![DefinitionSource]   -- ^ In source order.
  }

-- | The source of one function with a complete signature.
data DefinitionSource = DefinitionSource
  { ds_name    :: !Name
  , ds_hash    :: !(Maybe Fingerprint)
    -- ^ The function and all that it reaches. 'Nothing' if one of them has no hash.
  , ds_reaches :: !(Set.Set OccName)   -- ^ The functions that it reaches, also itself.
  , ds_layout  :: Maybe Fingerprint
    -- ^ The function with all its positions. Lazy: few functions need it.
  }

setSourceHashes :: ReuseState -> SourceHashes -> IO ()
setSourceHashes st = writeIORef (rs_source st) . Just

sourceHashes :: ReuseState -> IO (Maybe SourceHashes)
sourceHashes st = readIORef (rs_source st)

-- | What the check of one definition used, from 'SourceCheckState' and 'TcGblEnv'.
-- See Note [Checking a definition alone] in GHC.Tc.Reuse.Group.
data SourceUses = SourceUses
  { so_tables, so_evaluated, so_bodies, so_type_heads :: !NameSet
  , so_local_bodies :: !NameSet   -- ^ Functions of this module whose body it read.
  , so_rule_modules :: ![Module]
  , so_asked_rules  :: !Bool             -- ^ It asked which rules count.
  , so_rule_types   :: !(NameEnv NameSet)          -- ^ 'GHC.Tc.Types.sourceRuleTypes'
  , so_proofs       :: !(NameEnv [SourceProofRule]) -- ^ 'GHC.Tc.Types.sourceProofDefinitions'
  , so_proof_uses   :: ![(Name, [SourceProofRule])]
    -- ^ 'GHC.Tc.Types.sourceProofOccurrences' without the position.
  , so_imports      :: ![GlobalRdrElt]   -- ^ The imported names that it used.
  , so_keep         :: !NameSet          -- ^ The names that GHC must keep for it.
  , so_close_co     :: !Bool             -- ^ 'tcg_has_close_co'.
  , so_unclassified :: ![String]   -- ^ What it changed that GHC cannot store.
  }

-- | A definition that GHC checked alone.
data CheckedDefinition = CheckedDefinition
  { cd_name     :: !Name
  , cd_visible  :: !(Maybe Fingerprint)
    -- ^ What the check saw of the module, see 'GHC.Tc.Reuse.Group.visibleState'.
  , cd_uses     :: !SourceUses
  , cd_evidence :: !(Bag EvBind)
  , cd_silent   :: !Bool   -- ^ The check gave no message.
  }

addCheckedDefinition :: ReuseState -> CheckedDefinition -> IO ()
addCheckedDefinition st def = modifyIORef' (rs_checked st) (def :)

-- | Why GHC cannot store the result of this check.
--
-- The check can evaluate a method of an instance of this module. The rule of
-- Note [When GHC can reuse a definition] covers that. But no test stores such a proof
-- yet, so GHC does not store it.
whyCheckNotStored :: Module -> CheckedDefinition -> Maybe String
whyCheckNotStored this_mod c
  | not (cd_silent c)                        = Just "it gave a message"
  | what : _ <- so_unclassified uses         = Just ("its check changed " ++ what)
  | not (null (so_rule_modules uses))        = Just "its check used rules of other modules"
  | any generated used                       = Just "its check evaluated an instance of this module"
  -- An environment does not have the names of its entries, so GHC must know them.
  | sizeUFM (so_rule_types uses) /= length (filter (`elemNameEnv` so_rule_types uses) (nameSetElemsStable (so_tables uses)))
                                             = Just "its check used a rule without the function"
  | not (isEmptyNameEnv (delFromNameEnv (so_proofs uses) (cd_name c)))
                                             = Just "its check recorded a proof for another definition"
  | otherwise                                = Nothing
  where
    uses = cd_uses c
    used = concatMap nameSetElemsStable [so_tables uses, so_evaluated uses, so_bodies uses, so_local_bodies uses]
    -- The names of dictionaries, methods and default methods start with a dollar sign.
    generated name = isExternalName name && nameIsLocalOrFrom this_mod name && take 1 (occNameString (nameOccName name)) == "$"

-- | The definitions that GHC checked alone, in the order of the checks.
checkedDefinitions :: ReuseState -> IO [CheckedDefinition]
checkedDefinitions st = reverse <$> readIORef (rs_checked st)

-- | The Core of a function as interface syntax, with its hash.
data CoreForm = CoreForm
  { cf_hash         :: !Fingerprint
  , cf_core         :: !IfaceExpr
  , cf_has_position :: !Bool   -- ^ It contains a position of the source.
  }

-- | The result of the check of a function. Keep the payload lazy until
-- all four keys match. See Note [Stored definitions] in GHC.Tc.Reuse.File.
data StoredDefinition = StoredDefinition
  { st_name    :: !Name
  , st_source  :: !Fingerprint   -- ^ 'ds_hash'
  , st_visible :: !Fingerprint   -- ^ 'cd_visible'
  , st_layout  :: !(Maybe Fingerprint)   -- ^ 'ds_layout', if the Core contains a position
  , st_core    :: IfaceExpr
  , st_facts   :: SourceFacts
  , st_uses    :: StoredUses
  }

-- | What the check of a function adds to the state of its module, see 'SourceUses'.
data StoredUses = StoredUses
  { su_tables, su_evaluated, su_bodies, su_type_heads, su_imports, su_keep :: ![Name]
  , su_asked_rules, su_close_co :: !Bool
  , su_rule_types :: ![(Name, [Name])]
  , su_proofs, su_proof_uses :: ![(Name, [SourceProofRule])]
  }

setStoredDefinitions :: ReuseState -> [StoredDefinition] -> IO ()
setStoredDefinitions st defs = writeIORef (rs_stored st) (mkNameEnv [ (st_name def, def) | def <- defs ])

storedDefinition :: ReuseState -> Name -> IO (Maybe StoredDefinition)
storedDefinition st name = (`lookupNameEnv` name) <$> readIORef (rs_stored st)

setNewDefinitions :: ReuseState -> [StoredDefinition] -> IO ()
setNewDefinitions st = writeIORef (rs_new st)

newDefinitions :: ReuseState -> IO [StoredDefinition]
newDefinitions st = readIORef (rs_new st)

setReused :: ReuseState -> StoredDefinition -> IO ()
setReused st def = modifyIORef' (rs_reused st) (\env -> extendNameEnv env (st_name def) def)

-- | The definitions that GHC reuses in this compilation.
reusedDefinitions :: ReuseState -> IO (NameEnv StoredDefinition)
reusedDefinitions st = readIORef (rs_reused st)

-- | Record functions of the module that GHC checked or reused.
-- See Note [Reuse and inferred siblings] in GHC.Tc.Reuse.GroupHash.
addTopIds :: Maybe ReuseState -> Bool -> [Id] -> IO ()
addTopIds Nothing   _      _   = pure ()
addTopIds (Just st) closed ids = modifyIORef' (rs_top_ids st) $ \(prior, env) ->
    let !all_closed = prior && closed
        !env' = extendNameEnvList env [ (idName v, v) | v <- ids ]
    in (all_closed, env')

-- | Were all inferred top-level types closed when their groups finished?
topIdsClosed :: ReuseState -> IO Bool
topIdsClosed st = fst <$> readIORef (rs_top_ids st)

topIds :: ReuseState -> IO [Id]
topIds st = nonDetNameEnvElts . snd <$> readIORef (rs_top_ids st)   -- the order does not matter: it becomes an environment

-- | Can the source of this definition be the same as in an earlier compilation?
--
-- See also 'isStorableCheck'.
isReusableSource :: ReuseState -> Name -> IO Bool
isReusableSource st name = maybe False usable <$> sourceHashes st
  where
    usable hashes = isJust (sh_rest hashes)
                    && any (\def -> ds_name def == name && isJust (ds_hash def)) (sh_definitions hashes)

-- | Did GHC check this function alone in this compilation?
isCheckedAlone :: ReuseState -> Name -> IO Bool
isCheckedAlone st name = any ((== name) . cd_name) <$> readIORef (rs_checked st)

-- | Can GHC store the result of the check of this definition, as far as it knows before
-- it looks at the Core?
isStorableCheck :: ReuseState -> Module -> Name -> IO Bool
isStorableCheck st this_mod name = do
    source  <- isReusableSource st name
    checked <- readIORef (rs_checked st)
    pure (source && any (\c -> cd_name c == name && isNothing (whyCheckNotStored this_mod c)) checked)

-- | Record a stored form of the Core of a function, or why it has none.
addCoreForm :: ReuseState -> Name -> Either String CoreForm -> IO ()
addCoreForm st name form = modifyIORef' (rs_core_forms st) $ \env ->
    let old = fromMaybe [] (lookupNameEnv env name)
    in if fmap cf_hash form `elem` map (fmap cf_hash) old then env else extendNameEnv env name (form : old)

coreForms :: ReuseState -> IO (NameEnv [Either String CoreForm])
coreForms st = readIORef (rs_core_forms st)

-- | Record that GHC read the body of some functions of this module.
recordLocalBodies :: Maybe ReuseState -> [Name] -> IO ()
recordLocalBodies Nothing   _     = pure ()
recordLocalBodies (Just st) names = modifyIORef' (rs_local_bodies st) (`extendNameSetList` names)

-- | Take the functions that were recorded since the last call.
takeLocalBodies :: ReuseState -> IO NameSet
takeLocalBodies st = do
  names <- readIORef (rs_local_bodies st)
  writeIORef (rs_local_bodies st) emptyNameSet
  pure names

-- | Set the modules whose family instances count.
setFamInstModules :: Maybe ReuseState -> [Module] -> IO ()
setFamInstModules Nothing   _    = pure ()
setFamInstModules (Just st) mods = do
  writeIORef (rs_fam_modules st) (mkModuleSet mods)
  writeIORef (rs_fam_insts st) (-1, emptyFamInstEnv)

-- | The external family instances that count for the module. Without the state, all.
-- See Note [Family instances that count for a reused definition].
countedFamInsts :: Maybe ReuseState -> FamInstEnv -> IO FamInstEnv
countedFamInsts Nothing   env = pure env
countedFamInsts (Just st) env = do
  (size, counted) <- readIORef (rs_fam_insts st)
  if size == famInstEnvSize env then pure counted else do
    mods <- readIORef (rs_fam_modules st)
    let counts inst = maybe True (`elemModuleSet` mods) (nameModule_maybe (famInstName inst))
        counted' = extendFamInstEnvList emptyFamInstEnv (filter counts (famInstEnvElts env))
    writeIORef (rs_fam_insts st) (famInstEnvSize env, counted')
    pure counted'

famInstName :: FamInst -> Name
famInstName = coAxiomName . famInstAxiom
