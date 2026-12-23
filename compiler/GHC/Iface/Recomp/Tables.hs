-- | Hashes of the families that hold the equations of functions.
-- See Note [Fresh hashes of function tables].
module GHC.Iface.Recomp.Tables
  ( functionTable_maybe, reachedFamilies, followsTable, canChange, freshTableHash
  ) where

import GHC.Prelude

import GHC.Core.Coercion.Axiom
  ( coAxBranchCoVars, coAxBranchLHS, coAxBranchRHS, coAxBranchTyVars, coAxiomBranches, fromBranches )
import GHC.Core.Rules.Trust (bootRuleUnit)
import GHC.Core.TyCon
  ( FamTyConFlav(ClosedTypeFamilyTyCon), TyCon, closedFamilyTyConCoAxiom_maybe, famTyConFlav_maybe, tyConKind, tyConName )
import GHC.Core.TyCo.FVs (tyConsOfTypes)
import GHC.Driver.Env (HscEnv, hsc_NC, hsc_all_home_unit_ids, hsc_units)
import GHC.Iface.Env (lookupNameCache)
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Tc.Utils.Env (lookupGlobal_maybe)
import GHC.Types.Name (Name, OccName, isTcOcc, isWiredInName, mkTcOcc, nameModule, nameModule_maybe, nameOccName, occNameFS, occNameString, stableNameCmp)
import GHC.Types.TyThing (TyThing(ATyCon))
import GHC.Types.Unique.Set (addOneToUniqSet, elementOfUniqSet, emptyUniqSet, nonDetEltsUniqSet)
import GHC.Types.Var (varType)
import GHC.Unit.Types (moduleUnitId)
import GHC.Data.FastString (fastStringToShortByteString)
import GHC.Data.Maybe (MaybeErr(..))
import GHC.Utils.Fingerprint (Fingerprint)

import qualified Data.ByteString.Short as SBS
import Data.List (sortBy, stripPrefix)
import Data.Maybe (fromMaybe, maybeToList)
import qualified Data.Set as Set

{- Note [Fresh hashes of function tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under DependentTypes, the family T:f holds the equations of the function f. The
equations can call the tables of other modules. Suppose

  module A   big []  = True; ...
  module B   viaBig xs = big xs              -- T:viaBig xs = A.T:big xs
  module M   data Box = Box (pick (viaBig '[True]))
  module Z   use (Box x) = x `seq` ()

The optimiser reduces the type of x in Z, so the code of Z depends on the body of
big. Z knows only Box. A change of big must therefore change the hash of Box. But
B does not depend on the body of big. If GHC does not compile B again, the hash
of T:viaBig in the interface of B describes the old body.

So the invariant is: each hash that an interface stores is up to date as long as
the usages of its module are unchanged. Three rules give it.

1. The equations of a function write the table of another module as a name, not
   as a hash. No change of the other table can make such a hash out of date. A
   function names its own table in its details. This mention follows the same
   rule: it adds nothing for the tables that the equations reach.
2. Each other mention of a table writes a fresh hash: the hash of all families
   that its equations reach, where each part comes from the interface of the
   module that defines it. This holds for a type, a field, a coercion in an
   unfolding and a mention of a table of this module that calls another module.
3. A module that mentions a table in this way has each reached table as a usage
   ('tablesInTypes' in GHC.Iface.Make). A type that comes from an import needs
   no usage: the hash of the imported declaration contains the fresh hash.

The walk follows the type constructors in memory. It follows each closed family,
also a companion such as `$case:f`, so it does not depend on how the compiler
names them. It stops at the boot libraries, which do not change. It does not stop
at other units: a package that GHC builds in place keeps its unit ID.

Only a family `T:f` or `U:f` holds the body of a function. The families of a
`case` or a lambda that the user wrote in a type are ordinary declarations.
-}

{- Note [Ordinary fingerprints]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under DependentTypes, the fingerprint of a function covers its body: its
equations and its body for evaluation in types. Suppose

  module A   big []  = True; ...
  module B   viaBig xs = big xs

B only calls big. An edit of the body of big must not compile B again. So each
declaration has two fingerprints:

* The full fingerprint covers everything. A module that uses a body records it.
* The ordinary fingerprint leaves out the body. 'addAbiHashes' computes it. An
  interface stores it ('mi_abi_ordinary_hashes') only if it is not the full one.

What the ordinary fingerprint covers
------------------------------------
Everything that an importer can see without the body: type, fixity, rules,
strictness, unfolding, totality verdict and certificate, and also

* the kind of the table, whether it has equations, and whether its body is
  withheld. The certifier of a caller asks for these;
* whether 'isStructuralSourceTable' holds for the table. The certifier gives
  equations to a Boolean guard only if the predicate has such a table, and it
  ignores the rules of such a function. This is the only fact that it reads from
  the equations of an imported callee without recording the callee. 'mkIface_'
  stores the result of the function itself ('structuralTablesField');
* for a dictionary, the ordinary fingerprints of its method workers.

A table in a type counts with its equations, as in the full fingerprint. A client
can reduce the type. See Note [Fresh hashes of function tables].

Each hash writes a definition of another module with its ordinary fingerprint,
also the full hash. A module that calls only does not see a new full fingerprint,
so a full fingerprint in its hashes would become out of date. A module that uses a
body records each function whose body it reads, so it needs no more than that.

Which modules record ordinary fingerprints
------------------------------------------
'mkRecompUsageInfo' decides for the whole module. A module records ordinary
fingerprints only if all of this holds:

* it uses no body of a function that can change: no name in 'proofBodyNames'. This
  includes the tables that its types reach;
* its source names no table of such a function;
* it has no plugins. GHC does not know what they read.

Otherwise it records full fingerprints for all its uses.

The optimiser and Tidy run later. The driver then publishes tables from the final
Core, and the type checker can read bodies there ('sameAfterTables' in
GHC.Tc.Gen.SourceClosure). If it does, the driver computes the usages again
('lateRecompUsageInfo'). All other readers after the desugarer take only the facts
above, or they reduce a type, and the hash of the type covers its tables.

An importer can also make a table for a function of another module
(GHC.Tc.Gen.ImportedTable). That certifier copies no equations and compares no
rows, so it needs only the facts above. The unfolding that it reads names its
callees, so the fingerprint of the function covers their ordinary fingerprints.
-}

-- | The family of a function, from the name of the family or of its axiom.
functionTable_maybe :: OccName -> Maybe OccName
functionTable_maybe occ
  -- Each name that enters a hash comes here, so do not build a string first.
  | not (isTcOcc occ) || SBS.length spelling < 3 || SBS.index spelling 1 /= 58 {- ':' -} = Nothing
  | otherwise = case occNameString occ of
      'T' : ':' : _ -> Just occ
      'U' : ':' : _ -> Just occ
      'D' : ':' : axiom@(_ : ':' : _) -> functionTable_maybe (mkTcOcc axiom)
      'D' : ':' : axiom | Just family <- stripPrefix "early:" axiom -> functionTable_maybe (mkTcOcc family)
      _ -> Nothing
  where spelling = fastStringToShortByteString (occNameFS occ)

-- | The closed families that the equations of some families reach, with the
-- families themselves. The predicate tells which families to follow.
reachedFamilies :: (TyCon -> Bool) -> [TyCon] -> [TyCon]
reachedFamilies follow = go emptyUniqSet []
  where
    go _ found [] = found
    go seen found (tc : tcs)
      | tc `elementOfUniqSet` seen = go seen found tcs
      | otherwise = go (addOneToUniqSet seen tc) (tc : found) (if follow tc then callees tc ++ tcs else tcs)
    callees tc = filter isClosedFamily $ nonDetEltsUniqSet $ tyConsOfTypes $
      tyConKind tc :
      [ ty | axiom <- maybeToList (closedFamilyTyConCoAxiom_maybe tc)
           , branch <- fromBranches (coAxiomBranches axiom)
           , ty <- coAxBranchRHS branch : coAxBranchLHS branch
                   ++ map varType (coAxBranchTyVars branch) ++ map varType (coAxBranchCoVars branch) ]
      -- The order does not matter: the callers sort the names.
    isClosedFamily tc = case famTyConFlav_maybe tc of
      Just ClosedTypeFamilyTyCon{} -> True
      _                            -> False

-- | Does the walk follow the equations of this family? Not in a boot library
-- that is already built.
followsTable :: HscEnv -> TyCon -> Bool
followsTable hsc_env = canChange hsc_env . tyConName

-- | Can the definition of this name change while its unit ID stays the same? A
-- boot library that is already built does not change.
canChange :: HscEnv -> Name -> Bool
canChange hsc_env name = case nameModule_maybe name of
    Just mod -> let uid = moduleUnitId mod
                in uid `Set.member` hsc_all_home_unit_ids hsc_env || not (bootRuleUnit (hsc_units hsc_env) uid)
    Nothing  -> False

-- | The fresh hash of a table of another module. The argument gives the hash of
-- one name from the interface of the module that defines it. If GHC cannot load
-- the family, then no code used equations of it, and that hash is enough.
freshTableHash :: HscEnv -> (Name -> IO Fingerprint) -> Name -> IO Fingerprint
freshTableHash hsc_env stored name = do
    family <- lookupNameCache (hsc_NC hsc_env) (nameModule name)
                              (fromMaybe (nameOccName name) (functionTable_maybe (nameOccName name)))
    lookupGlobal_maybe hsc_env family >>= \case
      Succeeded (ATyCon tc) -> do
        let names = sortBy stableNameCmp $ filter (not . isWiredInName) $ map tyConName $
                    reachedFamilies (followsTable hsc_env) [tc]
        hashes <- mapM stored names
        pure (computeFingerprint putNameLiterally (zip names hashes))
      _ -> stored name
