-- | Record the definitions that the stored proofs of a module use, and check them later.
-- See Note [Stored proofs].
module GHC.Iface.StoredProof (stampStoredProofs, staleStoredProof) where

import GHC.Prelude

import GHC.Core
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Rules.Trust (bootRuleUnit)
import GHC.Core.Termination (logicalCertificateFacts)
import GHC.Core.TyCon (closedFamilyTyConCoAxiom_maybe)
import GHC.Data.Maybe (MaybeErr(..))
import GHC.Driver.Env (HscEnv, hsc_NC, hsc_all_home_unit_ids, hsc_dflags, hsc_units, lookupIfaceByModuleHsc)
import GHC.Driver.Errors.Types (ghcUnknownMessage)
import GHC.Iface.DefinitionStamp
import GHC.Iface.Env (lookupNameCache)
import GHC.Iface.Make (proofBodyNames)
import GHC.Tc.Types (TcGblEnv)
import GHC.Tc.Utils.Env (lookupGlobal_maybe)
import GHC.Types.Error (mkPlainError, noHints)
import GHC.Types.Id (Id, idInfo, idName, setIdInfo)
import GHC.Types.Id.Info (logicalResultInfo, setLogicalResultInfo)
import GHC.Types.Name
  ( Name, OccName, isExternalName, isFieldOcc, isVarOcc, isWiredInName, mkSourceTableOcc, mkTcOcc, mkVarOcc, nameModule
  , nameOccName, occNameString, sourceTableTermOcc, uninterpretedTermOcc )
import GHC.Types.Name.Env
import GHC.Types.Name.Set
import GHC.Types.SourceError (initSourceErrorContext, throwOneError)
import GHC.Types.TyThing (TyThing(..))
import GHC.Types.TypeEnv (TypeEnv, extendTypeEnvList, lookupTypeEnv, typeEnvIds)
import GHC.Unit.Module (Module, moduleUnitId)
import GHC.Unit.Module.Env (ModuleSet, elemModuleSet, extendModuleSet, mkModuleSet, moduleSetElts, unitModuleSet)
import GHC.Unit.Module.ModGuts (ModGuts(..))
import GHC.Unit.Module.ModIface (ModIface, mi_module)
import GHC.Utils.Error (mkPlainErrorMsgEnvelope)
import GHC.Utils.Outputable (comma, ppr, quotes, text, ($$), (<+>), (<>))

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.List (partition)
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as Set

{- Note [Stored proofs]
~~~~~~~~~~~~~~~~~~~~~~~
An interface stores results that depend on the definitions of other modules:

* A logical certificate relies on the declarations in
  Note [Facts of a logical certificate] in GHC.Core.Termination.
* The type checker evaluates functions in types. The result can be in each type of the
  module, also in the field of a datatype or in an index:

    module B where { neg :: Bool -> Bool; neg True = False; neg False = True }
    module P where
      data Box = Box (neg True :~: False)
      viaField :: Box;                 viaField = Box Refl
      viaIndex :: IsTrue (neg False);  viaIndex = IsTrue

Suppose somebody changes neg, compiles B again with -c, and does not compile P again. A
client of P reads the types with the new equations. It must not get True :~: False from
viaField.

stampStoredProofs runs after Tidy. It stamps the definitions that these results use, see
Note [Definition stamps] in GHC.Iface.DefinitionStamp:

* A fact of a certificate is a DeclarationUse. The facts come from the Core directly after
  the desugarer, because GHC certifies that Core. They include the facts of each binding of
  this module that the proof reaches.
* The type checker records each definition that it evaluated ('proofBodyNames' in
  GHC.Iface.Make). A function with equations, in the family T:f or U:f, is a BodyUse. Each
  other name is a DeclarationUse: a constructor, a datatype, or a function without
  equations. The declaration of such a function covers the body that GHC stores for
  evaluation in types.
* Suppose this module uses g of another package, and g relies on h. If somebody replaces
  the package of h, then nothing compiles this module again for a change of g. So also
  stamp what the module of g has stamped. That list already contains the uses further down.
* The boot libraries do not change, so they get no stamps.

A refused name has one of three effects:

* A certificate that relies on it is withdrawn. This also withdraws each certificate that
  reaches the name through this module, because their facts contain it too.
* A function with equations is an error. The types of the module rely on its body.
* Any other evaluated name gets no stamp, for example if only a boot file declares it.

An ordinary closed type family has no stamp of its own. A client that reads a type with a
changed family can get a wrong equality. GHC without dependent types has the same problem.

staleStoredProof runs when GHC reads an interface file. It is not necessary for a module
that GHC compiles in this session. --make compares the stamps before that, see
checkVersions in GHC.Iface.Recomp.

* A certificate relies on a callee without user rules. If somebody adds a rule to the module
  of the callee, then the callee loses its own certificate. The certificate is part of its
  declaration, so the stamp differs, also if the interface omits the rule. A rule in a third
  module is still a gap. See Note [Installed proof dependencies] in GHC.Iface.Make.
* It compares all stamps of the module. If one differs, the module is out of date, also
  if the client does not use that proof.
* A stamp reaches one step. If f uses g of module G, and g uses h, then the stamp for g
  does not change with h. So compare the stamps of G too, and so on. An interface that
  this session has loaded needs no second check.

Known limit: a type can run the compiled code of a function of an ordinary module

  module Base1 where
  pick True  = True
  pick False = False

  module Prover where              -- DependentTypes
  q :: foreach (b :: Bool) -> pick b :~: b

The interface of Base1 does not contain the body of pick, so no hash there changes with the body.
If somebody changes pick, compiles only Base1 again with ghc -c, and then compiles a client of
Prover, GHC accepts the old q. It does not need our stamps to go wrong: the same order of commands
also accepts a changed type family instance in GHC without dependent types. GHC refuses in all
other cases. With --make, and when Prover itself is compiled again, the interface of Prover has the
hash of the object file of Base1. A replaced package is refused too. A stamp with the hash of the
object file would close the gap.
-}

-- | Stamp the definitions that the stored results of a module use. Return the type
-- environment without the certificates that GHC cannot stamp. The program is the Core
-- directly after the desugarer. See Note [Stored proofs].
stampStoredProofs :: HscEnv -> ModGuts -> TcGblEnv -> CoreProgram -> TypeEnv
                  -> IO (TypeEnv, DefinitionStamps)
stampStoredProofs hsc_env guts tc_result program type_env0 = do
    names <- proofBodyNames hsc_env tc_result
    all_evaluated <- mapM evaluatedUse (filter is_stamped (nameSetElemsStable names))
    let evaluated = [ use | use@(n, mode) <- all_evaluated, mode == BodyUse || is_imported n ]
        proofs = [ (v, uses) | v <- typeEnvIds type_env0, uses@(_ : _) <- [certificateUses v] ]
        packages = moduleSetElts $ mkModuleSet
          [ nameModule n | (n, _) <- concatMap snd proofs ++ evaluated, is_other_package (nameModule n) ]
    inherited <- concatMap (maybe [] stampedUses) <$> mapM (loadDefinitionStamps hsc_env) packages
    go evaluated type_env0 proofs (evaluated ++ filter (is_stamped . fst) inherited)
  where
    this_mod = mg_module guts
    is_imported n = nameModule n /= this_mod
    is_other_package m = moduleUnitId m `Set.notMember` hsc_all_home_unit_ids hsc_env
    is_stamped n = isExternalName n && not (isWiredInName n)
                   && not (bootRuleUnit (hsc_units hsc_env) (moduleUnitId (nameModule n)))

    go evaluated type_env proofs others
      | null proofs && null others = pure (type_env, noDefinitionStamps)
      | otherwise = stampDefinitions hsc_env this_mod type_env (concatMap snd proofs ++ others) >>= \case
          Right stamped -> pure (type_env, sd_stamps stamped)
          Left name -> do
            when ((name, BodyUse) `elem` evaluated) $ refuseEquations name
            let (refused, rest) = partition (any ((== name) . fst) . snd) proofs
            go evaluated (extendTypeEnvList type_env [ AnId (withdraw v) | (v, _) <- refused ]) rest
               (filter ((/= name) . fst) others)

    withdraw v = v `setIdInfo` setLogicalResultInfo (idInfo v) False

    refuseEquations :: Name -> IO ()
    refuseEquations name =
      throwOneError (initSourceErrorContext (hsc_dflags hsc_env)) $
        mkPlainErrorMsgEnvelope (mg_loc guts) $ ghcUnknownMessage $ mkPlainError noHints $
          text "The types of this module use the equations of" <+> quotes (ppr name) <> comma
          $$ text "but no interface declares a function that they reach."

    certificateUses v
      | not (logicalResultInfo (idInfo v)) = []
      | otherwise =
          [ (n, DeclarationUse)
          | n <- nameSetElemsStable (unionNameSets (map (uncurry logicalCertificateFacts) (reached [idName v])))
          , is_stamped n, is_imported n ]

    -- The name of a function stands for its table.
    evaluatedUse :: Name -> IO (Name, DefinitionUse)
    evaluatedUse n
      | Just occ <- tableFunction (nameOccName n) = do
          function <- sibling n occ
          tables <- mapM (\family -> sibling n family >>= familyOf) [mkSourceTableOcc occ, mkTcOcc ("U:" ++ occNameString occ)]
          pure (function, if any has_equations (catMaybes tables) then BodyUse else DeclarationUse)
      | otherwise = pure (n, DeclarationUse)

    familyOf :: Name -> IO (Maybe TyThing)
    familyOf family
      | nameModule family == this_mod = pure (lookupTypeEnv type_env0 family)
      | otherwise = lookupGlobal_maybe hsc_env family >>= \case
          Succeeded thing -> pure (Just thing)
          Failed _        -> pure Nothing

    has_equations thing = case thing of
      ATyCon tc -> isJust (closedFamilyTyConCoAxiom_maybe tc)
      _         -> False

    sibling n = lookupNameCache (hsc_NC hsc_env) (nameModule n)

    -- All bindings of this module that some definitions reach, with their own bindings.
    reached = follow emptyNameSet

    follow _ [] = []
    follow seen (n : ns)
      | n `elemNameSet` seen = follow seen ns
      | Just (b, rhs) <- lookupNameEnv bindings n
      = (b, rhs) : follow (extendNameSet seen n) (map idName (exprSomeFreeVarsList isId rhs) ++ ns)
      | otherwise = follow (extendNameSet seen n) ns

    bindings :: NameEnv (Id, CoreExpr)
    bindings = mkNameEnv [ (idName b, (b, rhs)) | (b, rhs) <- flattenBinds program ]

-- | The function that a recorded name stands for: a term, or the family `T:f` or `U:f`.
-- A companion such as `T:#guard:f` belongs to `f`.
tableFunction :: OccName -> Maybe OccName
tableFunction occ
  | isVarOcc occ || isFieldOcc occ = Just occ
  | otherwise = owner <$> (sourceTableTermOcc occ <|> uninterpretedTermOcc occ)
  where
    owner function = case occNameString function of
      '#' : companion | (_, ':' : name@(_ : _)) <- break (== ':') companion -> mkVarOcc name
      _ -> function

-- | The module that must be compiled again, and the module that changed. 'Nothing' if
-- the proofs of an interface are up to date. See Note [Stored proofs].
staleStoredProof :: HscEnv -> ModIface -> IO (Maybe (Module, Module))
staleStoredProof hsc_env iface = do
    stamps <- definitionStamps hsc_env iface
    go (unitModuleSet (mi_module iface)) [(mi_module iface, stamps)]
  where
    go :: ModuleSet -> [(Module, DefinitionStamps)] -> IO (Maybe (Module, Module))
    go _ [] = pure Nothing
    go seen ((m, stamps) : rest) = changedStamp hsc_env stamps >>= \case
        Just change -> pure (Just (m, nameModule (dc_changed change)))
        Nothing     -> below seen rest (moduleSetElts (mkModuleSet (filter (/= m) (map nameModule names))))
      where
        names = filter (not . isWiredInName) (stampedNames stamps)

    -- GHC checked an interface when it loaded it in this session.
    below seen rest [] = go seen rest
    below seen rest (d : ds)
      | d `elemModuleSet` seen = below seen rest ds
      | otherwise = do
          loaded <- lookupIfaceByModuleHsc hsc_env d
          found <- if isJust loaded then pure Nothing else loadDefinitionStamps hsc_env d
          below (extendModuleSet seen d) (maybe rest (\stamps -> (d, stamps) : rest) found) ds
