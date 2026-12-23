module Main (main) where

import Control.Monad (unless)
import GHC (CoreModule(..), compileToCoreModule, getSessionDynFlags, runGhc, setSessionDynFlags)
import GHC.Builtin.WiredIn.Types (boolTy, falseDataCon, justDataCon, manyDataConTy, maybeTyCon,
                                  nothingDataCon, trueDataCon, unboxedUnitDataCon, unboxedUnitTy)
import GHC.Core (Alt(..), AltCon(..), Bind(..), Expr(..), flattenBinds)
import GHC.Core.Coercion (Role(Nominal), mkSubCo, mkUnivCo)
import GHC.Core.DataCon (dataConWorkId, promoteDataCon)
import GHC.Core.Termination (isFiniteLogicalArgument, isFiniteLogicalArgumentWith,
                             isFiniteLogicalFunctionBody, isFiniteLogicalIndex,
                             logicalConstructorFnSig_maybe)
import GHC.Core.TyCo.Compare (eqType, eqTypes)
import GHC.Core.TyCo.Rep (Type(..), UnivCoProvenance(PluginProv, SubMultProv))
import GHC.Core.TyCon (tyConDataCons)
import GHC.Core.Type (mkVisFunTyManyU)
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (fsLit)
import GHC.Types.Id (mkGlobalId, mkSysLocal, setOneShotLambda)
import GHC.Types.Id.Info (IdDetails(VanillaId, WithheldBodyId), vanillaIdInfo)
import GHC.Types.Name (getOccString, mkExternalName, mkSysTvName, mkVarOcc)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Unit.Types (mkModule, stringToUnit)
import GHC.Unit.Module.Name (mkModuleName)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.TypeEnv (typeEnvTyCons)
import GHC.Types.Var (mkTyVar)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  core <- runGhc (Just libdir) $ do
    getSessionDynFlags >>= setSessionDynFlags
    compileToCoreModule "FiniteLogicalArgumentData.hs"
  let tycons = [(getOccString tc, tc) | tc <- typeEnvTyCons (cm_types core)]
      constructors = [(getOccString con, con)
                     | (_, tc) <- tycons, con <- tyConDataCons tc]
      workers = [(name, Var (dataConWorkId con)) | (name, con) <- constructors]
      bindings = [(getOccString v, Var v) | (v, _) <- flattenBinds (cm_binds core)]
  case (lookup "Z" workers, lookup "S" workers, lookup "Pair" workers, lookup "cycleNat" bindings) of
    (Just z, Just s, Just pair, Just cyclic) -> do
      let two = App s (App s z)
          goodPair = App (App pair two) z
          openPair = App (App pair z) (App s cyclic)
          local n = mkSysLocal (fsLit "index") (mkUniqueGrimilyWithTag 'i' n) manyDataConTy (exprType z)
          inScope v = v == local 1
      unless (isFiniteLogicalArgument inScope (App s (Var (local 1)))
              && not (isFiniteLogicalArgument inScope (App s (Var (local 2))))) $
        fail "logical variable must be in lexical scope"
      let group v rhs = Let (Rec [(v, rhs)]) (Var v)
      unless (isFiniteLogicalArgument inScope (group (local 2) (App s (Var (local 1))))
              && not (isFiniteLogicalArgument inScope (group (local 1) (App s (Var (local 1))))))
        (fail "a strict binding must establish its RHS without its own binder")
      let identity = Lam (local 1) (Var (local 1))
          ignoreArg = Lam (local 1) z
      unless (isFiniteLogicalArgument inScope (App identity z)
              && not (isFiniteLogicalArgument inScope (App identity (Var (dataConWorkId trueDataCon))))
              && not (isFiniteLogicalArgument inScope (App ignoreArg (Var (local 2)))))
        (fail "a lambda argument must have the declared type and an outer logical value")
      unless (all (isFiniteLogicalArgument (const False)) [z, two, goodPair]) $
        fail "closed constructor tree"
      unless (all (not . isFiniteLogicalArgument (const False)) [s, App pair z, cyclic, openPair]) $
        fail "incomplete constructor tree"
      let flag n = mkSysLocal (fsLit "flag") (mkUniqueGrimilyWithTag 'i' n) manyDataConTy boolTy
          known = Var (dataConWorkId trueDataCon)
          binder = flag 3
          flagCase scrut = Case scrut binder (exprType z)
          arm con rhs = Alt (DataAlt con) [] rhs
          full = [arm falseDataCon z, arm trueDataCon two]
          fallback = [Alt DEFAULT [] two, arm trueDataCon z]
          lexical = Case known binder boolTy [Alt DEFAULT [] (Var binder)]
          finite = isFiniteLogicalArgument (== flag 4)
          abstraction body second = App (App (Lam (local 1) (Lam (flag 6) body)) two) second
      unless (finite (abstraction (Var (local 1)) known)
              && not (finite (abstraction (Var (local 1)) (Var (flag 5))))
              && not (finite (abstraction (App s cyclic) known))) $
        fail "all operands and the result of a fully applied lambda must be finite"
      unless (all finite [flagCase known full, flagCase (Var (flag 4)) fallback, lexical]) $
        fail "exhaustive finite enumeration case"
      unless (all (not . finite)
               [flagCase (Var (flag 5)) full, flagCase known [], flagCase known (drop 1 full),
                flagCase known [arm falseDataCon cyclic, arm trueDataCon z]]) $
        fail "uncertified scrutinee, missing alternative or partial branch"
      unless (all (not . finite)
               [flagCase known (fallback ++ [arm trueDataCon z]),
                flagCase z fallback, Case known binder boolTy full]) $
        fail "duplicate alternative or mismatched case type"
      let generated name key ty = mkSysLocal (fsLit name) (mkUniqueGrimilyWithTag 'i' key) manyDataConTy ty
          token = setOneShotLambda (generated "token" 6 unboxedUnitTy)
          handler = generated "fallback" 7 (mkVisFunTyManyU unboxedUnitTy (exprType z))
          unit = Var (dataConWorkId unboxedUnitDataCon)
          withFallback rhs body = Let (NonRec handler (Lam token rhs)) body
          invoke = App (Var handler) unit
      unless (finite (withFallback z invoke)
              && not (finite (withFallback cyclic invoke))
              && not (finite (withFallback z (Var handler)))) $
        fail "only a saturated continuation with a finite body supplies a finite value"
      let natTy = exprType z
          fnTy = mkVisFunTyManyU natTy natTy
          extMod = mkModule (stringToUnit "main") (mkModuleName "LogicalProvider")
          mkExtFn key occ details =
            mkGlobalId details
              (mkExternalName (mkUniqueGrimilyWithTag 'g' key) extMod (mkVarOcc occ) noSrcSpan)
              fnTy vanillaIdInfo
          pubFn = mkExtFn 1 "copy" VanillaId
          withheldFn = mkExtFn 2 "hidden" WithheldBodyId
          mkExtCaf key occ details =
            mkGlobalId details
              (mkExternalName (mkUniqueGrimilyWithTag 'g' key) extMod (mkVarOcc occ) noSrcSpan)
              natTy vanillaIdInfo
          pubCaf = mkExtCaf 3 "caf" VanillaId
          withheldCaf = mkExtCaf 4 "hiddenCaf" WithheldBodyId
          subMultCo = mkSubCo (mkUnivCo SubMultProv [] Nominal (exprType s) fnTy)
          badCastCo = mkSubCo (mkUnivCo (PluginProv "bad") [] Nominal (exprType s) fnTy)
          param = local 9
          goodBody = Lam param (App s (Var param))
          partialBody = Lam param (App s cyclic)
          recBody = Lam param (App (Var pubFn) (Var param))
          lookupBody v | v == pubFn || v == withheldFn = Just goodBody
                       | v == pubCaf || v == withheldCaf = Just (App s z)
                       | otherwise = Nothing
      let sigOk = case logicalConstructorFnSig_maybe fnTy of
            Just (ds, r) -> eqTypes ds [natTy] && eqType r natTy
            Nothing -> False
      unless (sigOk
              && null (logicalConstructorFnSig_maybe natTy)
              && isFiniteLogicalFunctionBody [natTy] natTy goodBody
              && isFiniteLogicalFunctionBody [natTy] natTy s
              && isFiniteLogicalFunctionBody [natTy] natTy (Cast s subMultCo)
              && not (isFiniteLogicalFunctionBody [natTy] natTy (Cast s badCastCo))
              && not (isFiniteLogicalFunctionBody [natTy] natTy partialBody)
              && not (isFiniteLogicalFunctionBody [natTy] natTy recBody)
              && not (isFiniteLogicalFunctionBody [natTy] natTy z)) $
        fail "published logical constructor function body check"
      unless (isFiniteLogicalArgumentWith lookupBody inScope (App (Var pubFn) (Var (local 1)))
              && isFiniteLogicalArgumentWith lookupBody inScope (App (Cast s subMultCo) z)
              && not (isFiniteLogicalArgumentWith lookupBody inScope (App (Cast s badCastCo) z))
              && isFiniteLogicalArgumentWith lookupBody inScope (Var pubCaf)
              && not (isFiniteLogicalArgumentWith lookupBody inScope (Var withheldCaf))
              && not (isFiniteLogicalArgumentWith (const (Just cyclic)) inScope (Var pubCaf))
              && not (isFiniteLogicalArgumentWith lookupBody inScope (App (Var pubFn) (Var (local 2))))
              && not (isFiniteLogicalArgumentWith lookupBody inScope (Var pubFn))
              && not (isFiniteLogicalArgumentWith lookupBody inScope (App (Var withheldFn) z))
              && not (isFiniteLogicalArgumentWith (const (Just partialBody)) inScope (App (Var pubFn) z))
              && not (isFiniteLogicalArgumentWith (const (Just recBody)) inScope (App (Var pubFn) z))) $
        fail "saturated published logical constructor function call check"
    _ -> fail "missing source constructors or binding"
  case (lookup "Z" constructors, lookup "S" constructors, lookup "Pair" constructors) of
    (Just z, Just s, Just pair) -> do
      let node con = TyConApp (promoteDataCon con)
          zero = node z []
          two = node s [node s [zero]]
          nat = exprType (Var (dataConWorkId z))
          tv n = mkTyVar (mkSysTvName (mkUniqueGrimilyWithTag 't' n) (fsLit "n")) nat
          finite = isFiniteLogicalIndex (== tv 1) nat
      unless (all finite [zero, two, node s [TyVarTy (tv 1)]]) $
        fail "finite promoted index or scoped variable"
      unless (all (not . finite) [node s [], node s [zero,zero], TyVarTy (tv 2),
                                  node s [node pair [zero,zero]], nat]) $
        fail "arity, scope, field kind or non-constructor head"
      let flag = node trueDataCon []
          optional = isFiniteLogicalIndex (== tv 1) (TyConApp maybeTyCon [nat])
      unless (all optional [node nothingDataCon [nat], node justDataCon [nat, TyVarTy (tv 1)]]
              && all (not . optional) [node nothingDataCon [], node nothingDataCon [boolTy],
                                       node justDataCon [nat, flag], node justDataCon [boolTy, zero],
                                       node justDataCon [nat, zero, zero]]) $
        fail "promoted constructor parameters must match the domain and instantiate every field"
      case (lookup "One" tycons, lookup "Unknown" tycons) of
        (Just one, Just unknown) ->
          unless (finite (node s [TyConApp one []]) && not (finite (TyConApp unknown []))) $
            fail "finite type synonym or stuck family"
        _ -> fail "missing source synonym or type family"
    _ -> fail "missing promoted constructors"
