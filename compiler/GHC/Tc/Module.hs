{-# LANGUAGE CPP #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ViewPatterns #-}

{-# OPTIONS_GHC -Wno-incomplete-record-updates #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}

-- | Typechecking a whole module
--
-- https://gitlab.haskell.org/ghc/ghc/wikis/commentary/compiler/type-checker
module GHC.Tc.Module (
        tcRnStmt, tcRnStmtWithAliases, tcRnExpr, TcRnExprMode(..),
        tcRnType, tcRnTypeSkolemising,
        tcRnImportDecls,
        tcRnLookupRdrName,
        getModuleInterface,
        tcRnDeclsi,
        isGHCiMonad,
        getGHCiMonad,
        getInteractivePrintName,
        runTcInteractive,    -- Used by GHC API clients (#8878)
        withTcMPlugins,      -- Used by GHC API clients (#20499)
        tcRnLookupName,
        tcRnGetInfo,
        TcRnModuleOptions(..),
        tcRnModule, tcRnModuleTcRnM,
        tcTopSrcDecls,
        rnTopSrcDecls,
        checkBootDecl, checkHiBootIface',
        findExtraSigImports,
        implicitRequirements,
        checkUnit,
        mergeSignatures,
        tcRnMergeSignatures,
        instantiateSignature,
        tcRnInstantiateSignature,
        loadUnqualIfaces,
        -- More private...
        checkBootDeclM,
        getRenamedStuff, RenamedStuff
    ) where

import GHC.Prelude

import GHC.Driver.Env
import GHC.Driver.Plugins
import GHC.Driver.DynFlags
import GHC.Driver.Config.Diagnostic
import GHC.IO.Unsafe ( unsafeInterleaveIO )

import GHC.Tc.Errors.Types
import {-# SOURCE #-} GHC.Tc.Gen.Splice ( finishTH, runRemoteModFinalizers )
import GHC.Tc.Gen.HsType
import GHC.Tc.Validity( checkValidType )
import GHC.Tc.Gen.Match
import GHC.Tc.Utils.Unify( checkConstraints, tcSubTypeSigma )
import GHC.Tc.Zonk.Type
import GHC.Tc.Gen.Expr
import GHC.Tc.Utils.Monad
import GHC.Tc.Gen.Export
import GHC.Tc.Reuse.Group (recordSource)
import GHC.Tc.Reuse.Load (loadDefinitions)
import GHC.Tc.Reuse.State (setFamInstModules)
import GHC.Tc.Types.Evidence
import GHC.Tc.Types.Constraint
import GHC.Tc.Types.ErrCtxt( ReportRedundantConstraints(..) )
import GHC.Tc.Types.Origin
import GHC.Tc.Instance.Family
import GHC.Tc.Gen.Annotation
import GHC.Tc.Gen.Bind
import GHC.Tc.Gen.Default
import GHC.Tc.Utils.Env
import GHC.Tc.Gen.Sig( TcSigInfo(..), completeSigPolyId_maybe, isCompleteHsSig, tcUserTypeSig, tcRules )
import {-# SOURCE #-} GHC.HsToCore.Binds (dsHsWrapper, dsTopLHsBinds)
import GHC.Core (CoreExpr, flattenBinds)
import qualified GHC.Core as Core
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Termination (checkLogicalDomainType, isAlgDataTyCon)
import GHC.Core.Utils (exprType)
import GHC.Builtin.WiredIn.Types (unitDataConId)
import GHC.Data.OrdList (fromOL)
import GHC.Tc.Gen.SourceClosure
  ( checkLocalIndexedLookupExports, earlyClosureCandidateType, earlyIndexedLookups
  , pruneUnusedIndexedLookups, retainedOnlyIndexedType, sourceEarlyClosureTables )
import {-# SOURCE #-} GHC.Tc.Gen.ClosedEval (checkClosedCallLocalRules)
import GHC.Tc.Gen.SourceTable (bindingCore, shareBindingCore, hasExprHole, hasPendingTypedSplice, sourceTableTyCons, sourceCaseTables, uninterpEquationTables, sourceMapperType, sourceMapperTable, sourceCharacterTables, sourceRetainedWitnessTables, sourceLocalBooleanCases, checkLocalRetainedWitnessExports, isMonomorphicRetainedWitness,
                               isStructuralSourceTable, isNominalStructuralSource, isSimpleNominalTable, isLargeElimTable, pruneDeadNonRecLets, rebuildSourceFamilyWith,
                               isSourceFilterGuard, sourceTableCallees, sourceTableCompanions, isMaybeResultCompanion, isWitnessCompanion, maybeResultSourceSccs, sourceTableFamilyUse,
                               sourceRuleOwners, sourceRuleOwnersAt, unverifiedLocalRuleOwners, visibleSourceMethodRules, unloadedSourceRuleHeads,
                               hasSourceMethodRule, hasSourceMethodRuleAt, hasUnverifiedSourceMethodRule, sourceLiteralWorkers, checkSourceMethodUses,
                               commitOptionalSourceUses, checkOptionalSourceUses, checkAndInstallSourceProofs,
                               desugarLocalDefsForRuleCheck, initDsTcNoPmCheck,
                               addSourceMethods, certifyLocalInstanceMethods,
                               finalCoreMapperOwner, finalCoreRuleConflict, finalCoreRuleConflictM,
                               sourceMapSelector, sourceTableDependencies, clearCheckedSourceUseCache)
import GHC.Tc.Gen.Foreign
import GHC.Tc.Deriv (DerivInfo(..))
import GHC.Tc.TyCl.Instance
import GHC.Tc.TyCl.Utils ( addTyConsToGblEnv )
import GHC.Tc.Utils.TcMType
import GHC.Tc.Utils.TcType
import GHC.Tc.Solver
import GHC.Tc.TyCl
import GHC.Tc.Instance.Typeable ( earlyTypeableRepIds, mkTypeableBinds )
import GHC.Tc.Utils.Backpack
import GHC.Tc.Zonk.TcType

import GHC.Rename.Bind ( rejectBootDecls )
import GHC.Rename.Splice ( rnTopSpliceDecls, traceSplice, SpliceInfo(..) )
import GHC.Rename.HsType
import GHC.Rename.Expr
import GHC.Rename.Fixity ( lookupFixityRn )
import GHC.Rename.Names
import GHC.Rename.Env
import GHC.Rename.Module
import GHC.Rename.Doc
import GHC.Rename.Utils ( mkNameClashErr, mkRnSyntaxExpr )

import GHC.Iface.Decl    ( coAxiomToIfaceDecl )
import GHC.Iface.Env     ( externaliseName )
import GHC.Iface.Load

import GHC.Builtin.WiredIn.Types ( mkListTy, anyTypeOfKind, manyDataConTy, matchableDataConTy, unmatchableDataConTy )
import GHC.Builtin.Modules( mAIN_NAME, gHC_PRIM, gHC_INTERNAL_DATA_TYPE_EQUALITY
                           , gHC_INTERNAL_SIZE, rOOT_MAIN, isWiredInOnlyModule )
import GHC.Builtin.WiredIn.Size( extSizeTy, isCloseCoId )
import GHC.Core.Size( CloseCoFailure(..), checkCloseCoTarget )
import GHC.Builtin.KnownKeys
import GHC.Builtin.KnownOccs
import GHC.Builtin

import GHC.Hs hiding ( FunDep(..) )
import GHC.Hs.Dump

import GHC.Core.PatSyn
import GHC.Core.Predicate ( classMethodTy, classOpHeaderBinders, getClassPredTys_maybe )
import GHC.Core.InstEnv
import GHC.Core.TyCon
import GHC.Core.DataCon
import GHC.Core.ConLike (ConLike(RealDataCon, PatSynCon))
import GHC.Core.OpenWhnf (openDataConFieldTypes)
import GHC.Core.TyCo.Rep
import GHC.Core.TyCo.Compare ( eqScopedSigmaClosures, eqScopedLambdaClosures )
import GHC.Core.Type
import GHC.Core.Class
import GHC.Core.Coercion (coercionLKind, coercionRKind)
import GHC.Core.Coercion.Axiom
import GHC.Core.Reduction ( Reduction(..) )
import GHC.Core.TyCo.Ppr( debugPprType )
import GHC.Core.TyCo.Tidy( tidyTopType )
import GHC.Core.FamInstEnv
   ( FamInst, FamInstEnvs, pprFamInst, famInstsRepTyCons, orphNamesOfFamInst
   , famInstEnvElts, extendFamInstEnvList, emptyFamInstEnvs, normaliseType, normaliseTypeWithFuel )

import GHC.Parser.Header       ( mkImplicitImports, mkUnresolvedImport )

import GHC.IfaceToCore

import GHC.Runtime.Context

import GHC.Utils.Error
import GHC.Utils.Outputable as Outputable
import GHC.Utils.Panic
import GHC.Utils.Misc
import GHC.Utils.Logger

import GHC.Types.Error
import GHC.Types.Name.Reader
import GHC.Types.DefaultEnv
import GHC.Types.Fixity.Env
import GHC.Types.Id as Id
import GHC.Types.Id.Info( IdDetails(..) )
import GHC.Types.Var (VarBndr(Bndr), cmpForAllTyFlagExactly, isCoVar, setIdDetails)
import GHC.Types.Var.Env
import GHC.Types.Unique.FM (isNullUFM)
import GHC.Types.Unique.Set (emptyUniqSet, nonDetEltsUniqSet, unionUniqSets)
import GHC.Types.TypeEnv
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Set
import GHC.Types.Avail
import GHC.Types.Basic hiding( SuccessFlag(..) )
import GHC.Types.UnresolvedImport
import GHC.Types.Annotations
import GHC.Types.SrcLoc
import GHC.Types.SourceFile
import qualified GHC.LanguageExtensions as LangExt

import GHC.Unit.Env as UnitEnv
import GHC.Unit.External
import GHC.Unit.Types
import GHC.Unit.State
import GHC.Unit.Home
import GHC.Unit.Module
import Language.Haskell.Syntax.Module.Name (HsModuleName)
import GHC.Unit.Module.Warnings
import GHC.Unit.Module.ModSummary
import GHC.Unit.Module.ModIface
import GHC.Unit.Module.ModDetails
import GHC.Unit.Module.Deps
import GHC.Driver.Downsweep

import GHC.Data.FastString
import GHC.Data.Maybe
import GHC.Data.List.SetOps
import GHC.Data.Bag
import GHC.Data.Graph.Directed (Node(..), SCC(..), stronglyConnCompFromEdgedVerticesOrd)
import qualified GHC.Data.BooleanFormula as BF

import Control.Arrow ( second )
import Control.DeepSeq
import Control.Monad
import Control.Monad.Trans.Writer.CPS
import Data.Data (Data, cast, gmapQ)
import Data.Function (on)
import Data.Functor.Classes ( liftEq )
import Data.List (partition, sort, sortBy)
import Data.List.NonEmpty ( NonEmpty (..) )
import qualified Data.List.NonEmpty as NE
import Data.Ord
import qualified Data.Set as S
import qualified Data.Map as M
import Data.Foldable ( for_, traverse_ )
import Data.Traversable ( for )
import Data.IORef( newIORef )

{-
************************************************************************
*                                                                      *
        Typecheck and rename a module
*                                                                      *
************************************************************************
-}

-- | Options for typechecking a module
data TcRnModuleOptions
  = TcRnModuleOptions
  { tcRnModuleKeepRenamedSyntax :: Bool
     -- ^ keep renamed syntax?
  , tcRnModuleTcMPluginHandling :: TcMPluginHandling
     -- ^ how to handle 'TcM' monad plugins; see 'TcMPluginHandling'
     --
     -- If you want to proceed to desugaring, pass 'StartAndKeepRunningTcMPlugins'
     -- to keep the plugins running for pattern-match checking. The desugarer
     -- will shut the plugins down.
     --
     -- If you do not want to proceed to desugaring, use 'StartAndStopTcMPlugins'.
  }

-- | Top level entry point for renaming and typechecking a single module.
tcRnModule :: HscEnv
           -> ModSummary
           -> TcRnModuleOptions
           -> HsParsedModule
           -> IO (Messages TcRnMessage, Maybe TcGblEnv)
tcRnModule hsc_env mod_sum
   TcRnModuleOptions
     { tcRnModuleKeepRenamedSyntax = save_rn_syntax
     , tcRnModuleTcMPluginHandling = tcm_plugin_handling }
   parsedModule@HsParsedModule {hpm_module= L loc this_module}
 | RealSrcSpan real_loc _ <- loc
 = withTiming logger
              (text "Renamer/typechecker"<+>brackets (ppr this_mod))
              (const ()) $
   initTc tcm_plugin_handling hsc_env hsc_src keep_syntax this_mod real_loc $
          tcRnModuleTcRnM hsc_env mod_sum parsedModule this_mod

  | otherwise
  = return (err_msg `addMessage` emptyMessages, Nothing)

  where
    hsc_src = ms_hsc_src mod_sum
    -- A named proof needs its definition. See Note [Named proofs] in GHC.Tc.Gen.App.
    keep_syntax = save_rn_syntax || xopt LangExt.LogicalTypes (hsc_dflags hsc_env)
    logger  = hsc_logger hsc_env
    home_unit = hsc_home_unit hsc_env
    err_msg = mkPlainErrorMsgEnvelope loc $
              TcRnModMissingRealSrcSpan this_mod

    this_mod
      | Just (L _ mod) <- hsmodName this_module
      = mkHomeModule home_unit (hsModuleName mod)

      | otherwise   -- 'module M where' is omitted
      = mkHomeModule home_unit mAIN_NAME




tcRnModuleTcRnM :: HscEnv
                -> ModSummary
                -> HsParsedModule
                -> Module
                -> TcRn TcGblEnv
-- Factored out separately from tcRnModule so that a Core plugin can
-- call the type checker directly
tcRnModuleTcRnM hsc_env mod_sum
                (HsParsedModule {
                   hpm_module =
                      (L loc (HsModule (XModulePs _ _ mod_deprec mod_trusted maybe_doc_hdr)
                                       maybe_mod export_ies import_decls local_decls)),
                   hpm_src_files = src_files
                })
                this_mod
 = setSrcSpan loc $
   do { let { explicit_mod_hdr = isJust maybe_mod
            ; hsc_src          = ms_hsc_src mod_sum }
      ; checkLogicalModuleSource hsc_env hsc_src (isJust mod_trusted) local_decls
      ; -- Load the hi-boot interface for this module, if any
        -- We do this now so that the boot_names can be passed
        -- to tcTyAndClassDecls, because the boot_names are
        -- automatically considered to be loop breakers
        tcg_env <- getGblEnv
      ; boot_info <- tcHiBootIface hsc_src this_mod
      ; setGblEnv (tcg_env { tcg_self_boot = boot_info
                           , tcg_module_trusted = fmap getLocA mod_trusted })
        $ do
        { -- Deal with imports; first add all the implicit imports.
          dflags <- getDynFlags
        ; let
            implicit_imports = mkImplicitImports dflags (moduleName this_mod) import_decls
            is_prelude_import :: LImportDecl GhcPs -> Bool
            is_prelude_import (L _ (ImportDecl { ideclExt = ext })) =
              ideclOrigin ext == ImplicitPreludeImport

        ; when (any is_prelude_import implicit_imports) $ do
            addDiagnostic TcRnImplicitImportOfPrelude

        ; raw_sig_imports <- liftIO
                             $ findExtraSigImports hsc_env hsc_src
                                 (moduleName this_mod)
        ; let { unresolved_imports =
                  map (rnUnresolvedImportPkgQual (renameRawPkgQual (hsc_unit_env hsc_env))
                         . unLoc . mkUnresolvedImport . unLoc)
                      (implicit_imports ++ import_decls) }
        ; raw_req_imports <- liftIO
                             $ implicitRequirements hsc_env unresolved_imports
        ; let { mkImport mod_name = noLocA
                $ (simpleImportDecl mod_name)
                  { ideclImportList = Just (Exactly, [])}}
        ; let { withReason t imps = map (,text t) imps }
        ; let { all_imports = withReason "is implicitly imported" implicit_imports
                  ++ withReason "is directly imported" import_decls
                  ++ withReason "is an extra sig import" (map mkImport raw_sig_imports)
                  ++ withReason "is an implicit req import" (map mkImport raw_req_imports) }
        ; -- OK now finally rename the imports
          (defaultImportsByClass, tcg_env) <-
            {-# SCC "tcRnImports" #-} tcRnImports hsc_env all_imports

        -- Put a version of the header without identifier info into the tcg_env
        -- Make sure to do this before 'tcRnSrcDecls', because we need the
        -- module header when we're splicing TH, since it can be accessed via
        -- 'getDoc'.
        -- We will rename it properly after renaming everything else so that
        -- haddock can link the identifiers
        ; let noHdrIds (L loc (WithHsDocIdentifiers str _)) =
                L loc (WithHsDocIdentifiers (rnHsDocString str) [])
        ; tcg_env <- return (tcg_env
                              { tcg_hdr_info = (noHdrIds <$> maybe_doc_hdr, maybe_mod) })
        ; -- If the whole module is warned about or deprecated
          -- (via mod_deprec) record that in tcg_warns. If we do thereby add
          -- a WarnAll, it will override any subsequent deprecations added to tcg_warns
        ; tcg_env1 <- case mod_deprec of
                             Just (L _ txt) -> do { txt' <- rnWarningTxt txt
                                                  ; pure $ tcg_env {tcg_warns = WarnAll txt'}
                                                  }
                             Nothing            -> pure tcg_env
        ; setGblEnv tcg_env1
          $ do { -- Rename and type check the declarations
                 traceRn "rn1a" empty
               ; tcg_env <-
                   case hsc_src of
                    -- See Note [Don't typecheck GHC.Internal.Prim]
                    _ | tcg_mod tcg_env1 == gHC_PRIM -> pure tcg_env1

                    HsBootOrSig boot_or_sig ->
                      do { tcg_env <- tcRnHsBootDecls boot_or_sig local_decls
                         ; traceRn "rn4a: before exports" empty
                         ; tcg_env <- setGblEnv tcg_env $
                                      rnExports explicit_mod_hdr export_ies
                         ; traceRn "rn4b: after exports" empty
                         ; return tcg_env
                         }
                    HsSrcFile ->
                      {-# SCC "tcRnSrcDecls" #-}
                        tcRnSrcDecls (Just mod_sum) explicit_mod_hdr export_ies local_decls

               ; whenM (goptM Opt_DoCoreLinting) $
                 lintGblEnv (hsc_logger hsc_env) (hsc_dflags hsc_env) tcg_env

               -- Sync the knot-tied type environment before checking
               -- the M.hi-boot interface, if any
               ; syncTypeEnvKnotVars tcg_env

               ; setGblEnv tcg_env
                 $ do { -- Compare hi-boot iface (if any) with the real thing
                        -- Must be done after processing the exports
                        tcg_env <- checkHiBootIface tcg_env boot_info
                      ; checkWiredInOnlyModule tcg_env
                      ; -- The new type env is already available to stuff
                        -- slurped from interface files, via syncTypeEnvKnotVars,
                        -- itself called by tcRnSrcDecls. It's important that this
                        -- includes the stuff in checkHiBootIface,
                        -- because the latter might add new bindings for
                        -- boot_dfuns, which may be mentioned in imported
                        -- unfoldings.
                      ; -- Report unused names
                        -- Do this /after/ type inference, so that when reporting
                        -- a function with no type signature we can give the
                        -- inferred type
                      ; reportUnusedNames tcg_env hsc_src
                      ; reportClashingDefaultImports defaultImportsByClass (tcg_default tcg_env)

                      -- Rename the module header properly after we have renamed everything else
                      ; maybe_doc_hdr <- traverse rnLHsDoc maybe_doc_hdr;
                      ; tcg_env <- return (tcg_env
                                            { tcg_hdr_info = (maybe_doc_hdr, maybe_mod) })

                      ; -- add extra source files to tcg_dependent_files
                        addDependentFiles src_files
                        -- Ensure plugins run with the same tcg_env that we pass in
                      ; setGblEnv tcg_env
                        $ do { tcg_env <- runTypecheckerPlugin mod_sum tcg_env
                             ; -- Dump output and return
                               tcDump tcg_env
                             ; return tcg_env
                             }
                      }
               }
        }
      }

{- Note [Don't typecheck GHC.Internal.Prim]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC (currently) can't type-check GHC.Internal.Prim, as that module
contains primitive functions that can't be defined in source Haskell.
The GHC.Internal.Prim source file is only used to generate Haddock documentation;
the actual contents of the module are wired in to GHC.
-}

{- Note [Disambiguation of multiple default declarations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

See Note [Named default declarations] in GHC.Tc.Gen.Default

Only a single default declaration can be in effect in any single module for
any particular class.

* Two declarations for the same class explicitly declared in the same module
  are considered a static error.

* Definition: given two default declarations for the same class

  default C (Type_1a , … , Type_ma)
  default C (Type_1b , … , Type_nb)

  if the first type sequence Type_1a , … , Type_ma is a sub-sequence of the
  second sequence Type_1b , … , Type_nb (i.e., the former can be obtained by
  removing a number of Type_ib items from the latter), we say that the second
  declaration *subsumes* the first one.

* A default declaration in a module takes precedence over any imported default
  declarations for the same class. However the compiler warns the user if an
  imported declaration is not subsumed by the local declaration.

* For any two imported default declarations for the same class where one
  subsumes the other, we ignore the subsumed declaration.

* If a class has neither a local default declaration nor an imported default
  declaration that subsumes all other imported default declarations for the
  class, the conflict between the imports is unresolvable. The effect is to
  ignore all default declarations for the class, so that no declaration is in
  effect in the module. The compiler emits a warning in this case, but no
  error.
-}

-- See Note [Disambiguation of multiple default declarations]
-- | Warn about any imported default declaration that is not subsumed by either
-- a local or an imported default declaration.
reportClashingDefaultImports :: [NonEmpty ClassDefaults] -> DefaultEnv -> TcM ()
reportClashingDefaultImports importsByClass local = mapM_ check importsByClass
  where
    check cds@(ClassDefaults{cd_class = cls} :| _) = do
      let cdLocal  = lookupDefaultEnv local (className cls)
      case cdLocal of
        Just ClassDefaults{cd_types = localTypes}
          | all ((`isTypeSubsequenceOf` localTypes) . cd_types) cds -> pure ()
        Nothing
          | not (isEmptyDefaultEnv $ subsume cds) -> pure ()
        _ -> do
          warn_default <- woptM Opt_WarnTypeDefaults
          diagnosticTc warn_default $
            TcRnWarnClashingDefaultImports cls (cd_types <$> cdLocal) cds

-- | Collapse a non-empty list of @default@ declarations for the same class to
-- the single declaration among them that subsumes all others, or to no
-- declaration otherwise.
subsume :: NonEmpty ClassDefaults -> DefaultEnv
subsume (deft :| []) = unitDefaultEnv deft
subsume (deft :| deft' : defts)
  | cd_types deft  `isTypeSubsequenceOf` cd_types deft' = subsume (deft' :| defts)
  | cd_types deft' `isTypeSubsequenceOf` cd_types deft  = subsume (deft  :| defts)
  | otherwise = emptyDefaultEnv

isTypeSubsequenceOf :: [Type] -> [Type] -> Bool
isTypeSubsequenceOf [] _ = True
isTypeSubsequenceOf _ [] = False
isTypeSubsequenceOf (t1:t1s) (t2:t2s)
  | tcEqType t1 t2 = isTypeSubsequenceOf t1s t2s
  | otherwise = isTypeSubsequenceOf (t1:t1s) t2s

{-
************************************************************************
*                                                                      *
                Import declarations
*                                                                      *
************************************************************************
-}

tcRnImports :: HscEnv -> [(LImportDecl GhcPs, SDoc)] -> TcM ([NonEmpty ClassDefaults], TcGblEnv)
tcRnImports hsc_env import_decls
  = do  { (rn_imports, imp_user_spec, rdr_env, imports) <- rnImports import_decls
        -- Get the default declarations for the classes imported by this module
        -- and group them by class.
        ; tc_defaults <-(NE.groupBy ((==) `on` cd_class) . (concatMap defaultList))
                        <$> tcGetClsDefaults (M.keys $ imp_mods imports)
        ; this_mod <- getModule
        ; gbl_env <- getGblEnv
        ; let unitId = homeUnitId $ hsc_home_unit hsc_env
              mnwib = GWIB (moduleName this_mod)(hscSourceToIsBoot (tcg_src gbl_env))
          -- We want instance declarations from all home-package
          -- modules below this one, including boot modules, except
          -- ourselves.  The 'except ourselves' is so that we don't
          -- get the instances from this module's hs-boot file.  This
          -- filtering also ensures that we don't see instances from
          -- modules batch (@--make@) compiled before this one, but
          -- which are not below this one.
        ; (home_insts, home_fam_insts) <- liftIO $
              hugInstancesBelow hsc_env unitId mnwib

          -- We use 'unsafeInterleaveIO' to avoid redundant memory allocations
          -- See Note [Lazily loading COMPLETE pragmas] from GHC.HsToCore.Monad
          -- and see https://gitlab.haskell.org/ghc/ghc/-/merge_requests/14274#note_620545
        ; completeSigsBelow <- liftIO $ unsafeInterleaveIO $
              hugCompleteSigsBelow hsc_env unitId mnwib

          -- Record boot-file info in the EPS, so that it's
          -- visible to loadHiBootInterface in tcRnSrcDecls,
          -- and any other incrementally-performed imports
        ; when (isOneShot (ghcMode (hsc_dflags hsc_env))) $ do {
            updateEps_ $ \eps  -> eps { eps_is_boot = imp_boot_mods imports }
         }

        ; liftIO $ setFamInstModules (tcg_reuse gbl_env) (imp_finsts imports)

                -- Update the gbl env
        ; updGblEnv ( \ gbl ->
            gbl {
              tcg_rdr_env      = tcg_rdr_env gbl `plusGlobalRdrEnv` rdr_env,
              tcg_imports      = tcg_imports gbl `plusImportAvails` imports,
              tcg_complete_match_env = tcg_complete_match_env gbl ++
                                       completeSigsBelow,
              tcg_import_decls = imp_user_spec,
              tcg_rn_imports   = rn_imports,
              tcg_default      = foldMap subsume tc_defaults,
              tcg_inst_env     = tcg_inst_env gbl `unionInstEnv` home_insts,
              tcg_fam_inst_env = extendFamInstEnvList (tcg_fam_inst_env gbl)
                                                      home_fam_insts
            }) $ do {

        ; traceRn "rn1" (ppr (imp_direct_dep_mods imports))
                -- Fail if there are any errors so far
                -- The error printing (if needed) takes advantage
                -- of the tcg_env we have now set
--      ; traceIf (text "rdr_env: " <+> ppr rdr_env)
        ; failIfErrsM

                -- Load any orphan-module (including orphan family
                -- instance-module) interfaces, so that their rules and
                -- instance decls will be found.  But filter out a
                -- self hs-boot: these instances will be checked when
                -- we define them locally.
                -- (We don't need to load non-orphan family instance
                -- modules until we either try to use the instances they
                -- define, or define our own family instances, at which
                -- point we need to check them for consistency.)
        ; loadModuleInterfaces (text "Loading orphan modules")
                               (filter (/= this_mod) (imp_orphs imports))

                -- Check type-family consistency between imports.
                -- See Note [The type family instance consistency story]
        ; traceRn "rn1: checking family instance consistency {" empty
        ; let { dir_imp_mods = M.keys
                             . imp_mods
                             $ imports }
        ; logger <- getLogger
        ; withTiming logger (text "ConsistencyCheck"<+>brackets (ppr this_mod)) (const ())
            $ checkFamInstConsistency dir_imp_mods
        ; traceRn "rn1: } checking family instance consistency" empty

        ; gbl_env <- getGblEnv
        ; return (tc_defaults, gbl_env) } }

{-
************************************************************************
*                                                                      *
        Type-checking the top level of a module
*                                                                      *
************************************************************************
-}

tcRnSrcDecls :: Maybe ModSummary  -- Nothing: declarations at the GHCi prompt
             -> Bool  -- False => no 'module M(..) where' header at all
             -> Maybe [LIE GhcPs]
             -> [LHsDecl GhcPs]               -- Declarations
             -> TcM TcGblEnv
tcRnSrcDecls mod_sum explicit_mod_hdr export_ies decls
 = do { -- Do all the declarations
      ; let renamed group = recordSource explicit_mod_hdr export_ies group >> traverse_ loadDefinitions mod_sum
      ; (tcg_env, tcl_env, lie) <- tc_rn_src_decls renamed decls
      ; traceTc "tcRnSrcDecls" (ppr (tcg_type_env tcg_env))

      ------ Simplify constraints ---------
      --
      -- We do this after checkMainType, so that we use the type
      -- info that checkMainType adds
      --
      -- We do it with both global and local env in scope:
      --  * the global env exposes the instances to simplifyTop,
      --    and affects how names are rendered in error messages
      --  * the local env exposes the local Ids to simplifyTop,
      --    so that we get better error messages (monomorphism restriction)
      ; tcg_env <- {-# SCC "simplifyTop" #-}
                   restoreEnvs (tcg_env, tcl_env) $
                   do { lie_main <- checkMainType tcg_env
                      ; ev_binds <- simplifyTop (lie `andWC` lie_main)
                      ; installForgetMTyCons (tcg_env `addEvBinds` ev_binds) }

        -- Commit optional source-let uses before pruning unused speculative tables
      ; tcg_env <- setGblEnv tcg_env $ do
          commitOptionalSourceUses tcg_env
          pruneUnusedIndexedLookups tcg_env

        -- Emit Typeable bindings
      ; tcg_env <- restoreEnvs (tcg_env, tcl_env) $
                   mkTypeableBinds

      ; traceTc "Tc9" empty
      ; failIfErrsM    -- Stop now if if there have been errors
                       -- Continuing is a waste of time; and we may get debug
                       -- warnings when zonking about strangely-typed TyCons!

        -- Zonk the final code.  This must be done last.
        -- Even simplifyTop may do some unification.
        -- This pass also warns about missing type signatures
      ; (id_env, ev_binds', binds', fords', imp_specs', rules', pat_syns')
            <- zonkTcGblEnv tcg_env
      ; traceTc "Tc10" empty

      --------- Run finalizers --------------
      -- Finalizers must run after constraints are simplified, lest types
      --    might not be complete when using reify (see #12777).
      -- and also after we zonk the first time because we run typed splices
      --    in the zonker which gives rise to the finalisers.
      ; let -- init_tcg_env:
            --   * Remove accumulated bindings, rules and so on from
            --     TcGblEnv.  They are now in ev_binds', binds', etc.
            --   * Add the zonked Ids from the value bindings to tcg_type_env
            --     Up to now these Ids are only in tcl_env's type-envt
            init_tcg_env = tcg_env { tcg_binds     = []
                                   , tcg_ev_binds  = emptyBag
                                   , tcg_imp_specs = []
                                   , tcg_rules     = []
                                   , tcg_fords     = []
                                   , tcg_patsyns   = []
                                   , tcg_type_env  = mergeZonkedTypes (tcg_type_env tcg_env) id_env }
      ; (tcg_env, tcl_env) <- setGblEnv init_tcg_env
                              run_th_modfinalizers
      ; finishTH
      ; traceTc "Tc11" empty

      --------- Deal with the exports ----------
      -- Can't be done earlier, because the export list must "see"
      -- the declarations created by the finalizers
      ; tcg_env <- restoreEnvs (tcg_env, tcl_env) $
                   rnExports explicit_mod_hdr export_ies

      --------- Emit the ':Main.main = runMainIO main' declaration ----------
      -- Do this /after/ rnExports, so that it can consult
      -- the tcg_exports created by rnExports
      ; tcg_env
           <- restoreEnvs (tcg_env, tcl_env) $
              do { (tcg_env, lie) <- captureTopConstraints $
                                     checkMain explicit_mod_hdr export_ies
                 ; ev_binds <- simplifyTop lie
                 ; installForgetMTyCons (tcg_env `addEvBinds` ev_binds) }

      ; failIfErrsM    -- Stop now if if there have been errors
                       -- Continuing is a waste of time; and we may get debug
                       -- warnings when zonking about strangely-typed TyCons!

      ---------- Final zonking ---------------
      -- Zonk the new bindings arising from running the finalisers,
      -- and main. This won't give rise to any more finalisers as you
      -- can't nest finalisers inside finalisers.
      ; (id_env_mf, ev_binds_mf, binds_mf, fords_mf, imp_specs_mf, rules_mf, patsyns_mf)
            <- zonkTcGblEnv tcg_env

      ; let { !final_type_env = mergeZonkedTypes (tcg_type_env tcg_env) id_env_mf
              -- Add the zonked Ids from the value bindings (they were in tcl_env)
              -- Keep the origin of tables used before final zonking. The same
              -- family can already occur in a local signature. A provisional
              -- final-Core check must not replace or remove it.
              -- Force !final_type_env, lest we retain an old reference
              -- to the previous tcg_env

            ; tcg_env' = tcg_env
                          { tcg_type_env  = final_type_env
                          , tcg_binds     = binds'     ++ binds_mf
                          , tcg_ev_binds  = ev_binds' `unionBags` ev_binds_mf
                          , tcg_imp_specs = imp_specs' ++ imp_specs_mf
                          , tcg_rules     = rules'     ++ rules_mf
                          , tcg_fords     = fords'     ++ fords_mf
                          , tcg_patsyns   = pat_syns'  ++ patsyns_mf } } ;

        -- Attach deferred UninterpTableId details now that zonked top-level
        -- value binders are present in tcg_type_env.
      ; tcg_env' <- installForgetMTyCons tcg_env'

        -- The interface also carries the equations of eligible source functions.
        -- See Note [Certifying source equations from Core] in GHC.Tc.Gen.SourceTable.
      ; tcg_env' <- setGblEnv tcg_env' $ do
          checkClosedCallLocalRules tcg_env'
          checkSourceMethodUses tcg_env'
          checkCloseCoUses tcg_env'
          checkAndInstallSourceProofs tcg_env'
      ; failIfErrsM
      ; setGblEnv tcg_env' checkLogicalDatatypes
      ; tables_enabled <- xoptM LangExt.DependentTypes
      ; write_equations <- goptM Opt_WriteSourceEquations
      ; setGblEnv tcg_env' $ do
          let binds = tcg_binds tcg_env'
          local_used_tables <- scs_table_uses <$> readTcRef (tcg_source_check tcg_env')
          let pre_installed = mkNameSet
                [ idName v
                | v <- typeEnvIds (tcg_type_env tcg_env')
                , Just tbl <- [sourceTableId_maybe v]
                , tyConName tbl `elemNameSet` local_used_tables ]
          -- See Note [Desugaring for the final tables] in GHC.Tc.Gen.SourceTable.
          core_of <- shareBindingCore
          (tables, final_maybe_sccs, lost_maybe_owners) <-
            if tables_enabled || write_equations
              then sourceTableTyCons core_of False True binds
              else pure ([], emptyNameSet, emptyNameSet)
          -- Earlier equations can already occur in local proofs. Reject the
          -- module before the ordinary fallback can keep part of the group.
          unless (isEmptyNameSet lost_maybe_owners) $ do
            for_ binds $ \bind ->
              for_ (collectHsBindBinders CollNoDictBinders (unLoc bind)) $ \owner ->
                case lookupTypeEnv (tcg_type_env tcg_env') (idName owner) of
                  Just (AnId fn) | Just table <- sourceTableId_maybe fn
                                , tyConName table `elemNameSet` lost_maybe_owners ->
                    setSrcSpan (nameSrcSpan (idName owner)) (addErr (TcRnNoSourceTable (idName owner)))
                  _ -> pure ()
            failIfErrsM
          -- Keep complete single-column source equations and already-staged
          -- local tables ahead of final-Core equations for the same owner.
          let is_final_table owner = case idDetails owner of
                SourceTableId _ _ FinalCoreSourceTable -> True
                _ -> False
              keep_ahead (owner, table) =
                idName owner `elemNameSet` pre_installed ||
                tyConName table `elemNameSet` final_maybe_sccs ||
                isSimpleNominalTable owner table
              complete_owners = mkNameSet
                [ idName owner
                | pair@(owner, _) <- tables
                , not (is_final_table owner)
                , keep_ahead pair ]
              nominal_owners = if tables_enabled
                then mkNameSet [ idName owner | pair@(owner, _) <- tables, keep_ahead pair ]
                else emptyNameSet
          -- See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
          (cases0, fields) <- if tables_enabled || write_equations
                              then sourceCaseTables core_of nominal_owners binds
                              else pure ([], [])
          -- Keep the existing ordinary certificates when both checkers
          -- accept the same owner. Enumeration cases retain executable origin,
          -- while complete source equations stay ahead of final-Core ones.
          let cases = filter (\(owner, _) ->
                not (is_final_table owner && idName owner `elemNameSet` complete_owners)) cases0
              case_owners = mkNameSet (map (idName . fst) cases)
              new_tables = filter (\(owner, _) -> not (idName owner `elemNameSet` case_owners)) tables
              all_table_owners = mkNameSet (map (idName . fst) new_tables) `unionNameSet` case_owners
          with_fields0 <- if null fields then getGblEnv else fst <$> addTyConsToGblEnv fields
          with_fields <- pruneUnusedIndexedLookups with_fields0
          let installed = typeEnvIds (tcg_type_env with_fields)
              dfun_method_targets = mkNameSet
                [ target | fun <- installed, (_, target) <- Id.sourceMethodAliases fun ]
              early_closures = earlyIndexedLookups with_fields
              early_closure_owners = mkNameSet (map (idName . fst) early_closures)
              early_nominal = early_closures ++
                [(fun, table) | fun <- installed
                              , not (idName fun `elemNameSet` early_closure_owners)
                              , not (idName fun `elemNameSet` all_table_owners)
                              , Just table <- [case idDetails fun of
                                                 SourceTableId _ tbl NominalSourceTable -> Just tbl
                                                 CheckedClosureSourceTableId _ tbl _    -> Just tbl
                                                 _                                      -> Nothing]
                              , tyConName table `elemNameSet` local_used_tables
                                || idName fun `elemNameSet` dfun_method_targets
                                || isNominalStructuralSource fun
                                || isLargeElimTable table
                                || sourceMapperType (idType fun)]
              early_nominal_owners = mkNameSet (map (idName . fst) early_nominal)
              -- Strip any early build-dependency table that final_exports
              -- declined to republish (for example because of a later local
              -- rule on build) and that no local type used.
              stale_early_closures =
                [ setIdDetails fun VanillaId
                | fun <- installed
                , not (idName fun `elemNameSet` early_closure_owners)
                , not (idName fun `elemNameSet` all_table_owners)
                , not (idName fun `elemNameSet` early_nominal_owners)
                , CheckedClosureSourceTableId{} <- [idDetails fun] ]
          setGblEnv with_fields $ do
            checkLocalRetainedWitnessExports with_fields installed
            checkLocalIndexedLookupExports with_fields
            failIfErrsM
            env_clean <- if null stale_early_closures
                           then getGblEnv
                           else tcExtendGlobalValEnv stale_early_closures getGblEnv
            env0 <- setGblEnv env_clean $ installSourceTables (early_nominal ++ new_tables ++ cases)
            env_u <- installUninterpEquationTables True env0
            env <- if (tables_enabled || write_equations) && not (null (tcg_insts env_u))
              then setGblEnv env_u $ do
                defer_on <- or <$> sequence
                  [ goptM Opt_DeferTypeErrors
                  , goptM Opt_DeferTypedHoles
                  , goptM Opt_DeferOutOfScopeVariables ]
                if defer_on
                  then pure env_u
                  else do
                    let inst_binds = instanceRelevantBinds (tcg_insts env_u) (tcg_binds env_u)
                    (def_map, _) <- tryTcDiscardingErrs (pure (emptyNameEnv, emptyNameEnv))
                                      (opportunisticOpenDefinitions (tcg_ev_binds env_u) inst_binds)
                    (m_binds, m_tables, m_dfuns) <- certifyLocalInstanceMethods env_u inst_binds (nonDetNameEnvElts def_map)
                    if null m_dfuns
                      then pure env_u
                      else do
                        env1 <- installSourceTables m_tables
                        for_ m_dfuns $ \(_, m_pairs) -> for_ m_pairs $ \(_, target) ->
                          keepAlive (idName target)
                        let upd_dfuns =
                              [ let cur = case lookupTypeEnv (tcg_type_env env1) (idName dfun) of
                                      Just (AnId existing) -> existing
                                      _                    -> dfun
                                in addSourceMethods cur m_pairs
                              | (dfun, m_pairs) <- m_dfuns ]
                        env2 <- setGblEnv env1 (tcExtendGlobalValEnv upd_dfuns getGblEnv)
                        pure (env2 { tcg_binds = tcg_binds env2 ++ m_binds })
              else pure env_u
            installSourceMethods (\sel -> tables_enabled || (write_equations && sourceMapSelector sel)) env }

-- | Publish checked equations on @M.U:f@ for functions that lack a @T:f@ table
-- because an equation calls an uncertified helper. See entry L2 in
-- docs/dependent-haskell/IMPLEMENTATION-NOTES.md.
installUninterpEquationTables :: Bool -> TcGblEnv -> TcM TcGblEnv
installUninterpEquationTables final_exports env = setGblEnv env $ do
  pairs <- uninterpEquationTables final_exports getOrCreateUninterpretedTyCon (tcg_binds env)
  env0 <- installForgetMTyCons env
  if null pairs
    then pure env0
    else do
      let tcs    = map snd pairs
          owners = map fst pairs
          tc_nms = mkNameSet (map tyConName tcs)
          -- Replace any prior equation-less U:f entry in tcg_tcs before adding
          -- the equation-bearing TyCon so mg_tcs and the interface stay in sync.
          env0'  = env0 { tcg_tcs = filter (\tc -> not (tyConName tc `elemNameSet` tc_nms))
                                           (tcg_tcs env0) }
      env1 <- setGblEnv env0' (fst <$> addTyConsToGblEnv tcs)
      setGblEnv env1 $ tcExtendGlobalValEnv owners getGblEnv

-- | Publish only checked method aliases that user rules cannot replace.
-- See Note [Certifying a source method alias] in GHC.Tc.TyCl.Instance.
installSourceMethods :: (Id -> Bool) -> TcGblEnv -> TcM TcGblEnv
installSourceMethods wanted env
  | null (tcg_insts env) = pure env
  | otherwise = case checkedSourceMethods wanted env of
      [] -> pure env
      methods -> setGblEnv env $ do
        let literals = [() | (_, fields) <- methods, (_, _, SourceLiteralMethod{}) <- fields]
        -- Load the workers before collecting rules from their interfaces.
        mb_workers <- if null literals then pure (Just []) else sourceLiteralWorkers
        rules <- visibleSourceMethodRules env
        unloaded <- unloadedSourceRuleHeads env
        let local_rules = sourceRuleOwners (tcg_rules env)
            plain v = not (idName v `elemNameSet` local_rules
                           || idName v `elemNameSet` unloaded
                           || hasSourceMethodRule rules v)
            workers_ok = maybe False (all plain) mb_workers
            plain_at (v, first) = not (idName v `elemNameSet` sourceRuleOwnersAt first (tcg_rules env)
                                       || idName v `elemNameSet` unloaded
                                       || hasSourceMethodRuleAt rules first v)
            checked = [(dfun, pairs, literal) | (dfun, fields) <- methods, plain dfun
                      , let pairs = [(sel, target) | (sel, meth, SourceMethodAlias target) <- fields
                                                 , all plain [sel, meth, target]]
                            literal = listToMaybe [(sel, z, s) | (sel, meth, SourceLiteralMethod z s ops) <- fields
                                      , workers_ok, plain meth, plain_at (sel, Just (tyConName (dataConTyCon z))), all plain_at ops]
                      , not (null pairs) || isJust literal]
        for_ checked $ \(_, pairs, _) -> for_ pairs $ \(_, target) ->
          when (nameIsLocalOrFrom (tcg_semantic_mod env) (idName target)) $
            keepAlive (idName target)
        let current_dfun d = case lookupTypeEnv (tcg_type_env env) (idName d) of
              Just (AnId existing) -> existing
              _                    -> d
        tcExtendGlobalValEnv [setSourceLiteralCons (addSourceMethods (current_dfun dfun) pairs) literal
                             | (dfun, pairs, literal) <- checked] getGblEnv

{- Note [Source table dependency closure]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A source equation can call another certified function. Its family RHS keeps
that function's family identity. Recover the transitive term owners before
checking rules. A rule on any owner invalidates the caller's certificate.
Keep each local callee alive so its Id remains available to importers.
An unused runtime function needs no certificate and produces no rule error.
-}

-- | Add the families and their axioms to the module interface. A local use
-- may already have required the family before we finished checking the module.
-- See Note [Source table dependency closure].
installSourceTables :: [(Id, TyCon)] -> TcM TcGblEnv
installSourceTables [] = getGblEnv
installSourceTables tables = do
    env <- getGblEnv
    let types = tcg_type_env env
        new_tables = [tc | (_, tc) <- tables, isNothing (lookupTypeEnv types (tyConName tc))]
        prepare (fun, candidate) =
          let table = case lookupTypeEnv types (tyConName candidate) of
                        Just (ATyCon installed) -> installed
                        _ -> candidate
              owner = case lookupTypeEnv types (idName fun) of
                        Just (AnId existing) -> existing
                        _ -> fun
              closure_helpers = case idDetails owner of
                        CheckedClosureSourceTableId _ _ hs -> Just hs
                        _ -> case idDetails fun of
                               CheckedClosureSourceTableId _ _ hs -> Just hs
                               _ -> Nothing
              ordinary = case idDetails owner of
                           SourceTableId {} -> setIdDetails owner VanillaId
                           CheckedClosureSourceTableId {} -> setIdDetails owner VanillaId
                           _ -> owner
              origin = case idDetails owner of
                         SourceTableId _ _ prior -> prior
                         _ -> case idDetails fun of
                                SourceTableId _ _ proposed -> proposed
                                _ -> NominalSourceTable
              target_details = case closure_helpers of
                         Just hs -> CheckedClosureSourceTableId (idName fun) table hs
                         Nothing -> SourceTableId (idName fun) table origin
          in (ordinary, table, origin, target_details)
        prepared = map prepare tables
        candidates = [setIdDetails fun details
                     | (fun, _, _, details) <- prepared]
    -- Make all checked owners available while recovering the dependency closure.
    tcExtendGlobalValEnv candidates $ do
      dependencies <- mapM (\(_, table, _, _) -> sourceTableDependencies table) prepared
      -- Dependency lookup can load interfaces that contain rules.
      rewriting <- goptM Opt_EnableRewriteRules
      units <- hsc_units <$> getTopEnv
      visible <- if rewriting then Just <$> visibleSourceMethodRules env else pure Nothing
      unloaded <- if rewriting then unloadedSourceRuleHeads env else pure emptyNameSet
      used <- scs_table_uses <$> readTcRef (tcg_source_check env)
      ruled <- unverifiedLocalRuleOwners env Nothing (tcg_rules env)
      local_defs_ref <- newTcRef Nothing
      let get_local_defs = do
            cached <- readTcRef local_defs_ref
            case cached of
              Just defs -> pure defs
              Nothing   -> do
                defs <- desugarLocalDefsForRuleCheck env
                updTcRef local_defs_ref (const (Just defs))
                pure defs
          changed fun
            | finalCoreMapperOwner fun = case visible of
                Nothing  -> pure False
                Just vis -> case finalCoreRuleConflict units vis unloaded ruled fun of
                  Nothing -> pure False
                  Just _  -> do
                    local_defs <- get_local_defs
                    isJust <$> finalCoreRuleConflictM units vis unloaded local_defs ruled fun
            | idName fun `elemNameSet` ruled || idName fun `elemNameSet` unloaded = pure True
            | otherwise = case visible of
                Nothing -> pure False
                Just vis
                  | not (hasSourceMethodRule vis fun) -> pure False
                  | otherwise -> do
                      local_defs <- get_local_defs
                      hasUnverifiedSourceMethodRule units vis unloaded local_defs ruled fun
          find_bad [] = pure Nothing
          find_bad (v : vs) = do
            bad <- changed v
            if bad then pure (Just v) else find_bad vs
      maybe_continuations <- xoptM LangExt.DependentTypes
      checked_ids <- forM (zip prepared dependencies) $ \((fun, table, origin, target_details), callees) -> do
        let name = idName fun
            reject diagnostic = do
              when (tyConName table `elemNameSet` used) $
                setSrcSpan (nameSrcSpan name) (addErr diagnostic)
              pure fun
        case callees of
          Nothing -> reject (TcRnNoSourceTable name)
          Just deps -> do
            let check_list = case origin of
                  FinalCoreSourceTable -> deps
                  NominalSourceTable | not rewriting, isStructuralSourceTable table -> deps
                  _ -> fun : deps
            mb_bad <- find_bad check_list
            case mb_bad of
              Just bad -> reject (TcRnRetainedQuantificationError (RetainedSourceRule (idName bad)))
              Nothing -> do
                for_ (fun : deps) $ \callee ->
                  when (nameIsLocalOrFrom (tcg_semantic_mod env) (idName callee)) $
                    keepAlive (idName callee)
                pure $ case idDetails fun of
                  VanillaId -> setIdDetails fun target_details
                  _ -> fun
      let candidate_tables = [tbl | (_, tbl, _, _) <- prepared]
          table_companions = map sourceTableCompanions candidate_tables
          companions = concat table_companions
          checked_tables = [tyConName tbl | (tbl, fn) <- zip candidate_tables checked_ids
                                          , isJust (sourceTableId_maybe fn)]
          checked_names = mkNameSet (map tyConName companions ++ checked_tables)
          rejected_maybe_sccs = mkNameSet
            [ tyConName tc | maybe_continuations
                           , any isMaybeResultCompanion companions || any isMaybeResultCompanion (tcg_tcs env)
                           , group <- maybeResultSourceSccs candidate_tables
                           , any (not . (`elemNameSet` checked_names) . tyConName) group
                           , tc <- group ]
      ids <- if isEmptyNameSet rejected_maybe_sccs
        then pure checked_ids
        else forM (zip prepared checked_ids) $ \((fun, tbl, _, _), checked_fun) ->
          if tyConName tbl `elemNameSet` rejected_maybe_sccs
            then do
              when (isJust (lookupTypeEnv types (tyConName tbl))) $
                setSrcSpan (nameSrcSpan (idName fun)) (addErr (TcRnNoSourceTable (idName fun)))
              pure fun
            else pure checked_fun
      let accepted = mkNameSet
            [ tyConName tbl
            | ((_, tbl, _, _), fn') <- zip prepared ids
            , isJust (sourceTableId_maybe fn') ]
          existing_new_set = mkNameSet (map tyConName new_tables)
          accepted_guards =
            [ g
            | (comps, fn') <- zip table_companions ids
            , isJust (sourceTableId_maybe fn')
            , g <- comps
            , nameIsLocalOrFrom (tcg_semantic_mod env) (tyConName g)
            , not (tyConName g `elemNameSet` existing_new_set)
            , isNothing (lookupTypeEnv (tcg_type_env env) (tyConName g)) ]
          accepted_new_tables = [tc | tc <- new_tables, tyConName tc `elemNameSet` accepted] ++ accepted_guards
      clearCheckedSourceUseCache env
      tcExtendGlobalValEnv ids $
        if null accepted_new_tables then getGblEnv else fst <$> addTyConsToGblEnv accepted_new_tables

-- | Check only the bindings in the declaration group that is now in scope.
sourceTablesFor :: Bool -> NameSet -> TcGblEnv -> TcM ([(Id, TyCon)], NameSet)
sourceTablesFor structural names env = do
    (tables, maybe_members, _) <- sourceTableTyCons bindingCore structural False (filter requested (tcg_binds env))
    pure (tables, maybe_members)
  where
    requested bind = any ((`elemNameSet` names) . idName)
                         (collectHsBindBinders CollNoDictBinders (unLoc bind))

{- Note [Early constructor mapper equations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A dependent type can need the equations of a local mapper. Schedule
the signed worker in the ordinary value dependency order. After the
group's constraints are solved, check its desugared body with the
existing constructor-case checker. Keep the actual callback binder and
the checked identities of constructor fields and recursive calls.

An empty declaration splice also makes a solved worker available to
later declarations. The local observer checks for pending typed
splices before zonking. The mapper pass checks only the current group's
mapping signature. It adds no table when the checked body fails.

The table has ordinary nominal source authority. Its uses record the
same rule dependencies as a table published at module finish. A later
rule can invalidate an unused early table as well. Pass early mapper
owners back to installSourceTables before writing the interface, so
the final rule environment can withdraw that authority.
-}

{- Note [Ordinary callers of indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An early batch checks the ordinary owners first. Then it checks the
mapper and closure candidates. An ordinary owner can call an owner of
the same batch that gets a closure table:

  shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
  shiftRepl :: Nat -> Repl -> Repl
  shiftRepl c (Repl a e) = Repl (shiftTm c a) (shiftTm c e)

When the ordinary pass checks shiftRepl, T:shiftTm does not exist yet.
So shiftRepl gets no table, and a later batch cannot use shiftRepl in
its own tables.

callerTables therefore repeats two steps until a round adds no table:

  1. Check again each owner of the batch that has no table and that uses
     an owner with a table of the last round. The DefUses of the renamer
     give the uses.
  2. Check again each closure candidate that has no table and that uses
     an owner with a table of the last round or of step 1.

Each round sees the tables of the earlier rounds in its environment. The
caller installs all tables once. pruneUnusedIndexedLookups (in
GHC.Tc.Gen.SourceClosure) keeps an early closure table that a used table
calls, also when the caller is an ordinary table such as T:shiftRepl.

Each round that continues adds at least one table, and the batch has a
finite set of owners, so the loop stops.
The rounds check the owners in the order of the bindings, so the result
is deterministic.

A round uses the same checks as the first round (Note [Certifying source
equations from Core] in GHC.Tc.Gen.SourceTable). A U: family comes only
from installUninterpEquationTables after the batch, and a T: row does not
mention a U: head. So no published row keeps a U: head.
-}

-- | Check the requested constructor cases after solving their value group.
-- See Note [Early constructor mapper equations].
sourceTablesWithMappers :: Bool -> NameSet -> Bag EvBind -> TcGblEnv
                        -> TcM ([(Id, TyCon)], [TyCon], [Id])
sourceTablesWithMappers structural names evidence env = do
    (ordinary, _) <- sourceTablesFor structural names env
    let ordinary_owners = mkNameSet (map (idName . fst) ordinary)
        ordinary_ids = [ case idDetails fn of
                           VanillaId -> setIdDetails fn (SourceTableId (idName fn) tbl NominalSourceTable)
                           _         -> fn
                       | (fn, tbl) <- ordinary ]
        ord_guards = [g | (_, tc) <- ordinary
                        , g <- sourceTableCompanions tc
                        , isNothing (lookupTypeEnv (tcg_type_env env) (tyConName g))]
        new_ord_tcs = [tc | (_, tc) <- ordinary
                          , isNothing (lookupTypeEnv (tcg_type_env env) (tyConName tc))] ++ ord_guards
        in_group = [owner | bind <- tcg_binds env
                          , owner <- collectHsBindBinders CollNoDictBinders (unLoc bind)
                          , idName owner `elemNameSet` names
                          , not (idName owner `elemNameSet` ordinary_owners)]
    tcExtendGlobalValEnv ordinary_ids $ do
      env1 <- if null new_ord_tcs then getGblEnv else fst <$> addTyConsToGblEnv new_ord_tcs
      setGblEnv env1 $ do
        mapper_cands <- fmap catMaybes $ forM in_group $ \owner -> do
          ty <- liftZonkM (zonkTcType (idType owner))
          pure (owner <$ guard (sourceMapperType ty))
        mappers <- forM mapper_cands $ \owner ->
          tryTcDiscardingErrs (pure Nothing) $ do
            let name = idName owner
            (definitions, _) <- localOpenDefinitions [(name, nameSrcSpan name)]
                                  (tcg_ev_binds env `unionBags` evidence) (tcg_binds env)
            case lookupNameEnv definitions name of
              Just (actual, rhs) | actual == owner -> sourceMapperTable actual rhs
              _ -> pure Nothing
        let mapper_done = mkNameSet [idName v | Just (v, _) <- mappers]
            mapper_ids = [setIdDetails fn (SourceTableId (idName fn) tbl NominalSourceTable)
                         | Just (fn, tbl) <- mappers]
            mapper_tcs = [tc | Just (_, tc) <- mappers
                             , isNothing (lookupTypeEnv (tcg_type_env env1) (tyConName tc))]
        tcExtendGlobalValEnv mapper_ids $ do
          env2 <- if null mapper_tcs then getGblEnv else fst <$> addTyConsToGblEnv mapper_tcs
          setGblEnv env2 $ do
            closure_cands <- fmap catMaybes $ forM in_group $ \owner ->
              if idName owner `elemNameSet` mapper_done
                then pure Nothing
                else do
                  ty <- liftZonkM (zonkTcType (idType owner))
                  pure (owner <$ guard (earlyClosureCandidateType ty))
            (closures, companions, helpers, definitions) <-
              if null closure_cands
                then pure ([], [], [], emptyNameEnv)
                else tryTcDiscardingErrs (pure ([], [], [], emptyNameEnv)) $ do
                  let demands = [(idName owner, nameSrcSpan (idName owner)) | owner <- closure_cands]
                  checkLocalOpenDeferrals demands
                  (definitions, _) <- localOpenDefinitions demands
                                        (tcg_ev_binds env `unionBags` evidence) (tcg_binds env)
                  (cls, comps, hs) <- sourceEarlyClosureTables closure_cands definitions
                  pure (cls, comps, hs, definitions)
            let later_tables = catMaybes mappers ++ closures
            -- See Note [Ordinary callers of indexed tables].
            callerTables structural (tcg_dus env) in_group closure_cands definitions
              (mkNameSet (map (idName . fst) later_tables))
              (ordinary ++ later_tables, ord_guards ++ companions, helpers)

-- | Check again the batch owners that call a table of a later stage.
-- See Note [Ordinary callers of indexed tables].
callerTables :: Bool -> DefUses -> [Id] -> [Id] -> NameEnv (Id, CoreExpr) -> NameSet
             -> ([(Id, TyCon)], [TyCon], [Id]) -> TcM ([(Id, TyCon)], [TyCon], [Id])
callerTables structural dus owners closure_cands definitions = go
  where
    uses_of name = unionNameSets [uses | (Just defs, uses) <- fromOL dus, name `elemNameSet` defs]
    go new_names acc@(tables, companions, helpers)
      | isEmptyNameSet new_names = pure acc
      | otherwise = do
          env0 <- getGblEnv
          let done = mkNameSet (map (idName . fst) tables)
              calls_new owner = not (idName owner `elemNameSet` done) &&
                                uses_of (idName owner) `intersectsNameSet` new_names
              new_ids = [ case idDetails fn of
                            VanillaId -> setIdDetails fn (SourceTableId (idName fn) tc NominalSourceTable)
                            _         -> fn
                        | (fn, tc) <- tables, idName fn `elemNameSet` new_names ]
              new_tcs = [ tc | tc <- [tc | (fn, tc) <- tables, idName fn `elemNameSet` new_names] ++ companions
                             , isNothing (lookupTypeEnv (tcg_type_env env0) (tyConName tc)) ]
              -- A helper can own a table of this batch. Its table Id comes
              -- last, so the environment keeps the table.
              new_helpers = [ h | h <- helpers, not (idName h `elemNameSet` done)
                                , isNothing (lookupTypeEnv (tcg_type_env env0) (idName h)) ]
              ord_names = mkNameSet [idName o | o <- owners, calls_new o]
          tcExtendGlobalValEnv (new_helpers ++ new_ids) $ do
            env1 <- if null new_tcs then getGblEnv else fst <$> addTyConsToGblEnv new_tcs
            setGblEnv env1 $ do
              (ordinary, _) <- if isEmptyNameSet ord_names then pure ([], emptyNameSet)
                               else sourceTablesFor structural ord_names env1
              let ord_new = mkNameSet (map (idName . fst) ordinary)
                  ord_ids = [ case idDetails fn of
                                VanillaId -> setIdDetails fn (SourceTableId (idName fn) tbl NominalSourceTable)
                                _         -> fn
                            | (fn, tbl) <- ordinary ]
                  ord_guards = [g | (_, tc) <- ordinary
                                  , g <- sourceTableCompanions tc
                                  , isNothing (lookupTypeEnv (tcg_type_env env1) (tyConName g))]
                  ord_tcs = [tc | (_, tc) <- ordinary
                                , isNothing (lookupTypeEnv (tcg_type_env env1) (tyConName tc))] ++ ord_guards
                  done' = done `unionNameSet` ord_new
                  cands = [ c | c <- closure_cands, not (idName c `elemNameSet` done')
                              , uses_of (idName c) `intersectsNameSet` (new_names `unionNameSet` ord_new) ]
              (closures, comps, hs) <- if null cands then pure ([], [], []) else
                tcExtendGlobalValEnv ord_ids $ do
                  env2 <- if null ord_tcs then getGblEnv else fst <$> addTyConsToGblEnv ord_tcs
                  setGblEnv env2 $ tryTcDiscardingErrs (pure ([], [], [])) $
                    sourceEarlyClosureTables cands definitions
              let added = ordinary ++ closures
              go (mkNameSet (map (idName . fst) added))
                 (tables ++ added, companions ++ ord_guards ++ comps, helpers ++ hs)

installEarlyTables :: ([(Id, TyCon)], [TyCon], [Id]) -> TcM TcGblEnv
installEarlyTables (tables, companions, helpers) = do
    env0 <- getGblEnv
    let missing_helpers = [h | h <- helpers, isNothing (lookupTypeEnv (tcg_type_env env0) (idName h))]
        missing_companions = [tc | tc <- companions, not (isMaybeResultCompanion tc || isWitnessCompanion tc),
                                   isNothing (lookupTypeEnv (tcg_type_env env0) (tyConName tc))]
    tcExtendGlobalValEnv missing_helpers $ do
      env1 <- if null missing_companions then getGblEnv else fst <$> addTyConsToGblEnv missing_companions
      setGblEnv env1 (installSourceTables tables)

-- | Merge the finalised types and retain a source table already attached to
-- its exact owner. A local signature can already use the table's equations.
mergeZonkedTypes :: TypeEnv -> TypeEnv -> TypeEnv
mergeZonkedTypes original zonked = original `plusTypeEnv` mapNameEnv restore zonked
  where
    restore (AnId fun) = AnId (restoreSourceTableId original fun)
    restore thing = thing

zonkTcGblEnv :: TcGblEnv
             -> TcM (TypeEnv, Bag EvBind, LHsBinds GhcTc,
                       [LForeignDecl GhcTc], [LTcSpecPrag], [LRuleDecl GhcTc], [PatSyn])
zonkTcGblEnv tcg_env@(TcGblEnv { tcg_binds     = binds
                               , tcg_ev_binds  = ev_binds
                               , tcg_imp_specs = imp_specs
                               , tcg_rules     = rules
                               , tcg_fords     = fords
                               , tcg_patsyns   = pat_syns })
  = {-# SCC "zonkTopDecls" #-}
    setGblEnv tcg_env $ -- This sets the GlobalRdrEnv which is used when rendering
                        --   error messages during zonking (notably levity errors)
    zonkTopDecls ev_binds binds rules imp_specs fords pat_syns

-- | Runs TH finalizers and renames and typechecks the top-level declarations
-- that they could introduce.
run_th_modfinalizers :: TcM (TcGblEnv, TcLclEnv)
run_th_modfinalizers = do
  th_modfinalizers_var <- fmap tcg_th_modfinalizers getGblEnv
  th_modfinalizers <- readTcRef th_modfinalizers_var
  if null th_modfinalizers
  then getEnvs
  else do
    writeTcRef th_modfinalizers_var []
    let run_finalizer (lcl_env, f) =
            restoreLclEnv lcl_env (runRemoteModFinalizers f)

    (_, lie_th) <- captureTopConstraints $
                   mapM_ run_finalizer th_modfinalizers

      -- Finalizers can add top-level declarations with addTopDecls, so
      -- we have to run tc_rn_src_decls to get them
    (tcg_env, tcl_env, lie_top_decls) <- tc_rn_src_decls (\_ -> pure ()) []

    restoreEnvs (tcg_env, tcl_env) $ do
      -- Subsequent rounds of finalizers run after any new constraints are
      -- simplified, or some types might not be complete when using reify
      -- (see #12777).
      new_ev_binds <- {-# SCC "simplifyTop2" #-}
                      simplifyTop (lie_th `andWC` lie_top_decls)
      tcg_env' <- installForgetMTyCons =<< getGblEnv
      setGblEnv tcg_env' $ addTopEvBinds new_ev_binds run_th_modfinalizers
        -- addTopDecls can add declarations which add new finalizers.

-- | Check that GHC can check the logical declarations of this module.
-- See Note [Checking logical module definitions] in GHC.Core.Termination.
checkLogicalModuleSource :: HscEnv -> HscSource -> Bool -> [LHsDecl GhcPs] -> TcM ()
checkLogicalModuleSource hsc_env hsc_src trusted decls = do
  logical <- xoptM LangExt.Logical
  logical_data <- xoptM LangExt.LogicalData
  logical_types <- xoptM LangExt.LogicalTypes
  let marked = logical || any has_logical_mode decls
  when (logical || logical_data) $
    unless (logical_types && (not logical || logical_data)) $
      logicalModuleError (text "Logical requires LogicalData and LogicalData requires LogicalTypes.")
  when (marked || logical_data) $
    when (hsc_src /= HsSrcFile || trusted || has_plugins) $
      logicalModuleError (text "Logical declarations require source definitions. Their module cannot use plugins or TRUSTED.")
  when marked $ do
    deferred <- or <$> mapM goptM
      [Opt_DeferTypeErrors, Opt_DeferTypedHoles, Opt_DeferOutOfScopeVariables]
    staged <- or <$> mapM xoptM
      [LangExt.TemplateHaskell, LangExt.TemplateHaskellQuotes, LangExt.QuasiQuotes]
    when (deferred || staged) $
      logicalModuleError (text "A module with logical declarations does not support staging or deferred errors.")
  where
    has_logical_mode decl = case unLoc decl of
      SigD _ (TypeSig (_, modes) _ _ _) -> any (is_logical_mode . unLoc) modes
      _                                 -> False
    is_logical_mode mode = case mode of
      HsModifier _ (L _ (HsTyVar _ NotPromoted (L _ (Unqual occ)))) -> occNameFS occ == fsLit "L"
      _                                                             -> False

    plugins = hsc_plugins hsc_env
    has_plugins = not (null (loadedPlugins plugins) && null (staticPlugins plugins)
                       && null (externalPlugins plugins) && null (pluginModNames (hsc_dflags hsc_env)))

-- | Require complete signatures for checked logical definitions.
checkLogicalSignatures :: HsGroup GhcRn -> TcM ()
checkLogicalSignatures HsGroup{hs_valds = vals@(XValBindsLR (HsVBG _ sigs))} = do
  env <- getGblEnv
  dflags <- getDynFlags
  is_logical <- liftIO (logicalDeclarations dflags env)
  let definitions = filter is_logical (collectHsValBinders CollNoDictBinders vals)
      type_sigs = [(loc, names, sig) | L loc (TypeSig _ _ names sig) <- sigs]
      typed = mkNameSet [unLoc name | (_, names, _) <- type_sigs, name <- names]
  for_ (take 1 definitions) $ \name ->
    when (isInteractiveModule (tcg_mod env)) $ setSrcSpan (nameSrcSpan name) $
      logicalModuleError (text "Logical declarations require a source module.")
  for_ definitions $ \name ->
    unless (name `elemNameSet` typed) $
      setSrcSpan (nameSrcSpan name) $
        logicalModuleError (text "A logical declaration requires a complete signature for" <+> quotes (ppr name) <> dot)
  for_ type_sigs $ \(loc, names, sig) ->
    when (any (is_logical . unLoc) names) $
      setSrcSpanA loc $
        unless (complete_signature sig) $
          logicalModuleError (text "A logical declaration requires a complete signature. Only leading visible foreach binders are supported here.")
  where
    complete_signature (HsWC { hswc_ext = [], hswc_body = L _ sig })
      | HsSig{sig_bndrs = HsOuterImplicit{}, sig_body = body} <- sig
      = hsTypeHasNoAnonWildcards body
        && (pointwise_signature body || proof_signature body || indexed_signature body
            || not (contains_quantifier body))
    complete_signature _ = False

    -- Defer this shape to the typed projection check. The binder mode and
    -- proof application must satisfy Note [Exported pointwise projections]
    -- in GHC.HsToCore.
    pointwise_signature body
      | HsForEachTy (_, Left {}) [_] result <- unLoc (ignoreParens body)
      = equality_head result
      | otherwise = False

    -- Admit the surface spine for type checking. The typed proof shape and
    -- its premises are checked by Note [Logical equality premises]
    -- in GHC.Core.Termination.
    proof_signature body
      | HsForEachTy (_, Left {}) (_ : _) result <- unLoc (ignoreParens body)
      = proof_arrow result
      | otherwise = False

    proof_arrow body
      | HsForEachTy (_, Left {}) (_ : _) result <- unLoc (ignoreParens body)
      = proof_arrow result
      | HsFunTy _ _ premise result <- unLoc (ignoreParens body)
      = equality_head premise && not (contains_quantifier result)
      | otherwise = False

    -- This only admits syntax for type checking. The mandatory body check
    -- checks the modes, formations and all value evidence.
    -- See Note [Checked indexed decisions] in GHC.Core.Termination.
    indexed_signature body
      | HsForEachTy (_, Left {}) binders@(_ : _) result <- unLoc (ignoreParens body)
      = all (not . contains_quantifier) binders
        && (indexed_signature result || not (contains_quantifier result))
      | otherwise = False

    equality_head ty
      | Just (L _ (WithUserRdr _ name)) <- hsTyGetAppHead_maybe ty
      = nameOccName name == mkTcOcc ":~:"
        && nameModule_maybe name == Just gHC_INTERNAL_DATA_TYPE_EQUALITY
      | otherwise = False

    contains_quantifier :: Data a => a -> Bool
    contains_quantifier x = case cast x :: Maybe (HsType GhcRn) of
      Just HsForAllTy{}  -> True
      Just HsForEachTy{} -> True
      _                 -> or (gmapQ contains_quantifier x)
checkLogicalSignatures _ =
  logicalModuleError (text "Cannot identify source declarations for Logical.")

-- | Check datatype formation independently of uses in logical definitions.
checkLogicalDatatypes :: TcM ()
checkLogicalDatatypes = do
  enabled <- xoptM LangExt.LogicalData
  when enabled $ do
    env <- getGblEnv
    programmatic <- readTcRef (tcg_programmatic env)
    trusted_tcs <- readTcRef (tcg_trusted_tcs env)
    fam_envs <- tcGetFamInstEnvs
    for_ (tcg_tcs env) $ \tc ->
      when (isAlgDataTyCon tc && not (tyConName tc `elemNameSet` programmatic)) $
        setSrcSpan (nameSrcSpan (tyConName tc)) $
          checkLogicalDomain fam_envs (trusted_tcs `unionNameSet` programmatic)
            (mkTyConApp tc (mkTyVarTys (tyConTyVars tc)))

checkLogicalDomain :: FamInstEnvs -> NameSet -> Type -> TcM ()
checkLogicalDomain fam_envs trusted_tcs ty =
  case checkLogicalDomainType fam_envs trusted_tcs ty of
    Right () -> pure ()
    Left err -> failWithTc (TcRnLogicalArrowRestriction (LogicalArrowSoundness err))

logicalModuleError :: SDoc -> TcM a
logicalModuleError = failWithTc . TcRnLogicalModuleRestriction

tc_rn_src_decls :: (HsGroup GhcRn -> TcM ())   -- What to do with the renamed declarations
                -> [LHsDecl GhcPs]
                -> TcM (TcGblEnv, TcLclEnv, WantedConstraints)
-- Loops around dealing with each top level inter-splice group
-- in turn, until it's dealt with the entire module
-- Never emits constraints; calls captureTopConstraints internally
tc_rn_src_decls renamed ds
 = {-# SCC "tc_rn_src_decls" #-}
   do { (first_group, group_tail) <- findSplice ds
                -- If ds is [] we get ([], Nothing)

        -- Deal with decls up to, but not including, the first splice
      ; experimental <- xoptM LangExt.DependentTypes
      ; local_demands <- if experimental then Just <$> newTcRef [] else pure Nothing
      ; (tcg_env, rn_decls) <- updGblEnv (\env -> env { tcg_local_open_demands = local_demands }) $
                              rnTopSrcDecls first_group
                -- rnTopSrcDecls fails if there are any errors

      ; whenXOptM LangExt.LogicalTypes $
          setGblEnv tcg_env $ checkLogicalSignatures rn_decls
      ; traceRn "tc_rn_src_decls 77" empty
        -- Get TH-generated top-level declarations and make sure they don't
        -- contain any splices since we don't handle that at the moment
        --
        -- The plumbing here is a bit odd: see #10853
      ; th_topdecls_var <- fmap tcg_th_topdecls getGblEnv
      ; th_ds <- readTcRef th_topdecls_var
      ; writeTcRef th_topdecls_var []

      ; (tcg_env, rn_decls) <-
            if null th_ds
            then return (tcg_env, rn_decls)
            else do { (th_group, th_group_tail) <- findSplice th_ds
                    ; case th_group_tail of
                        { Nothing -> return ()
                        ; Just (SpliceDecl _ (L loc _) _, _) ->
                            setSrcSpanA loc $ addErr $
                            TcRnTHError $ AddTopDeclsError
                              AddTopDeclsUnexpectedDeclarationSplice
                        }
                      -- Rename TH-generated top-level declarations
                    ; (tcg_env, th_rn_decls) <- setGblEnv tcg_env
                       $ rnTopSrcDecls th_group

                      -- Dump generated top-level declarations
                    ; let msg = "top-level declarations added with 'addTopDecls'"
                    ; traceSplice
                        $ SpliceInfo { spliceDescription = msg
                                     , spliceIsDecl    = True
                                     , spliceSource    = Nothing
                                     , spliceGenerated = ppr th_rn_decls }
                    ; return (tcg_env, appendGroups rn_decls th_rn_decls)
                    }

      -- Type check all declarations
      -- NB: set the env **before** captureTopConstraints so that error messages
      -- get reported w.r.t. the right GlobalRdrEnv. It is for this reason that
      -- the captureTopConstraints must go here, not in tcRnSrcDecls.
      ; traceRn "about to typechecke decls" (ppr rn_decls)
      ; setGblEnv tcg_env (renamed rn_decls)
      ; demands <- maybe (pure []) (fmap reverse . readTcRef) local_demands
      ; ((tcg_env, tcl_env), lie1) <- setGblEnv (tcg_env { tcg_local_open_demands = Nothing }) $
                                      captureTopConstraints $
                                      tcTopSrcDecls demands rn_decls

      ; restoreEnvs (tcg_env, tcl_env) $ do
          checkCoinductiveDatatypes (hs_tyclds rn_decls)
          checkSizedDatatypes (hs_tyclds rn_decls)

        -- If there is no splice, we're nearly done
      ; restoreEnvs (tcg_env, tcl_env) $
        case group_tail of
          { Nothing -> return (tcg_env, tcl_env, lie1)

            -- If there's a splice, we must carry on
          ; Just (SpliceDecl _ (L _ splice) _, rest_ds) ->
            do {
                 -- We need to simplify any constraints from the previous declaration
                 -- group, or else we might reify metavariables, as in #16980.
               ; ev_binds1 <- simplifyTop lie1

                 -- The next group can use a table that this group defines.
               ; enabled <- xoptM LangExt.DependentTypes
               ; let names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds rn_decls))
               ; tcg_env <- if enabled
                            then sourceTablesWithMappers False names ev_binds1 tcg_env >>= installEarlyTables
                            else return tcg_env

                 -- Rename the splice expression, and get its supporting decls
               ; (spliced_decls, splice_fvs) <- setGblEnv tcg_env (rnTopSpliceDecls splice)

                 -- Glue them on the front of the remaining decls and loop
               ; setGblEnv (tcg_env `addTcgDUs` usesOnly splice_fvs) $
                 addTopEvBinds ev_binds1                             $
                 tc_rn_src_decls renamed (spliced_decls ++ rest_ds)
               }
          }
      }

{-
************************************************************************
*                                                                      *
        Compiling hs-boot source files, and
        comparing the hi-boot interface with the real thing
*                                                                      *
************************************************************************
-}

tcRnHsBootDecls :: HsBootOrSig -> [LHsDecl GhcPs] -> TcM TcGblEnv
tcRnHsBootDecls boot_or_sig decls
   = do { (first_group, group_tail) <- findSplice decls

                -- Rename the declarations
        ; (tcg_env, HsGroup { hs_tyclds = tycl_decls
                            , hs_derivds = deriv_decls
                            , hs_fords  = for_decls
                            , hs_defds  = def_decls
                            , hs_ruleds = rule_decls
                            , hs_annds  = _
                            , hs_valds  = XValBindsLR (HsVBG val_binds val_sigs) })
              <- rnTopSrcDecls first_group

        ; (gbl_env, lie) <- setGblEnv tcg_env $ captureTopConstraints $ do {
              -- NB: setGblEnv **before** captureTopConstraints so that
              -- if the latter reports errors, it knows what's in scope

                -- Check for illegal declarations
        ; case group_tail of
             Just (SpliceDecl _ d _, _) -> rejectBootDecls boot_or_sig BootSpliceDecls [d]
             Nothing                    -> return ()
        ; rejectBootDecls boot_or_sig BootForeignDecls for_decls
        ; rejectBootDecls boot_or_sig BootDefaultDecls def_decls
        ; rejectBootDecls boot_or_sig BootRuleDecls    rule_decls

                -- Typecheck type/class/instance decls
        ; traceTc "Tc2 (boot)" empty
        ; (tcg_env, inst_infos, _th_bndrs, _deriv_binds, _)
             <- tcTyClsInstDecls (DeriveAll []) tycl_decls deriv_decls def_decls val_binds
        ; setGblEnv tcg_env     $ do {
        ; checkCoinductiveDatatypes tycl_decls
        ; checkSizedDatatypes tycl_decls

        -- Emit (signatures for) Typeable bindings
        ; tcg_env <- mkTypeableBinds
        ; setGblEnv tcg_env $ do {

                -- Typecheck value declarations
        ; traceTc "Tc5" empty
        ; val_ids <- tcHsBootSigs val_binds val_sigs

                -- Wrap up
                -- No simplification or zonking to do
        ; traceTc "Tc7a" empty
        ; gbl_env <- getGblEnv

                -- Make the final type-env
                -- Include the dfun_ids so that their type sigs
                -- are written into the interface file.
        ; let { type_env0 = tcg_type_env gbl_env
              ; type_env1 = extendTypeEnvWithIds type_env0 val_ids
              ; type_env2 = extendTypeEnvWithIds type_env1 dfun_ids
              ; dfun_ids  = map iDFunId inst_infos
              ; gbl_env'  = gbl_env { tcg_type_env = type_env2 }
              }

        ; return gbl_env'
   }}}
   ; traceTc "boot" (ppr lie); return gbl_env }

{-
Once we've typechecked the body of the module, we want to compare what
we've found (gathered in a TypeEnv) with the hi-boot details (if any).
-}

checkHiBootIface :: TcGblEnv -> SelfBootInfo -> TcM TcGblEnv
-- Compare the hi-boot file for this module (if there is one)
-- with the type environment we've just come up with
-- In the common case where there is no hi-boot file, the list
-- of boot_names is empty.

checkHiBootIface tcg_env boot_info
  | NoSelfBoot <- boot_info  -- Common case
  = return tcg_env

  | HsBootFile <- tcg_src tcg_env   -- Current module is already a hs-boot file!
  = return tcg_env

  | SelfBoot { sb_mds = boot_details } <- boot_info
  , TcGblEnv { tcg_binds    = binds
             , tcg_insts    = local_insts
             , tcg_type_env = local_type_env
             , tcg_exports  = local_exports } <- tcg_env
  = do  { -- This code is tricky, see Note [DFun knot-tying]
        ; imp_prs <- checkHiBootIface' local_insts local_type_env
                                       local_exports boot_details

        -- Now add the impedance-matching boot bindings:
        --
        --  - dfun bindings  $fxblah = $fblah
        --  - record bindings fld{var} = fld{rec field of ..}
        --
        -- to (a) the type envt, and (b) the top-level bindings
        ; let boot_impedance_bds = map fst imp_prs
              !type_env'         = extendTypeEnvWithIds local_type_env boot_impedance_bds
              impedance_binds    =  [ mkVarBind boot_id (boot_rhs boot_id impl)
                                    | (boot_id, impl) <- imp_prs ]
              tcg_env_w_binds
                = tcg_env { tcg_type_env = type_env'
                          , tcg_binds = binds ++ impedance_binds }

        ; return tcg_env_w_binds }
  where
    -- See Note [Record field impedance matching].
    boot_rhs boot_id impl
      | (ty, Just _) <- recordSelectorTypeAtMany impl
      , idType boot_id `eqType` ty
      = let tvs = map snd (fst (splitForAllTyVars ty))
            wrap = mkWpTyLams tvs <.> mkWpTyApps (mkTyVarTys tvs ++ [ManyTy])
        in mkLHsWrap wrap (nlHsVar impl)
      | otherwise = nlHsVar impl

{- Note [DFun impedance matching]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We return a list of "impedance-matching" bindings for the dfuns
defined in the hs-boot file, such as
          $fxEqT = $fEqT
We need these because the module and hi-boot file might differ in
the name it chose for the dfun: the name of a dfun is not
uniquely determined by its type; there might be multiple dfuns
which, individually, would map to the same name (in which case
we have to disambiguate them.)  There's no way for the hi file
to know exactly what disambiguation to use... without looking
at the hi-boot file itself.

In fact, the names will always differ because we always pick names
prefixed with "$fx" for boot dfuns, and "$f" for real dfuns
(so that this impedance matching is always possible).

Note [Record field impedance matching]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a hs-boot file defines a function whose implementation in the hs file
is a record selector, we have to do something similar to Note [DFun impedance matching].

Example:

  -- M.hs-boot
  module M where
    data A
    fld :: A -> ()

  -- M.hs
  module M where
    data A = MkA { fld :: () }

Recall from Note [Record field namespacing] in GHC.Types.Name.Occurrence that
record fields have their own namespaces. This means that M.hs exports the Id
fld{record selector of MkA} :: A -> (), while M.hs-boot exports the Id
fld{variable} :: A -> ().

To remedy this, we add an impedance-matching binding in M.hs:

  fld{variable} :: A -> ()
  fld{variable} = fld{record selector of MkA}

Note that we imperatively need to add a binding for fld{variable} in M.hs, as we
might have an exact Name reference to it (e.g. in a module that imports M.hs-boot).
Not doing so would cause Core Lint errors, at the very least.

A selector can now have an inferred multiplicity parameter. For example,
the implementation of fld can have type forall {m}. A %m -> (), even
when the boot file declares fld :: A -> (). In that case check the
unrestricted instance and bind the variable to fld @Many. Abstract over
any preceding type parameters and pass them to fld before Many. If the
boot file declares the full selector type, keep the direct binding.
See Note [Record selector multiplicity in source types] in GHC.Types.Id.

These bindings are returned by the check_export in checkHiBootIface', and
added to the DFun impedance-matching bindings.

[Wrinkle: exports]

  We MUST NOT add fld{variable} to the export list of M.hs, as this
  would mean that M.hs exports both a record field and variable with the same
  occNameFS, which would cause ambiguity errors at use-sites.
  It's OK to only export the field name even though the boot-file exported
  the variable: name resolution will take care of that.

Another situation is that we are re-exporting, e.g. (with M as above):

  -- N.hs-boot
  module N ( module M ) where
    import {-# SOURCE #-} M

  -- N.hs
  module N ( module M where )
    import M

In this case, N.hs-boot re-exports the variable fld, and N re-exports the
record field fld, but not the variable fld. We don't need to do anything in
this situation; in particular, don't re-export the variable name from N.hs,
as per [Wrinkle: exports] above.

Note [DFun knot-tying]
~~~~~~~~~~~~~~~~~~~~~~
The 'SelfBootInfo' that is fed into 'checkHiBootIface' comes from
typechecking the hi-boot file that we are presently implementing.
Suppose we are typechecking the module A: when we typecheck the
hi-boot file, whenever we see an identifier A.T, we knot-tie this
identifier to the *local* type environment (via if_rec_types.)  The
contract then is that we don't *look* at 'SelfBootInfo' until we've
finished typechecking the module and updated the type environment with
the new tycons and ids.

This most works well, but there is one problem: DFuns!  We do not want
to look at the mb_insts of the ModDetails in SelfBootInfo, because a
dfun in one of those ClsInsts is gotten (in GHC.IfaceToCore.tcIfaceInst) by a
(lazily evaluated) lookup in the if_rec_types.  We could extend the
type env, do a syncTypeEnvKnotVars etc; but that all seems very indirect.
It is much more directly simply to extract the DFunIds from the
md_types of the SelfBootInfo.

See #4003, #16038 for why we need to take care here.
-}

checkHiBootIface' :: [ClsInst] -> TypeEnv -> [AvailInfo]
                  -> ModDetails -> TcM [(Id, Id)]
-- Variant which doesn't require a full TcGblEnv; you could get the
-- local components from another ModDetails.
checkHiBootIface'
        local_insts local_type_env local_exports
        (ModDetails { md_types = boot_type_env
                    , md_fam_insts = boot_fam_insts
                    , md_exports = boot_exports })
  = do  { traceTc "checkHiBootIface" $ vcat
             [ ppr boot_type_env, ppr boot_exports ]

        ; mod <- tcg_mod <$> getGblEnv

        -- See Note [Don't typecheck GHC.Internal.Prim]
        ; if mod == gHC_PRIM then pure [] else do {

        ; gre_env <- getGlobalRdrEnv

                -- Check the exports of the boot module, one by one
        ; fld_prs <- mapMaybeM (check_export gre_env) boot_exports

                -- Check for no family instances
        ; unless (null boot_fam_insts) $
            panic ("GHC.Tc.Module.checkHiBootIface: Cannot handle family " ++
                   "instances in boot files yet...")
            -- FIXME: Why?  The actual comparison is not hard, but what would
            --        be the equivalent to the dfun bindings returned for class
            --        instances?  We can't easily equate tycons...

                -- Check instance declarations
                -- and generate an impedance-matching binding
        ; dfun_prs <- mapMaybeM check_cls_inst boot_dfuns

        ; failIfErrsM

        ; return (fld_prs ++ dfun_prs) }}

  where
    boot_dfun_names = map idName boot_dfuns
    boot_dfuns      = filter isDFunId $ typeEnvIds boot_type_env
       -- NB: boot_dfuns is /not/ defined thus: map instanceDFunId md_insts
       --     We don't want to look at md_insts!
       --     Why not?  See Note [DFun knot-tying]

    check_export gre_env boot_avail     -- boot_avail is exported by the boot iface
      | name `elem` boot_dfun_names
      = return Nothing

        -- Check that the actual module exports the same thing
      | missing_name:_ <- missing_names
      = -- Lookup might have failed because the hs-boot file defines a variable
        -- that is implemented in the hs file as a record selector, which
        -- lives in a different namespace.
        --
        -- See Note [Record field impedance matching].
        let missing_occ = nameOccName missing_name
            mb_ok :: GlobalRdrElt -> Maybe (GlobalRdrElt, Maybe Id)
            mb_ok gre
              -- Ensure that this GRE refers to an Id that is exported.
              | isNothing $ lookupNameEnv local_export_env (greName gre)
              = Nothing
              -- We locally define the field: create an impedance-matching
              -- binding for the variable.
              | Just (AnId id) <- lookupTypeEnv local_type_env (greName gre)
              = Just (gre, Just id)
              -- We are re-exporting the field but not the variable: not a problem,
              -- as per [Wrinkle: exports] in Note [Record field impedance matching].
              | otherwise
              = Just (gre, Nothing)
            matching_flds
              | isVarOcc missing_occ -- (This only applies to variables.)
              = lookupGRE gre_env $
                LookupOccName missing_occ (RelevantGREsFOS WantField)
              | otherwise
              = [] -- BootFldReexport T18999_NoDisambiguateRecordFields T16745A

        in case mapMaybe mb_ok $ matching_flds of

          -- At least 2 matches: report an ambiguity error.
          (gre1,_):(gre2,_):gres_ids -> do
           addErrAt (nameSrcSpan missing_name) $
             mkNameClashErr gre_env (nameRdrName missing_name)
               (gre1 NE.:| gre2 : map fst gres_ids)
           return Nothing

          -- Single match: resolve the issue.
          [(_,mb_fld_id)] ->
            -- See Note [Record field impedance matching].
            for mb_fld_id $ \ fld_id -> do
              let mb_boot = lookupTypeEnv boot_type_env missing_name
                  fld_ty
                    | Just (AnId boot_id) <- mb_boot
                    , (ty, Just _) <- recordSelectorTypeAtMany fld_id
                    , idType boot_id `eqType` ty
                    = ty
                    | otherwise = idType fld_id
                  local_boot_var = Id.mkExportedVanillaId missing_name fld_ty
              for_ mb_boot $ \ boot_val ->
                checkBootDeclM HsBoot boot_val (AnId local_boot_var)
              return (local_boot_var, fld_id)

          -- Otherwise: report that the hs file does not export something
          -- that the hs-boot file exports.
          [] -> do
           addErrAt (nameSrcSpan missing_name)
             (missingBootThing HsBoot missing_name MissingBootExport)
           return Nothing

        -- If the boot module does not *define* the thing, we are done
        -- (it simply re-exports it, and names match, so nothing further to do)
      | isNothing mb_boot_thing
      = return Nothing

        -- Check that the actual module also defines the thing, and
        -- then compare the definitions
      | Just real_thing <- lookupTypeEnv local_type_env name,
        Just boot_thing <- mb_boot_thing
      = do checkBootDeclM HsBoot boot_thing real_thing
           return Nothing

      | otherwise
      = do addErrTc (missingBootThing HsBoot name MissingBootDefinition)
           return Nothing
      where
        name          = availName boot_avail
        mb_boot_thing = lookupTypeEnv boot_type_env name
        missing_names = case lookupNameEnv local_export_env name of
                          Nothing    -> [name]
                          Just avail -> availNames boot_avail
                            `minusList` availNames avail

    local_export_env :: NameEnv AvailInfo
    local_export_env = availsToNameEnv local_exports

    check_cls_inst :: DFunId -> TcM (Maybe (Id,Id))
        -- Returns a pair of the boot dfun in terms of the equivalent
        -- real dfun. Delicate (like checkBootDecl) because it depends
        -- on the types lining up precisely even to the ordering of
        -- the type variables in the foralls.
    check_cls_inst boot_dfun
      | (real_dfun : _) <- find_real_dfun boot_dfun
      , let dfun_name = idName boot_dfun
            local_boot_dfun = Id.mkExportedVanillaId dfun_name (idType real_dfun)
      = return $ Just (local_boot_dfun, real_dfun)
          -- Two tricky points here:
          --
          --  * The local_boot_fun should have a Name from the /boot-file/,
          --    but type from the dfun defined in /this module/.
          --    That ensures that the TyCon etc inside the type are
          --    the ones defined in this module, not the ones gotten
          --    from the hi-boot file, which may have a lot less info
          --    (#8743, comment:10).
          --
          --  * The DFunIds from boot_details are /GlobalIds/, because
          --    they come from typechecking M.hi-boot.
          --    But all bindings in this module should be for /LocalIds/,
          --    otherwise dependency analysis fails (#16038). This
          --    is another reason for using mkExportedVanillaId, rather
          --    that modifying boot_dfun, to make local_boot_fun.
          --
          -- See Note [DFun impedance matching].

      | otherwise
      = setSrcSpan (nameSrcSpan (getName boot_dfun)) $
        do { traceTc "check_cls_inst" $ vcat
                [ text "local_insts"  <+>
                     vcat (map (ppr . idType . instanceDFunId) local_insts)
                , text "boot_dfun_ty" <+> ppr (idType boot_dfun) ]

           ; addErrTc $ TcRnBootMismatch HsBoot
                      $ MissingBootInstance boot_dfun
           ; return Nothing }

    find_real_dfun :: DFunId -> [DFunId]
    find_real_dfun boot_dfun
       = [dfun | inst <- local_insts
               , let dfun = instanceDFunId inst
               , idType dfun `eqType` boot_dfun_ty ]
       where
          boot_dfun_ty   = idType boot_dfun


-- In general, to perform these checks we have to
-- compare the TyThing from the .hi-boot file to the TyThing
-- in the current source file.  We must be careful to allow alpha-renaming
-- where appropriate, and also the boot declaration is allowed to omit
-- constructors and class methods.
--
-- See rnfail055 for a good test of this stuff.

-- | Compares two things for equivalence between boot-file and normal code,
-- reporting an error if they don't match up.
checkBootDeclM :: HsBootOrSig
               -> TyThing -- ^ boot thing
               -> TyThing -- ^ real thing
               -> TcM ()
checkBootDeclM boot_or_sig boot_thing real_thing
  = for_ boot_errs $ \ boot_err ->
      addErrAt span $
        TcRnBootMismatch boot_or_sig $
        BootMismatch boot_thing real_thing boot_err
  where
    boot_errs = execWriter $ checkBootDecl boot_or_sig boot_thing real_thing

    -- Here we use the span of the boot thing or, if it doesn't have a sensible
    -- span, that of the real thing,
    span
      | let span = nameSrcSpan (getName boot_thing)
      , isGoodSrcSpan span
      = span
      | otherwise
      = nameSrcSpan (getName real_thing)

-- | Writer monad for accumulating errors when comparing an hs-boot or
-- signature file with its implementing module.
type BootErrsM err = Writer [err] ()

-- | If the test in the first parameter is True, succeed.
-- Otherwise, record the given error.
check :: Bool -> err -> BootErrsM err
check True  _   = checkSuccess
check False err = bootErr err

-- | Record an error.
bootErr :: err -> BootErrsM err
bootErr err = tell [err]

-- | A convenience synonym for a lack of errors, for @checkBootDecl@ and friends.
checkSuccess :: BootErrsM err
checkSuccess = return ()

-- | Map over the error types in an error-accumulating computation.
embedErrs :: (err1 -> err2) -> BootErrsM err1 -> BootErrsM err2
embedErrs f = mapWriter (second (fmap f))

-- | Wrap up a list of errors into a single message.
wrapErrs :: (NE.NonEmpty err1 -> err2) -> BootErrsM err1 -> BootErrsM err2
wrapErrs f w =
  case execWriter w of
    []         -> checkSuccess
    err : errs -> bootErr (f $ err :| errs)

-- | Compares the two things for equivalence between boot-file and normal
-- code. Returns @Nothing@ on success or @Just "some helpful info for user"@
-- failure. If the difference will be apparent to the user, @Just empty@ is
-- perfectly suitable.
bootEqType :: Type -> Type -> Bool
bootEqType t1 t2
  = eqType t1 t2 || eqScopedSigmaClosures t1 t2 || eqScopedLambdaClosures t1 t2

checkBootDecl :: HsBootOrSig -> TyThing -> TyThing -> BootErrsM BootMismatchWhat

checkBootDecl _ (AnId id1) (AnId id2)
  = assert (id1 == id2) $
    check (idType id1 `bootEqType` idType id2)
          (BootMismatchedIdTypes id1 id2)

checkBootDecl boot_or_sig (ATyCon tc1) (ATyCon tc2)
  = wrapErrs (BootMismatchedTyCons tc1 tc2) $
    checkBootTyCon boot_or_sig tc1 tc2

checkBootDecl _ t1 t2
  = pprPanic "checkBootDecl" (ppr t1 $$ ppr t2)

-- | Run the check provided for every pair of elements in the lists.
--
-- Records an error:
--
--  - when any two items at the same position in the two lists don't match
--    according to the given function,
--  - when the lists are of different lengths.
checkListBy :: (a -> a -> BootErrsM err) -> [a] -> [a]
            -> (BootListMismatches a err -> err2)
            -> BootErrsM err2
checkListBy check_fun as bs mk_err = wrapErrs mk_err $ go 1 as bs
  where
    go _  [] [] = checkSuccess
    go !i (x:xs) (y:ys) =
      do { embedErrs (MismatchedThing i x y) $ check_fun x y
         ; go (i+1) xs ys }
    go _  _  _ = bootErr MismatchedLength

----------------
checkBootTyCon :: HsBootOrSig -> TyCon -> TyCon -> BootErrsM BootTyConMismatch
checkBootTyCon boot_or_sig tc1 tc2
  -- A parameterized synonym never implements abstract data. Report this
  -- before the kind check. See (SAD1) in Note [Synonyms implement abstract data]
  | Hsig <- boot_or_sig
  , isAbstractTyCon tc1
  , Just (tvs, ty) <- synTyConDefn_maybe tc2
  , not (null tvs)
  = checkSynAbsData tc1 tc2 tvs ty

  | not (eqType (boot_tc_kind tc1) (boot_tc_kind tc2))
  -- First off, check the kind, including standalone constrained family premises
  = bootErr TyConKindMismatch

  | Just c1 <- tyConClass_maybe tc1
  , Just c2 <- tyConClass_maybe tc2
  , let (clas_tvs1, clas_fds1, sc_theta1, _, ats1, op_stuff1)
          = classExtraBigSig c1
        (clas_tvs2, clas_fds2, sc_theta2, _, ats2, op_stuff2)
          = classExtraBigSig c2
  , Just env <- eqVarBndrs emptyRnEnv2 clas_tvs1 clas_tvs2
  = do { check_roles
       ; embedErrs (TyConMismatchedClasses c1 c2) $
    do { -- Checks kind of class
       ; check (liftEq (eqFD env) clas_fds1 clas_fds2)
           MismatchedFunDeps
       ; unless (isAbstractTyCon tc1) $
    do { check (liftEq (eqTypeX env) sc_theta1 sc_theta2)
           MismatchedSuperclasses
       ; checkListBy (compatClassOp env c1 c2 boot_or_sig) op_stuff1 op_stuff2
           MismatchedMethods
       ; checkListBy (compatAT env boot_or_sig) ats1 ats2
           MismatchedATs
       ; check (classMinimalDef c1 `BF.implies` classMinimalDef c2)
           MismatchedMinimalPragmas
       } } }

  | Just syn_rhs1 <- synTyConRhs_maybe tc1
  , Just syn_rhs2 <- synTyConRhs_maybe tc2
  , Just env <- eqVarBndrs emptyRnEnv2 (tyConTyVars tc1) (tyConTyVars tc2)
  = assert (tc1 == tc2) $
  do { check_roles
     ; let syn_rhs1' = substTyWith (tyConTyVars tc1) (mkTyVarTys (tyConTyVars tc2)) syn_rhs1
     ; check (eqTypeX env syn_rhs1 syn_rhs2 || bootEqType syn_rhs1' syn_rhs2) $
        TyConSynonymMismatch syn_rhs1 syn_rhs2 }

  -- This allows abstract 'data T a' to be implemented using 'type T = ...'
  -- and abstract 'class K a' to be implement using 'type K = ...'
  -- See Note [Synonyms implement abstract data]
  | Hsig <- boot_or_sig -- don't support for hs-boot yet
  , isAbstractTyCon tc1
  , not (isCoinductiveTyCon tc1)
  , Just (tvs, ty) <- synTyConDefn_maybe tc2
  = checkSynAbsData tc1 tc2 tvs ty

  | Just fam_flav1 <- famTyConFlav_maybe tc1
  , Just fam_flav2 <- famTyConFlav_maybe tc2
  = assert (tc1 == tc2) $
    do { let injInfo1 = tyConInjectivityInfo tc1
             injInfo2 = tyConInjectivityInfo tc2
       ; -- check equality of roles, family flavours and injectivity annotations
         -- (NB: Type family roles are always nominal. But the check is
         -- harmless enough.)
       ; check_roles
       ; compatFamFlav fam_flav1 fam_flav2
       ; check (injInfo1 == injInfo2) TyConInjectivityMismatch }

  | isAlgTyCon tc1 && isAlgTyCon tc2
  , Just env <- eqVarBndrs emptyRnEnv2 (tyConTyVars tc1) (tyConTyVars tc2)
  = assert (tc1 == tc2) $
  do { check_roles
     ; let rhs1 = algTyConRhs tc1
           rhs2 = algTyConRhs tc2
     ; embedErrs (TyConMismatchedData rhs1 rhs2) $
  do { check (tyConFixpoint tc1 == tyConFixpoint tc2)
             (MismatchedDataFixpoint (tyConFixpoint tc1) (tyConFixpoint tc2))
     ; check (isAbstractTyCon tc1 || tyConSizeVariances tc1 == tyConSizeVariances tc2)
             (MismatchedSizeVariances (tyConSizeVariances tc1) (tyConSizeVariances tc2))
     ; check (liftEq (eqTypeX env)
                     (tyConStupidTheta tc1) (tyConStupidTheta tc2))
                      MismatchedDatatypeContexts
     ; compatAlgRhs rhs1 rhs2 } }

  | otherwise = bootErr TyConsVeryDifferent
                -- two very different types;
                -- should be obvious to the user what the problem is
  where
    boot_tc_kind tc = fromMaybe (tyConKind tc) (standaloneFamilyConstrainedKind_maybe tc)
    check_roles = checkRoles boot_or_sig tc1 (tyConRoles tc2)


emptyRnEnv2 :: RnEnv2
emptyRnEnv2 = mkRnEnv2 emptyInScopeSet

-- | Check that two class methods have compatible type signatures and headers.
compatClassOp :: RnEnv2 -> Class -> Class -> HsBootOrSig -> ClassOpItem -> ClassOpItem -> BootErrsM BootMethodMismatch
compatClassOp env c1 c2 boot_or_sig (id1, def_meth1) (id2, def_meth2)
  = do { check (name1 == name2) $
           MismatchedMethodNames
       ; check (same_hdr hdr1 hdr2
                && (eqTypeX env op_ty1 op_ty2 || bootEqType (idType id1) (idType id2))) $
           MismatchedMethodTypes op_ty1 op_ty2
       ; case boot_or_sig of
           HsBoot ->
             check (liftEq eqDM def_meth1 def_meth2) $
               MismatchedDefaultMethods False
           Hsig ->
             check (subDM op_ty1 def_meth1 def_meth2) $
               MismatchedDefaultMethods True }
  where
    name1 = idName id1
    name2 = idName id2
    op_ty1 = classMethodTy id1
    op_ty2 = classMethodTy id2
    hdr1 = classOpHeaderBinders c1 id1
    hdr2 = classOpHeaderBinders c2 id2
    same_hdr h1 h2 = equalLength h1 h2
      && and (zipWith (\(i1, f1) (i2, f2) -> i1 == i2 && cmpForAllTyFlagExactly f1 f2 == EQ) h1 h2)

    eqDM (_, VanillaDM)    (_, VanillaDM)    = True
    eqDM (_, GenericDM t1) (_, GenericDM t2) = eqTypeX env t1 t2
    eqDM _ _ = False

    -- NB: first argument is from hsig, second is from real impl.
    -- Order of pattern matching matters.
    subDM _ Nothing _ = True
    subDM _ _ Nothing = False

    -- If the hsig wrote:
    --
    --   f :: a -> a
    --   default f :: a -> a
    --
    -- this should be validly implementable using an old-fashioned
    -- vanilla default method.
    subDM t1 (Just (_, GenericDM gdm_t1)) (Just (_, VanillaDM))
     = eqType t1 gdm_t1   -- Take care (#22476).  Both t1 and gdm_t1 come
                             -- from tc1, so use eqType, and /not/ eqTypeX

    -- This case can occur when merging signatures
    subDM t1 (Just (_, VanillaDM)) (Just (_, GenericDM t2))
     = eqTypeX env t1 t2

    subDM _ (Just (_, VanillaDM)) (Just (_, VanillaDM)) = True
    subDM _ (Just (_, GenericDM t1)) (Just (_, GenericDM t2))
     = eqTypeX env t1 t2

-- | Check that two associated types are compatible.
compatAT :: RnEnv2 -> HsBootOrSig -> ClassATItem -> ClassATItem
         -> BootErrsM BootATMismatch
compatAT env boot_or_sig (ATI tc1 def_ats1) (ATI tc2 def_ats2)
  = do { embedErrs MismatchedTyConAT $
           checkBootTyCon boot_or_sig tc1 tc2
       ; check (compatATDef def_ats1 def_ats2)
           MismatchedATDefaultType }

  where
    -- Ignore the location of the defaults
    compatATDef Nothing             Nothing             = True
    compatATDef (Just (ty1, _loc1)) (Just (ty2, _loc2)) = eqTypeX env ty1 ty2
    compatATDef _ _ = False

-- | Check that two functional dependencies are the same.
eqFD :: RnEnv2 -> FunDep TyVar -> FunDep TyVar -> Bool
eqFD env (as1,bs1) (as2,bs2) =
  liftEq (eqTypeX env) (mkTyVarTys as1) (mkTyVarTys as2) &&
  liftEq (eqTypeX env) (mkTyVarTys bs1) (mkTyVarTys bs2)

-- | Check compatibility of two type family flavours.
compatFamFlav :: FamTyConFlav -> FamTyConFlav -> BootErrsM BootTyConMismatch
compatFamFlav (DataFamilyTyCon {}) (DataFamilyTyCon {}) = checkSuccess
compatFamFlav OpenTypeFamilyTyCon OpenTypeFamilyTyCon = checkSuccess
compatFamFlav ConstrainedTypeFamilyTyCon ConstrainedTypeFamilyTyCon = checkSuccess
compatFamFlav flav1@(ClosedTypeFamilyTyCon ctf1) flav2@(ClosedTypeFamilyTyCon ctf2) =
  case (ctf1, ctf2) of
    (CTF_Abstract, CTF_Abstract) -> checkSuccess -- This case only happens for hsig merging
    (CTF {}, CTF_Abstract) -> checkSuccess
    (CTF_Abstract, CTF {}) -> checkSuccess
    (CTF ax1, CTF ax2) -> eqClosedFamilyAx ax1 ax2
    (CTF_Scoped owner1 sum1 ax1, CTF_Scoped owner2 sum2 ax2)
      | owner1 == owner2, sum1 == sum2 -> eqClosedFamilyAx (Just ax1) (Just ax2)
    (CTF_BuiltIn {}, CTF_BuiltIn {}) -> checkSuccess
    _ -> bootErr $ TyConFlavourMismatch flav1 flav2
compatFamFlav flav1 flav2 = bootErr $ TyConFlavourMismatch flav1 flav2

-- | Check that two 'AlgTyConRhs's are compatible.
compatAlgRhs :: AlgTyConRhs -> AlgTyConRhs -> BootErrsM BootDataMismatch
compatAlgRhs (AbstractTyCon {}) _rhs2 =
  checkSuccess -- rhs2 is guaranteed to be injective, since it's an AlgTyCon
compatAlgRhs  tc1@DataTyCon{} tc2@DataTyCon{} =
  checkListBy compatCon (data_cons tc1) (data_cons tc2) MismatchedConstructors
compatAlgRhs  tc1@NewTyCon{ data_con = dc1 } tc2@NewTyCon{ data_con = dc2 } =
  embedErrs (MismatchedConstructors . NE.singleton . MismatchedThing 1 dc1 dc2) $
    compatCon (data_con tc1) (data_con tc2)
compatAlgRhs _ _ = bootErr MismatchedNewtypeVsData

-- | Check that two 'DataCon's are compatible.
compatCon :: DataCon -> DataCon -> BootErrsM BootDataConMismatch
compatCon c1 c2
  = do { check (dataConName c1 == dataConName c2)
           MismatchedDataConNames
       ; check (dataConIsInfix c1 == dataConIsInfix c2)
           MismatchedDataConFixities
       ; check (liftEq eqHsBang (dataConImplBangs c1) (dataConImplBangs c2))
           MismatchedDataConBangs
       ; check (map flSelector (dataConFieldLabels c1) == map flSelector (dataConFieldLabels c2))
           MismatchedDataConFieldLabels
       ; check (bootEqType (dataConWrapperType c1) (dataConWrapperType c2))
           MismatchedDataConTypes }

eqClosedFamilyAx :: Maybe (CoAxiom br) -> Maybe (CoAxiom br1)
                 -> BootErrsM BootTyConMismatch
eqClosedFamilyAx Nothing Nothing  = checkSuccess
eqClosedFamilyAx Nothing (Just _) = bootErr $ TyConAxiomMismatch $ NE.singleton MismatchedLength
eqClosedFamilyAx (Just _) Nothing = bootErr $ TyConAxiomMismatch $ NE.singleton MismatchedLength
eqClosedFamilyAx (Just (CoAxiom { co_ax_branches = branches1 }))
                 (Just (CoAxiom { co_ax_branches = branches2 }))
  = checkListBy eqClosedFamilyBranch branch_list1 branch_list2
      TyConAxiomMismatch
  where
    branch_list1 = fromBranches branches1
    branch_list2 = fromBranches branches2

eqClosedFamilyBranch :: CoAxBranch -> CoAxBranch -> BootErrsM BootAxiomBranchMismatch
eqClosedFamilyBranch (CoAxBranch { cab_tvs = tvs1, cab_cvs = cvs1
                                 , cab_lhs = lhs1, cab_rhs = rhs1 })
                     (CoAxBranch { cab_tvs = tvs2, cab_cvs = cvs2
                                 , cab_lhs = lhs2, cab_rhs = rhs2 })
  | Just env1 <- eqVarBndrs emptyRnEnv2 tvs1 tvs2
  , Just env  <- eqVarBndrs env1        cvs1 cvs2
  = do { check (liftEq (eqTypeX env) lhs1 lhs2) MismatchedAxiomLHS
       ; check (eqTypeX env rhs1 rhs2)          MismatchedAxiomRHS }
  | otherwise
  = bootErr MismatchedAxiomBinders

{- Note [Role subtyping]
~~~~~~~~~~~~~~~~~~~~~~~~
In the current formulation of roles, role subtyping is only OK if the
"abstract" TyCon was not representationally injective.  Among the most
notable examples of non representationally injective TyCons are abstract
data, which can be implemented via newtypes (which are not
representationally injective).  The key example is
in this example from #13140:

     -- In an hsig file
     data T a -- abstract!
     type role T nominal

     -- Elsewhere
     foo :: Coercible (T a) (T b) => a -> b
     foo x = x

We must NOT allow foo to typecheck, because if we instantiate
T with a concrete data type with a phantom role would cause
Coercible (T a) (T b) to be provable.  Fortunately, if T is not
representationally injective, we cannot make the inference that a ~N b if
T a ~R T b.

Unconditional role subtyping would be possible if we setup
an extra set of roles saying when we can project out coercions
(we call these proj-roles); then it would NOT be valid to instantiate T
with a data type at phantom since the proj-role subtyping check
would fail.  See #13140 for more details.

One consequence of this is we get no role subtyping for non-abstract
data types in signatures. Suppose you have:

     signature A where
         type role T nominal
         data T a = MkT

If you write this, we'll treat T as injective, and make inferences
like T a ~R T b ==> a ~N b (mkSelCo).  But if we can
subsequently replace T with one at phantom role, we would then be able to
infer things like T Int ~R T Bool which is bad news.

We could allow role subtyping here if we didn't treat *any* data types
defined in signatures as injective.  But this would be a bit surprising,
replacing a data type in a module with one in a signature could cause
your code to stop typechecking (whereas if you made the type abstract,
it is more understandable that the type checker knows less).

It would have been best if this was purely a question of defaults
(i.e., a user could explicitly ask for one behavior or another) but
the current role system isn't expressive enough to do this.
Having explicit proj-roles would solve this problem.
-}

checkRoles :: HsBootOrSig -> TyCon -> [Role] -> BootErrsM BootTyConMismatch
checkRoles boot_or_sig tc1 r2
  |  boot_or_sig == HsBoot
  || isInjectiveTyCon tc1 Representational -- See Note [Role subtyping]
  = check (r1 == r2) (TyConRoleMismatch False)
  | otherwise
  = check (r2 `rolesSubtypeOf` r1) (TyConRoleMismatch True)
  where

    r1 = tyConRoles tc1

    rolesSubtypeOf [] [] = True
    -- NB: this relation is the OPPOSITE of the subroling relation
    rolesSubtypeOf (x:xs) (y:ys) = x >= y && rolesSubtypeOf xs ys
    rolesSubtypeOf _ _ = False

{- Note [Synonyms implement abstract data]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An abstract data type or class can be implemented using a type synonym,
but ONLY if:

  1. T, as a standalone occurrence, is a valid type
     (T is "curryable"), and

  2. T is valid in an instance head.

This gives rise to the following conditions under which we can implement
an abstract data declaration @data T@ using a type synonym @type T tvs = rhs@:

  1. The type synonym T is nullary (tvs is null).

  2. The rhs must not contain any foralls, quantified types, or type family
     applications.
     See 'invalidAbsDataSubTypes' which computes a collection of
     invalid subtypes.

(SAD1) checkBootTyCon checks condition 1 before it compares the kinds. The
  binders of a type synonym are unmatchable, and the binders of abstract
  data are matchable. Thus the kind of `type T a = [a]` is not equal to the
  kind of `data T a`, although both kinds print as `Type -> Type`. A kind
  check first would hide the specific error and its eta-reduction hint.
  This order does not accept more programs: checkSynAbsData always rejects
  a parameterized synonym. After eta-reduction, the kind check runs on the
  nullary synonym.

See also 'HowAbstract' and Note [Skolem abstract data].
-}

-- | We are implementing an abstract data declaration of the form @data T@
-- in a signature file, with a type synonym @type T tvs = rhs@ in the
-- implementing module.
--
-- This function checks that the implementation is valid:
--
--  1. the type synonym T is nullary, i.e. tvs is null,
--  2. rhs doesn't contain any type families, foralls, or qualified types.
--
-- See Note [Synonyms implement abstract data]
checkSynAbsData :: TyCon   -- ^ @tc1@, the abstract data 'TyCon' we are implementing
                -> TyCon   -- ^ @tc2@, a type synonym @type T tvs = ty@
                           --   we are using to implement @tc1@
                -> [TyVar] -- ^ @tvs@
                -> Type    -- ^ @ty@
                -> BootErrsM BootTyConMismatch
checkSynAbsData tc1 tc2 syn_tvs syn_rhs
  -- We are implementing @data T@ with @type T tvs = rhs@.
  -- Check the conditions of Note [Synonyms implement abstract data].
  = do { -- (1): T is nullary.
       ; check (null syn_tvs) $
           SynAbstractData SynAbsDataTySynNotNullary
         -- (2): the RHS of the type synonym is valid.
       ; case invalidAbsDataSubTypes syn_rhs of
          []       -> checkSuccess
          err:errs -> bootErr $ SynAbstractData $
                      SynAbstractDataInvalidRHS (err :| errs)
         -- NB: this allows implementing e.g. @data T :: Nat@ with @type T = 3@.
         -- See #15138.

  -- TODO: When it's a synonym implementing a class, we really
  -- should check that the fundeps are satisfied, but
  -- there is not an obvious way to do this for a constraint synonym.
  -- So for now, let it all through (it won't cause segfaults, anyway).
  -- Tracked at #12704.

         -- ... we also need to check roles.
       ; if | Just (tc2', args) <- tcSplitTyConApp_maybe syn_rhs
            , null syn_tvs -- Don't report role errors unless the type synonym is nullary
            -> assert (null (tyConRoles tc2)) $
               -- If we have something like:
               --
               --  signature H where
               --      data T a
               --  module H where
               --      data K a b = ...
               --      type T = K Int
               --
               -- we need to drop the first role of K when comparing!
               checkRoles Hsig tc1 (drop (length args) (tyConRoles tc2'))
            | otherwise
            -> checkSuccess
       }

{-
    -- Hypothetically, if we were allow to non-nullary type synonyms, here
    -- is how you would check the roles
    if length tvs == length roles1
    then checkRoles roles1 roles2
    else case tcSplitTyConApp_maybe ty of
            Just (tc2', args) ->
                checkRoles Hsig tc1 (drop (length args) (tyConRoles tc2') ++ roles2)
            Nothing -> Just roles_msg
-}

-- | Is this type a valid implementation of abstract data?
--
-- Returns a list of invalid sub-types encountered.
invalidAbsDataSubTypes :: Type -> [Type]
invalidAbsDataSubTypes = execWriter . go
  where
    go :: Type -> Writer [Type] ()
    go ty
      | Just ty' <- coreView ty
      = go ty'
    go ty@(TermAppTy {})
      = invalid ty
    go ty@(TermVarTy {})
      = invalid ty
    go ty@(DepFunTy {})
      = invalid ty
    go ty@(ExistsTy {})
      = invalid ty
    go ty@(DepDictTy {})
      = invalid ty
    go ty@(ClassAppTy {})
      = invalid ty
    go TyVarTy{}
      = ok -- We report an error at the binding site of type variables,
           -- e.g. in the TySyn LHS or in the forall.
           -- It's not useful to report a second error for their occurrences
    go (AppTy t1 t2)
      = do { go t1; go t2 }
    go ty@(TyConApp tc tys)
      | isTypeFamilyTyCon tc
      = invalid ty
      | otherwise
      = mapM_ go tys
    go ty@(ForAllTy{})
      = invalid ty
    go ty@(FunTy af ma w t1 t2)
      | af == FTF_T_T
      = do { go ma; go w
           ; go (typeKind t1) ; go t1
           ; go (typeKind t2) ; go t2
           }
      | otherwise
      = invalid ty
    go LitTy{}
      = ok
    go ty@(CastTy{})
      = invalid ty
    go ty@(CoercionTy{})
      = invalid ty

    ok         = pure ()
    invalid ty = tell [ty]

{-
************************************************************************
*                                                                      *
        Type-checking the top level of a module (continued)
*                                                                      *
************************************************************************
-}

rnTopSrcDecls :: HsGroup GhcPs -> TcM (TcGblEnv, HsGroup GhcRn)
-- Fails if there are any errors
rnTopSrcDecls group
 = do { -- Rename the source decls
        traceRn "rn12" empty ;
        (tcg_env, rn_decls) <- checkNoErrs $ rnSrcDecls group ;
        traceRn "rn13" empty ;
        (tcg_env, rn_decls) <- runRenamerPlugin tcg_env rn_decls ;
        traceRn "rn13-plugin" empty ;

        -- save the renamed syntax, if we want it
        let { tcg_env'
                | Just grp <- tcg_rn_decls tcg_env
                  = tcg_env{ tcg_rn_decls = Just (appendGroups grp rn_decls) }
                | otherwise
                   = tcg_env };

                -- Dump trace of renaming part
        rnDump rn_decls ;
        return (tcg_env', rn_decls)
   }

tcTopSrcDecls :: [(Name, SrcSpan)] -> HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcDecls demands group = tcTopSrcDeclsThen demands group pure

-- | Finish inside the scopes of all local definitions checked for this group.
tcTopSrcDeclsThen :: [(Name, SrcSpan)] -> HsGroup GhcRn
                  -> ((TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv))
                  -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcDeclsThen = tcTopSrcDeclsThenWith []

-- | Check local definitions for this group and preserve deferred deriving information.
tcTopSrcDeclsThenWith :: [DerivInfo] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                      -> ((TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv))
                      -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcDeclsThenWith prev_deriv [] group finish = tcTopSrcTablesWith prev_deriv group >>= finish
tcTopSrcDeclsThenWith prev_deriv requests group finish = do
    experimental <- xoptM LangExt.DependentTypes
    let selectors = mkNameSet
          [unLoc name
          | grp <- hs_tyclds group
          , L _ ClassDecl{tcdCExt = (HsNestedGroup{ng_sigs = sigs}, _)} <- group_tyclds grp
          , L _ (ClassOpSig _ _ names _) <- sigs
          , name <- names]
        demands | experimental = filter (not . (`elemNameSet` selectors) . fst) requests
                | otherwise = requests
    checkLocalOpenDeferrals demands
    env <- getGblEnv
    let checked = mkNameSet
          [ idName owner | bind <- tcg_binds env
                         , owner <- collectHsBindBinders CollNoDictBinders (unLoc bind) ]
        (previous, current) = partition ((`elemNameSet` checked) . fst) demands
        check_current
          | null current = tcTopSrcTablesWith prev_deriv group >>= finish
          | otherwise =
              tcTopSrcTablesCont True prev_deriv []
                (\derivs methods extra_demands rest_grp ->
                  let merged_current = current ++
                        [ d | d@(nm, _) <- extra_demands, not (any ((== nm) . fst) current) ]
                      checked_early = mkNameSet
                        [ idName owner
                        | bind <- tcg_binds env
                        , owner <- collectHsBindBinders CollNoDictBinders (unLoc bind) ]
                  in do
                    env_after <- getGblEnv
                    let all_checked = checked_early `unionNameSet` mkNameSet
                          [ idName owner
                          | bind <- tcg_binds env_after
                          , owner <- collectHsBindBinders CollNoDictBinders (unLoc bind) ]
                        (done_early, rem_current) = partition ((`elemNameSet` all_checked) . fst) merged_current
                        run_rem
                          | null rem_current = do
                              (envs, _, _) <- tcTopSrcDeclGroupWithMethods Nothing (DeriveAll derivs) rest_grp
                              withDeferredMethods methods finish envs
                          | otherwise = tcIndependentFamilyProducersWith derivs rem_current rest_grp
                                          (withDeferredMethods methods finish)
                    if null done_early
                      then run_rem
                      else do
                        failIfErrsM
                        defs <- localOpenDefinitions done_early (tcg_ev_binds env_after) (tcg_binds env_after)
                        withLocalCaseTables done_early defs run_rem)
                group
    if null previous then check_current else do
      -- tc_rn_src_decls has solved these bindings before running each splice.
      failIfErrsM
      definitions <- localOpenDefinitions previous (tcg_ev_binds env) (tcg_binds env)
      withLocalCaseTables previous definitions check_current

-- | Do not observe a solved definition whose errors may have been deferred.
checkLocalOpenDeferrals :: [(Name, SrcSpan)] -> TcM ()
checkLocalOpenDeferrals [] = pure ()
checkLocalOpenDeferrals demands = do
    defer <- goptM Opt_DeferTypeErrors
    holes <- goptM Opt_DeferTypedHoles
    not_in_scope <- goptM Opt_DeferOutOfScopeVariables
    when (defer || holes || not_in_scope) $
      rejectLocalOpen demands "Disable deferred errors before observing a local definition."

-- | Publish the demanded cases inside the solved binding scope.
-- See Note [Checked local character cases].
withLocalCaseTables :: [(Name, SrcSpan)] -> (NameEnv (Id, CoreExpr), NameEnv Id)
                    -> TcM (TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv)
withLocalCaseTables demands definitions@(cores, _) check = do
    let alias_target name = pure $ case lookupNameEnv cores name of
          Just (_, Core.Var target) -> unitNameSet (idName target)
          _ -> emptyNameSet
    demanded <- closeLocalNames alias_target emptyNameSet (map fst demands)
    let selected (owner, _) = idName owner `elemNameSet` demanded
        cases = filterNameEnv selected cores
    tables <- sourceCharacterTables cases
    witnesses <- sourceRetainedWitnessTables cases
    (boolean_cases, selectors) <- sourceLocalBooleanCases cases cores
    with_selectors <- if null selectors then getGblEnv else fst <$> addTyConsToGblEnv selectors
    checked0 <- setGblEnv with_selectors (installSourceTables (tables ++ witnesses ++ boolean_cases))
    retained <- setGblEnv checked0 (localRetainedTables demanded cores)
    checked <- installUninterpEquationTables False retained
    setGblEnv checked (withLocalOpenDefinitions definitions check)

{- Note [Checked local character cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Renaming resolves the call to the ordinary term Name. For a same-group
demand, tcLocalOpenGroup checks its dependency closure in an early batch.
For an earlier-group demand, the splice path has already solved the
bindings. localOpenDefinitions checks the resolved bindings and rejects
pending typed splices before zonking.

Certify only demanded bindings and their exact alias targets. Give the
type checker the installed family for the same owner. Checking stays
inside the solved scope and uses the terms already in scope. Record family
use through the usual rule checks so a later rule can invalidate the proof.
-}

-- | Check retained-only owners while their consumers are still deferred.
-- See Note [Staging retained-only local source tables].
localRetainedTables :: NameSet -> NameEnv (Id, CoreExpr) -> TcM TcGblEnv
localRetainedTables demanded cores = do
    env <- getGblEnv
    let eligible owner =
          nameModule_maybe (idName owner) == Just (tcg_semantic_mod env) &&
          retainedOnlyIndexedType (idType owner)
        roots = [ name | name <- nameSetElemsStable demanded
                       , Just (owner, _) <- [lookupNameEnv cores name]
                       , eligible owner ]
    hsc_env <- getTopEnv
    hpc <- goptM Opt_Hpc
    if null roots || hpc || hasNonHoleFitPlugins hsc_env
      then pure env
      else do
        let dependencies name = pure $ case lookupNameEnv cores name of
              Just (_, rhs) -> mkNameSet
                [ idName v | v <- exprSomeFreeVarsList isId rhs, idName v `elemNameEnv` cores ]
              Nothing -> emptyNameSet
        reachable <- closeLocalNames dependencies emptyNameSet roots
        owners <- withoutLocalUninterpretedFamilies
          [ owner | name <- nameSetElemsStable reachable
                  , Just (owner, _) <- [lookupNameEnv cores name]
                  , eligible owner
                  , case lookupTypeEnv (tcg_type_env env) name of
                      Just (AnId actual) -> isNothing (sourceTableId_maybe actual)
                      -- The value group can still hold its Id only locally.
                      -- The solved Core above identifies that exact owner.
                      Nothing -> True
                      Just _ -> False ]
        if null owners
          then pure env
          else do
            let definitions = filterNameEnv (\(v, _) -> idName v `elemNameSet` reachable) cores
            tryTcDiscardingErrs (pure ([], [], [])) (sourceEarlyClosureTables owners definitions)
              >>= installEarlyTables

{- Note [Staging retained-only local source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A consumer signature can refer to a signed local function whose body
forwards to a checked table. The renamer can resolve the regular term
Name without reserving a table Name. The local demand scheduler solves
the binding before checking the consumer. Use the existing indexed
checker on the solved Core at this point, before the consumer could
introduce an uninterpreted family for the call.

Check only retained-only signatures in the Core closure of these demands.
The indexed checker checks the body, including exact callee identity,
nominal argument kinds, and rule dependencies. The post-simplification
check also applies to these early tables. If a U: family already exists
for the owner, keep its identity and leave it to the existing fallback.
-}

-- | Check only an independent producer fragment before family equations.
-- See Note [Independent producers for family equations].
tcIndependentFamilyProducersWith :: [DerivInfo] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                                 -> ((TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv))
                                 -> TcM (TcGblEnv, TcLclEnv)
tcIndependentFamilyProducersWith prev_deriv demands group@HsGroup
  { hs_valds = XValBindsLR (HsVBG binds sigs), hs_tyclds = groups } finish = do
    env <- getGblEnv
    plugins <- readTcRef (tcg_plugins env)
    let roots = mkNameSet (map fst demands)
        pending = concatMap instance_uses (concatMap group_instds groups)
        instance_uses inst = case unLoc inst of
          TyFamInstD {tfid_inst = equation@TyFamInstDecl
            {tfid_eqn = FamEqn {feqn_tycon = L _ family}}}
            | not (nameIsLocalOrFrom (tcg_semantic_mod env) family) ->
                [(getLocA inst, localUses roots equation)]
          ClsInstD {cid_inst = ClsInstDecl
            {cid_ext = (_, HsNestedGroup {ng_tyfam_insts = equations})}} ->
              [(getLocA rhs, localUses roots rhs)
              | L _ TyFamInstDecl {tfid_eqn = FamEqn {feqn_rhs = rhs}} <- equations]
          _ -> []
        in_equation (name, loc) (inst_loc, uses) = loc `isSubspanOf` inst_loc && name `elem` uses
        selected = [d | d <- demands, any (in_equation d) pending]
        ordinary_solver = null (solverTcMPlugins plugins) && null (defaultingTcMPlugins plugins) &&
                          isNullUFM (rewriterTcMPlugins plugins)
    let this_mod = tcg_semantic_mod env
        data_groups = mkNameEnv
          [(tcdName (unLoc decl), tg) | tg <- groups, decl <- group_tyclds tg]
        constructor_owners = mkNameEnv
          [(con, tcdName (unLoc decl))
          | tg <- groups, decl@(L _ DataDecl{tcdDataDefn = defn}) <- group_tyclds tg
          , DataTypeCons False cons <- [dd_cons defn], con_decl <- cons, L _ con <- getConNames (unLoc con_decl)]
        value_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds group))
        closed_family_uses decl@(L _ FamDecl{tcdFam = FamilyDecl
          {fdLName = L _ family, fdInfo = ClosedTypeFamily _ (Just equations)}})
          | null (localUses value_names decl)
          , all (not . elemNameSet family . externalDeclUses . feqn_rhs . unLoc) equations =
              Just (delFromNameSet (externalDeclUses decl) family)
        closed_family_uses _ = Nothing
        early_type_dependencies name
          | not (nameIsLocalOrFrom this_mod name) = Right emptyNameSet
          -- An earlier source-table stage can move a local TyClGroup into
          -- tcg_type_env while remaining groups still list it in group_ext.
          | not (name `elemNameEnv` data_groups)
          , Just (ATyCon tc) <- lookupTypeEnv (tcg_type_env env) name
          , independentDataKind tc = Right emptyNameSet
          | otherwise = case lookupNameEnv data_groups name of
              Just tg
                | Just fv_sets <- traverse early_decl_uses (group_tyclds tg)
                , null (group_instds tg)
                , let decls = group_tyclds tg
                      signatures = group_kisigs tg
                , isSingleton decls || all (not . isFamilyDecl . unLoc) decls
                , null (localUses value_names signatures)
                , not (hasSplice (decls, signatures)) ->
                    Right (unionNameSets (group_ext tg : externalDeclUses signatures : fv_sets))
              _ -> Left "a type declaration dependency"
        early_decl_uses decl
          | Just refs <- closed_family_uses decl = Just refs
          | L _ SynDecl{tcdTyVars = tvs, tcdRhs = rhs} <- decl
          , Just params <- traverse ordinary_parameter (hsQTvExplicit tvs) =
              independentTypeRefs (mkNameSet params) rhs
          | otherwise = independentDataDecl decl
        ordinary_parameter (L _ b@HsTvb{tvb_flag = HsBndrRequired{}, tvb_kind = HsBndrNoKind{}}) =
          hsTyVarName b
        ordinary_parameter _ = Nothing
        type_prerequisites constructors signature_types =
          either (const Nothing) Just $
            closeLocalNames early_type_dependencies emptyNameSet
              (nameSetElemsStable signature_types ++
               mapMaybe (lookupNameEnv constructor_owners) (nameSetElemsStable constructors))
        check_data_import name
          | name `hasKey` liftedTypeKindTyConKey = pure True
          | isTyConName name = do
              thing <- tcLookupGlobal name
              pure $ case thing of
                ATyCon tc -> independentDataKind tc
                _ -> False
          | otherwise = pure False
    candidate <- case independentClosure this_mod constructor_owners binds sigs (map fst selected) of
      Just (names, constructors, imported, signature_types)
        | not (null selected), ordinary_solver
        , Just prerequisites <- type_prerequisites constructors signature_types -> do
            let local_data = filterNameSet (nameIsLocalOrFrom this_mod) prerequisites
                imported_data = prerequisites `minusNameSet` local_data
            checked_data <- and <$> traverse check_data_import (nameSetElemsStable imported_data)
            if checked_data then do
              verified <- traverse independentImport (nameSetElemsStable imported)
              pure ((names, constructors, local_data,) . mkNameSet <$> sequence verified)
            else pure Nothing
      _ -> pure Nothing
    case candidate of
      Just (names, constructors, data_names, imported) -> do
        let (early_groups, rest_groups) = partition
              (any ((`elemNameSet` data_names) . tcdName . unLoc) . group_tyclds) groups
            (early_binds, rest_binds) = partition (any (selectedBind names) . snd) binds
            (early_sigs, rest_sigs) = splitSignatures names sigs
            early = emptyRnGroup { hs_tyclds = early_groups
                                 , hs_valds = XValBindsLR (HsVBG early_binds early_sigs) }
            rest = group { hs_tyclds = rest_groups
                         , hs_valds = XValBindsLR (HsVBG rest_binds rest_sigs) }
        (envs@(early_env, _), wanted) <- captureTopConstraints (tcTopSrcDeclGroup early)
        restoreEnvs envs $ do
          evs <- withLaterHoleSigIds (hsGroupTopSigs rest) wanted (checkNoErrs (simplifyTop wanted))
          checked@(definitions, _) <- localOpenDefinitions selected
            (tcg_ev_binds early_env `unionBags` evs) (tcg_binds early_env)
          workers <- traverse independentImport (nameSetElemsStable constructors)
          let allowed = unionNameSets [names, imported, mkNameSet (catMaybes workers)]
              planned_types = mkNameSet
                [tcdName decl | tg <- early_groups, L _ decl <- group_tyclds tg,
                               isFamilyDecl decl || isSynDecl decl]
          unless (all isJust workers && isEmptyBag evs &&
                    all (independentCore planned_types allowed . snd)
                        (nonDetNameEnvElts definitions)) $
            rejectLocalOpen selected "The checked producer requires evidence outside the independent fragment."
          addTopEvBinds evs $ withLocalOpenDefinitions checked $
            tcTopSrcDeclsThenWith prev_deriv (filter (not . (`elemNameSet` names) . fst) demands) rest finish
      _ -> tcLocalOpenGroupWith prev_deriv demands group finish
tcIndependentFamilyProducersWith prev_deriv demands group finish =
  tcLocalOpenGroupWith prev_deriv demands group finish

-- | Select ordinary declarations and retain resolved dependencies omitted
-- from the local SCC graph, including references to imported families.
independentDataDecl :: LTyClDecl GhcRn -> Maybe NameSet
independentDataDecl (L _ DataDecl
  { tcdDExt = DataDeclRn{tcdFVs = fvs}, tcdModifiers = []
  , tcdTyVars = HsQTvs{hsq_explicit = params}
  , tcdDataDefn = HsDataDefn{dd_derivs = [], dd_ctxt = Nothing, dd_kindSig = Nothing,
                            dd_cons = DataTypeCons False cons} })
  | all bare_binder params, all vanilla_con cons =
      let bound = mkNameSet (mapMaybe (hsTyVarName . unLoc) params)
      in Just (fvs `minusNameSet` bound)
  where
    bare_binder (L _ HsTvb{tvb_kind = HsBndrNoKind _}) = True
    bare_binder _ = False
    vanilla_con (L _ ConDeclH98{con_modifiers = [], con_telescope = []}) = True
    vanilla_con _ = False
independentDataDecl _ = Nothing

-- | Close a producer over independent signatures and lexical applications.
independentClosure :: Module -> NameEnv Name -> [(RecFlag, [LHsBind GhcRn])] -> [LSig GhcRn]
                   -> [Name] -> Maybe (NameSet, NameSet, NameSet, NameSet)
independentClosure this_mod constructors binds sigs roots = do
    names <- foldM (visit emptyNameSet) emptyNameSet roots
    let local = filterNameSet (nameIsLocalOrFrom this_mod) names
    let local_cons = filterNameSet (`elemNameEnv` constructors) local
        local_binds = local `minusNameSet` local_cons
    signature_types <- traverse (fmap snd . signature) (nameSetElemsStable local_binds)
    pure (local_binds, local_cons, names `minusNameSet` local, unionNameSets signature_types)
  where
    signatures = signaturesByOwner sigs
    functions = mkNameEnv
      [(name, matches) | (NonRecursive, [L _ FunBind{fun_id = L _ name, fun_matches = matches}]) <- binds]

    -- Complete signatures can split a mutually recursive group for typing.
    -- Check cycles in the resolved body dependencies too.
    visit active done name
      | name `elemNameSet` done = Just done
      | name `elemNameSet` active = Nothing
      | otherwise = do
          refs <- deps name
          checked <- foldM (visit (extendNameSet active name)) done (nameSetElemsStable refs)
          pure (extendNameSet checked name)

    deps name
      | name `elemNameEnv` constructors = Just emptyNameSet
      | isExternalName name, not (nameIsLocalOrFrom this_mod name) = Just emptyNameSet
      | Just matches <- lookupNameEnv functions name
      , Just (tyvars, _) <- signature name
      , Just refs <- match_refs tyvars emptyNameSet matches
      = Just refs
      | otherwise = Nothing

    signature name
      | let pragmas = fromMaybe [] (lookupNameEnv signatures name)
      , all ordinary_pragma pragmas = independent_signature (filter is_type_sig pragmas)
      | otherwise = Nothing

    is_type_sig TypeSig{} = True
    is_type_sig _ = False
    ordinary_pragma TypeSig{} = True
    ordinary_pragma InlineSig{} = True
    ordinary_pragma _ = False

    independent_signature [] = Just (emptyNameSet, emptyNameSet)
    independent_signature [TypeSig _ [] _ (HsWC _ (L _ HsSig
      { sig_bndrs = outer, sig_body = body }))]
      | Just params <- signature_binders outer
      , let bound = mkNameSet params
      , Just refs <- independentTypeRefs bound body = Just (bound, refs)
    independent_signature _ = Nothing
    signature_binders HsOuterImplicit{hso_ximplicit = quantified} = Just quantified
    signature_binders HsOuterExplicit{hso_matchability = Nothing, hso_bndrs = quantified} =
      traverse bare_binder quantified
    signature_binders _ = Nothing
    bare_binder (L _ b@HsTvb {tvb_kind = HsBndrNoKind _}) = hsTyVarName b
    bare_binder _ = Nothing
    arrow_type params ty = case unLoc (ignoreParens ty) of
      HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) input result ->
        arrow_type params input && arrow_type params result
      HsTyVar _ NotPromoted (L _ (WithUserRdr _ n)) -> n `elemNameSet` params
      _ -> False

    match_refs tyvars locals (MG {mg_alts = L _ [L _ Match
      { m_pats = L _ pats
      , m_grhss = GRHSs _ (L _ (GRHS _ [] rhs) :| []) (L _ EmptyLocalBinds{}) }]}) = do
      binders <- traverse pat_binders pats
      expr_refs tyvars (locals `unionNameSet` mkNameSet (catMaybes binders)) rhs
    match_refs _ _ _ = Nothing
    pat_binders (L _ (VarPat _ (L _ n))) = Just (Just n)
    pat_binders (L _ WildPat{}) = Just Nothing
    pat_binders (L _ (ParPat _ p)) = pat_binders p
    pat_binders _ = Nothing
    expr_refs tyvars locals (L _ expr) = case expr of
      HsVar _ (L _ (WithUserRdr _ n)) ->
        Just (if n `elemNameSet` locals then emptyNameSet else unitNameSet n)
      HsPar _ e -> recur e
      HsApp _ fun arg -> unionNameSet <$> recur fun <*> recur arg
      HsLam _ LamSingle matches -> match_refs tyvars locals matches
      ExprWithTySig _ e (HsWC [] (L _ HsSig
        { sig_bndrs = HsOuterImplicit{hso_ximplicit = []}, sig_body = ty }))
        | arrow_type tyvars ty -> recur e
      _ -> Nothing
      where
        recur = expr_refs tyvars locals

-- | Read dependencies in an ordinary producer signature or synonym RHS.
independentTypeRefs :: NameSet -> LHsType GhcRn -> Maybe NameSet
independentTypeRefs params ty = case unLoc (ignoreParens ty) of
  HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) input result ->
    unionNameSet <$> recur input <*> recur result
  HsAppTy _ fun arg -> unionNameSet <$> recur fun <*> recur arg
  HsTyVar _ NotPromoted (L _ (WithUserRdr _ n))
    | n `elemNameSet` params -> Just emptyNameSet
    | isTyConName n, isExternalName n -> Just (unitNameSet n)
  _ -> Nothing
  where
    recur = independentTypeRefs params

-- | Verify an imported occurrence and return the name found in checked Core.
independentImport :: Name -> TcM (Maybe Name)
independentImport name = do
    thing <- tcLookupGlobal name
    pure $ case thing of
      AnId ident
        | independentType emptyNameSet (idType ident) -> Just (idName ident)
      AConLike (RealDataCon con)
        | isJust (independentDataFields con (mkTyVarTys (dataConUnivTyVars con))) ->
            Just (idName (dataConWorkId con))
      _ -> Nothing

-- | Admit only boxed ordinary datatypes with a telescope of Type binders.
independentDataKind :: TyCon -> Bool
independentDataKind tc =
  isVanillaAlgTyCon tc && isBoxedDataTyCon tc && isGenerativeTyCon tc Nominal &&
  independentConstant liftedTypeKind (tyConResKind tc) &&
  all (\v -> isTyVar v && independentConstant liftedTypeKind (varType v)) (tyConTyVars tc)

-- | Match a constructor whose user arguments and worker arguments agree.
independentDataFields :: DataCon -> [Type] -> Maybe [Type]
independentDataFields con parameters
  | independentDataKind (dataConTyCon con)
  , dataConUserTyVars con == dataConUnivTyVars con =
      openDataConFieldTypes con parameters
  | otherwise = Nothing

-- | Recheck pre-optimisation Core emitted by the source fragment.
independentCore :: NameSet -> NameSet -> CoreExpr -> Bool
independentCore planned_types producers = go emptyNameSet emptyNameSet
  where
    valid_type = independentTypeWith planned_types

    go tyvars locals expression
      | (Core.Var worker, args) <- Core.collectArgs expression
      , Just con <- isDataConWorkId_maybe worker =
          getName worker `elemNameSet` producers &&
          let (types, fields) = span Core.isTyCoArg args
          in case traverse core_type types of
            Just parameters
              | Just field_types <- independentDataFields con parameters ->
                  equalLength fields field_types &&
                  and (zipWith (\expr kind -> exprType expr `eqType` kind) fields field_types) &&
                  all (valid_type tyvars) parameters &&
                  all (go tyvars locals) fields
            _ -> False
    go tyvars locals (Core.Var v)
      | getName v `elemNameSet` locals =
          valid_type tyvars (varType v)
      | getName v `elemNameSet` producers =
          valid_type emptyNameSet (varType v)
      | otherwise = False
    go tyvars locals (Core.Lam v body)
      | isTyVar v, independentConstant liftedTypeKind (varType v) =
          go (extendNameSet tyvars (getName v)) locals body
      | term_binder tyvars v = go tyvars (extendNameSet locals (getName v)) body
      | otherwise = False
    go tyvars locals (Core.App fun operand) = go tyvars locals fun && go tyvars locals operand
    go tyvars locals (Core.Let (Core.NonRec v rhs) body) =
      independent_let tyvars locals v rhs body
    -- The singleton inferred AbsBinds path in dsAbsBinds emits mkLetRec.
    -- Check its RHS without the monomorphic binder in scope.
    go tyvars locals (Core.Let (Core.Rec [(v, rhs)]) body) =
      independent_let tyvars locals v rhs body
    go tyvars locals (Core.Cast body co)
      | not (isEmptyNameSet planned_types)
      , let lhs = coercionLKind co
            rhs = coercionRKind co
            normalize = reductionReducedType . normaliseType
                          emptyFamInstEnvs Nominal
      , valid_type tyvars lhs
      , valid_type tyvars rhs
      , normalize lhs `eqType` normalize rhs =
          go tyvars locals body
    go tyvars locals (Core.Case scrut binder case_ty alts@(_ : _))
      | term_binder tyvars binder
      , exprType scrut `eqType` varType binder
      , valid_type tyvars case_ty
      , go tyvars locals scrut
      , Just (tc, tc_args) <- splitTyConApp_maybe (varType binder)
      , independentDataKind tc && equalLength tc_args (tyConTyVars tc) && all (valid_type tyvars) tc_args
      , let expected_cons = tyConDataCons tc
            check_alt (Core.Alt (Core.DataAlt dc) fs rhs)
              | Just ftys <- independentDataFields dc tc_args
              , equalLength fs ftys && all (term_binder tyvars) fs
              , and (zipWith eqType (map varType fs) ftys)
              = Just (dc, go tyvars (extendNameSetList locals (map getName fs)) rhs)
            check_alt _ = Nothing
      , Just pairs <- traverse check_alt alts
      , let (dcs, ok_rhss) = unzip pairs
      , equalLength dcs expected_cons && mkNameSet (map getName dcs) == mkNameSet (map getName expected_cons)
      = and ok_rhss
    go tyvars _ (Core.Type ty) = valid_type tyvars ty
    go _ _ _ = False

    independent_let tyvars locals v rhs body =
      term_binder tyvars v && not (getName v `elemNameSet` producers) &&
      go tyvars locals rhs &&
      go tyvars (extendNameSet locals (getName v)) body

    term_binder tyvars v =
      isId v && not (isCoVar v) && independentConstant manyDataConTy (idMult v) &&
      valid_type tyvars (varType v)

    core_type (Core.Type ty) = Just ty
    core_type _ = Nothing

-- | Check variables, ordinary arrows and generative boxed data types.
independentType :: NameSet -> Type -> Bool
independentType = independentTypeWith emptyNameSet

independentTypeWith :: NameSet -> NameSet -> Type -> Bool
independentTypeWith planned_types = check
  where
    check tyvars (TyVarTy var) = getName var `elemNameSet` tyvars
    check tyvars FunTy{ft_af = FTF_T_T, ft_ma = ma, ft_mult = mult,
                                 ft_arg = input, ft_res = result} =
      independentConstant unmatchableDataConTy ma && independentConstant manyDataConTy mult &&
      check tyvars input && check tyvars result
    check tyvars (ForAllTy ma (Bndr var (Invisible _)) body) =
      independentConstant unmatchableDataConTy ma && isTyVar var &&
      independentConstant liftedTypeKind (varType var) &&
      check (extendNameSet tyvars (getName var)) body
    check tyvars ty@(TyConApp tc args)
      | tyConName tc `elemNameSet` planned_types
      , Just expanded <- coreView ty =
          check tyvars expanded
      | lengthIs args (tyConArity tc)
      , independentDataKind tc ||
        (isTypeFamilyTyCon tc && tyConName tc `elemNameSet` planned_types) =
          all (check tyvars) args
    check _ ty = independentConstant liftedTypeKind ty

-- | Match a wired-in type constant without ignoring casts in its arguments.
independentConstant :: Type -> Type -> Bool
independentConstant expected actual
  | TyConApp left xs <- coreFullView expected
  , TyConApp right ys <- coreFullView actual =
      left == right && equalLength xs ys && and (zipWith independentConstant xs ys)
  | otherwise = False

{- Note [Independent producers for family equations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An imported family can be named by an imported signature or a class
instance. A renamed name closure alone cannot justify moving an ordinary
producer ahead of that family's equation. Check a separate early batch
with lexical lambda/application bindings. An expression signature may
mention only ordinary arrows and the producer's scoped type variables.
Reject named types, wildcards and newly quantified annotation variables,
and syntax with overloaded operations. An imported Id
can enter this batch if its entire declared type is independent.
Check all binder kinds, argument types and arrow metadata. This
check uses its interface, without evaluating or certifying its body.
Imported data constructors have a source DataCon Name and a distinct
Core worker Name. Match that worker at its exact saturated application,
and check the representation and lazy field types. A generative boxed
datatype can appear in an imported type when the constructor kind
telescope is independent too. The observer checks the body and source
RULE dependencies only if the checked producer needs the imported Id.

For example, in "keep x = const x (hidden Proxy)", the dictionary for
hidden may change when the family equation comes into scope. Observing
that keep returns x cannot establish which dictionary GHC selected.
Even an ignored type annotation may use the very equation we are
checking. Inspect the renamed syntax before desugaring can erase it.
Compare resolved names. A type with the same spelling as a producer's
type variable can resolve to a different binder.

Check the ordinary bindings and solve them without the candidate
equation. Keep normal top-level inference for an unsigned binding.
The source dependency graph still excludes recursive SCCs. Check
each inferred monomorphic binding and its wrapper in the solved Core
before observing the actual producer body.

A constructor in the producer can require a local datatype. Move its
entire renamed type SCC, including role annotations, before checking
the producer. Follow the local dependencies in group_ext. Also check
DataDeclRn.tcdFVs, which retains imported references omitted from
group_ext. An imported family in a field can depend on the pending
equation. Reject it before moving any group. The regular source checker
then receives the remaining type groups and all instances, methods,
defaults and deriving declarations.

An associated equation can also use an independent local producer.
Select calls in the right-hand side only. Keep the entire class instance
in the regular pass. That pass checks its head and equations before
its methods. The early producer cannot use a dictionary that would
depend on the pending equation.
A signed producer can name a closed type family in an input or result.
Use those resolved names as additional roots of the same type SCC
closure. Check the family's declaration, its standalone kind signature
and their external references. Keep the signature with its group.
The wired-in Type synonym in the signature has no declaration dependency.
A recursive family or a cycle through another family blocks the split.
A local synonym with ordinary binders and a checked RHS can also
belong to the closure. Follow every dependency in it before moving
the group, including arguments that synonym expansion could erase.
The ordinary type checker still checks arity and synonym cycles.
Expand only the planned synonyms when validating the solved Core.
An imported open family in the transitive closure blocks the split,
even when it occurs only in a field of an unused constructor.

The checked Core may contain a cast from a planned closed family to
its reduced type. Validate the endpoints by nominal normalization with
empty open family instance environments. This check cannot use the
postponed equation or an unrelated instance. Restrict the planned
closed families to nonrecursive declarations before normalizing.
The source annotation and imported Id checks still use the original
family-free fragment.

With a typechecker plugin, the early batch could have effects or solve
constraints differently. Use the ordinary declaration order in that case.
-}

-- | Stage non-mutual and mutual local source tables while accumulating deferred deriving.
-- See Note [Deriving for early source tables] and
-- Note [Staging mutually recursive large eliminations].
tcTopSrcTablesWith :: [DerivInfo] -> HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcTablesWith prev_deriv =
  tcTopSrcTablesCont False prev_deriv [] $ \derivs methods extra_demands g ->
    if null extra_demands
      then do
        (envs, _, _) <- tcTopSrcDeclGroupWithMethods Nothing (DeriveAll derivs) g
        withDeferredMethods methods pure envs
      else do
        checkLocalOpenDeferrals extra_demands
        tcIndependentFamilyProducersWith derivs extra_demands g (withDeferredMethods methods pure)

-- | Instance methods that an early batch leaves for a later batch: the
-- default-method Ids, the class declarations and the instance declarations.
type DeferredMethods = ([Id], [LTyClDecl GhcRn], [InstInfo GhcRn])

-- | Check deferred instance methods in the given environments, then continue.
withDeferredMethods :: [DeferredMethods]
                    -> ((TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv))
                    -> (TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv)
withDeferredMethods [] finish envs = finish envs
withDeferredMethods methods finish envs = restoreEnvs envs $
  tcExtendGlobalValEnv (concat [ids | (ids, _, _) <- methods]) $ do
    bindings <- tcInstDecls2 (concat [classes | (_, classes, _) <- methods])
                             (concat [infos | (_, _, infos) <- methods])
    (env, lcl) <- getEnvs
    env' <- installForgetMTyCons (env { tcg_binds = tcg_binds env ++ bindings })
    finish (env', lcl)

-- | Return 'True' when any typechecker plugin is active in 'HscEnv'.
hasTcPlugins :: TcM Bool
hasTcPlugins =
  not . null . catMaybes . flip mapPlugins tcPlugin . hsc_plugins <$> getTopEnv

-- | Check the early source-table batches of a group, then call the
-- continuation on the last batch. The continuation receives the deferred
-- deriving clauses and instance methods of the early batches. It checks the
-- methods after the last batch with 'withDeferredMethods'.
tcTopSrcTablesCont :: Bool -> [DerivInfo] -> [DeferredMethods]
                   -> ([DerivInfo] -> [DeferredMethods] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                       -> TcM (TcGblEnv, TcLclEnv))
                   -> HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcTablesCont has_open_demands prev_deriv prev_methods finish_cont group =
    tcTopSrcTablesContWith group_names emptyNameSet has_open_demands prev_deriv prev_methods finish_cont group
  where
    -- Remainders remove whole type declaration groups or change only their
    -- instances. A new renamed splice group starts with a new cache.
    group_names = mkNameEnv
      [ (tcdName (unLoc first), sourceTypeGroupNames tg)
      | tg <- hs_tyclds group, first : _ <- [group_tyclds tg] ]

-- | Reuse the renamed name lists while checking each successive remainder.
tcTopSrcTablesContWith :: NameEnv [Name] -> NameSet -> Bool -> [DerivInfo] -> [DeferredMethods]
                       -> ([DerivInfo] -> [DeferredMethods] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                           -> TcM (TcGblEnv, TcLclEnv))
                       -> HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcTablesContWith group_names early_fam_deps has_open_demands prev_deriv prev_methods finish_cont group = do
    enabled <- xoptM LangExt.DependentTypes
    env <- getGblEnv
    has_tc_plugins <- hasTcPlugins
    strict_mode <- xoptM LangExt.Strict
    hpc_mode <- goptM Opt_Hpc
    defer_on <- or <$> sequence
      [ goptM Opt_DeferTypeErrors
      , goptM Opt_DeferTypedHoles
      , goptM Opt_DeferOutOfScopeVariables ]
    blocked_fam_ext <- if enabled
                         then externalNamesMentioningFamilies env
                                (localFamInstHeads (hs_tyclds group) `unionNameSet` early_fam_deps)
                         else pure emptyNameEnv
    stage_family_values <- if enabled && null prev_deriv && not (strict_mode || hpc_mode || defer_on)
      then do
        plugins <- readTcRef (tcg_plugins env)
        pure (null (solverTcMPlugins plugins) && null (defaultingTcMPlugins plugins)
              && isNullUFM (rewriterTcMPlugins plugins))
      else pure False
    let use = TableInType (sourceTableExternalTyConOk env) blocked_fam_ext early_fam_deps
                          stage_family_values
        finish = finish_cont prev_deriv prev_methods []
        specialised_in grp = mkNameSet
          [ b
          | XValBindsLR (HsVBG _ sigs) <- [hs_valds grp]
          , L _ s <- sigs
          , b <- case s of
                   SpecSig _ (L _ n) _ _ -> [n]
                   SpecSigE n _ _ _      -> [n]
                   _                     -> [] ]
    case if enabled then splitLocalSourceTables use (tcg_dus env) group else Nothing of
      Nothing -> finish group
      Just (needed, early0, rest0) -> do
        let early_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds early0))
        if isEmptyNameSet early_names
          then case splitMutualLargeElim group_names env needed group of
                 Just stage -> tcMutualLargeElimStageCont group_names early_fam_deps has_open_demands
                                 prev_deriv prev_methods finish_cont stage
                 Nothing
                   | has_open_demands -> finish group
                   | otherwise -> do
                       let unresolved =
                             [ (term, family)
                             | (term, family) <- needed
                             , not (family `elemNameEnv` tcg_type_env env) ]
                           grp_spec = specialised_in group
                           -- A large elimination can also become an opaque
                           -- U: head. See Note [Uninterpreted term
                           -- applications for TcPlugins] in GHC.Tc.Gen.HsType.
                           can_demote =
                             not (null unresolved)
                             && not defer_on
                             && (has_tc_plugins
                                 || (not strict_mode
                                     && not hpc_mode
                                     && all (\(t, _) -> not (t `elemNameSet` grp_spec)) unresolved))
                       if can_demote
                         then finish_cont prev_deriv prev_methods [(t, nameSrcSpan t) | (t, _) <- unresolved] group
                         else do
                           for_ needed $ \(term, family) ->
                             unless (family `elemNameEnv` tcg_type_env env) $
                               setSrcSpan (nameSrcSpan term) (addErr (TcRnNoSourceTable term))
                           failIfErrsM
                           finish group
          else do
            -- See Note [Deriving for early source tables] and
            -- Note [Instances in early source-table batches] in GHC.Rename.Module.
            (early, rest, held) <- holdBackOverlappingInstances early0 rest0
            let rest_ty_names = mkNameSet (hsTyClForeignBinders (hs_tyclds rest) [])
                rest_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds rest))
                             `unionNameSet` rest_ty_names
                blocked = held `unionNameSet` restInstanceClasses rest_ty_names rest
            ((envs@(early_env, _), early_methods, deriving_info), wanteds) <- captureTopConstraints $
              tcTopSrcDeclGroupWithMethods (Just rest_names) (DeriveReady blocked prev_deriv) early
            let methods = prev_methods ++ [ m | Just m@(_, _, infos) <- [early_methods], not (null infos) ]
            restoreEnvs envs $ do
              evs <- withLaterHoleSigIds (hsGroupTopSigs rest) wanteds (simplifyTop wanteds)
              (ordinary, companions, helpers) <- sourceTablesWithMappers True early_names evs early_env
              let known = mkNameSet (map (tyConName . snd) ordinary)
                  witness_owners = mkNameSet
                    [idName owner | bind <- tcg_binds early_env
                                  , owner <- collectHsBindBinders CollNoDictBinders (unLoc bind)
                                  , idName owner `elemNameSet` early_names
                                  , isMonomorphicRetainedWitness owner]
                  witnesses = [(term, nameSrcSpan term)
                              | (term, family) <- needed, not (family `elemNameSet` known)
                              , term `elemNameSet` witness_owners]
              cases <- if null witnesses then pure [] else do
                -- See Note [Scheduling a retained witness projection].
                checkLocalOpenDeferrals witnesses
                failIfErrsM
                (cores, _) <- localOpenDefinitions witnesses (tcg_ev_binds early_env `unionBags` evs) (tcg_binds early_env)
                let wanted_names = mkNameSet (map fst witnesses)
                    selected (owner, _) = idName owner `elemNameSet` wanted_names
                sourceRetainedWitnessTables (filterNameEnv selected cores)
              let tables = ordinary ++ cases
                  found = mkNameSet (map (tyConName . snd) tables)
                  used_in_early = mkNameSet (localUses (mkNameSet (map snd needed)) early)
              local_defs@(local_def_map, _) <-
                if not defer_on
                  then tryTcDiscardingErrs (pure (emptyNameEnv, emptyNameEnv))
                         (opportunisticOpenDefinitions
                           (tcg_ev_binds early_env `unionBags` evs) (tcg_binds early_env))
                  else pure (emptyNameEnv, emptyNameEnv)
              let early_spec = specialised_in early
                  no_pat_error nm = case lookupNameEnv local_def_map nm of
                    Just (_, rhs) ->
                      not (any (`hasKey` patErrorIdKey) (exprSomeFreeVarsList isId (pruneDeadNonRecLets rhs)))
                    Nothing       -> False
                  -- See Note [Fallback for uncertified local source functions]
                  -- in GHC.Tc.Gen.SourceTable.
                  open_fallback nm =
                    not (nm `elemNameSet` early_spec) && not strict_mode && not hpc_mode
                  only_closed_in_rest fam = closedSourceFamilyUsesIn rest fam
              for_ needed $ \(term, family) ->
                when (term `elemNameSet` early_names || family `elemNameSet` used_in_early) $
                  unless (family `elemNameSet` found
                          || (not (family `elemNameSet` used_in_early)
                              && term `elemNameEnv` local_def_map
                              && (has_tc_plugins
                                  || open_fallback term
                                  || (no_pat_error term && only_closed_in_rest family)))) $
                    setSrcSpan (nameSrcSpan term) (addErr (TcRnNoSourceTable term))
              failIfErrsM
              addTopEvBinds evs $ do
                tables_env0 <- installEarlyTables (tables, companions, helpers)
                tables_env  <- installUninterpEquationTables False tables_env0
                setGblEnv tables_env $
                  withLocalOpenDefinitions local_defs $
                    -- The early batch got prev_deriv, and deriving_info returns the rest of it.
                    tcTopSrcTablesContWith group_names
                      (earlyDataFamilyDependencies (hs_tyclds early) early_fam_deps)
                      has_open_demands deriving_info methods finish_cont rest

-- | Return the early instances of a class to the rest group when the class
-- has an instance that stays in the rest group, and some instance of the
-- class has an OVERLAPPABLE, OVERLAPPING or OVERLAPS mode.
-- Also return the classes of the returned instances.
-- See Note [Instances in early source-table batches] in GHC.Rename.Module.
holdBackOverlappingInstances :: HsGroup GhcRn -> HsGroup GhcRn
                             -> TcM (HsGroup GhcRn, HsGroup GhcRn, NameSet)
holdBackOverlappingInstances early rest = do
    inst_envs <- tcGetInstEnvs
    flag_overlap <- xoptM LangExt.OverlappingInstances
    let imported_overlap name = do
          cls <- tcLookupClass name
          pure (any (can_overlap . overlapMode . is_flag) (classInstances inst_envs cls))
        risky name
          | flag_overlap || any (local_overlap name) (early_insts ++ rest_insts) = pure True
          | otherwise = imported_overlap name
    held <- mkNameSet <$> filterM risky (nameSetElemsStable shared)
    let back tg = null (group_tyclds tg)
                  && any (maybe False (`elemNameSet` held) . inst_class) (group_instds tg)
        (moved_back, early_tys) = partition back (hs_tyclds early)
    pure (early { hs_tyclds = early_tys }, rest { hs_tyclds = hs_tyclds rest ++ moved_back }, held)
  where
    early_insts = [ inst | tg <- hs_tyclds early, null (group_tyclds tg), inst <- group_instds tg ]
    rest_insts  = [ inst | tg <- hs_tyclds rest, inst <- group_instds tg ]
    -- Some attached deriving clauses of the early group can go to a later
    -- batch, so count all of them.
    later_classes = mkNameSet (mapMaybe inst_class rest_insts ++ deriv_classes rest ++ deriv_classes early)
    shared = mkNameSet (mapMaybe inst_class early_insts) `intersectNameSet` later_classes

    inst_class :: LInstDecl GhcRn -> Maybe Name
    inst_class (L _ ClsInstD{cid_inst = ClsInstDecl{cid_poly_ty = ty}}) =
      unLocWithUserRdr <$> getLHsInstDeclClass_maybe ty
    inst_class _ = Nothing

    local_overlap name inst@(L _ ClsInstD{cid_inst = ClsInstDecl{cid_overlap_mode = Just (L _ mode)}}) =
      can_overlap mode && inst_class inst == Just name
    local_overlap _ _ = False

    deriv_classes grp =
      [ cls | tg <- hs_tyclds grp
            , L _ DataDecl{tcdDataDefn = HsDataDefn{dd_derivs = clauses}} <- group_tyclds tg
            , L _ HsDerivingClause{deriv_clause_tys = L _ dct} <- clauses
            , ty <- case dct of { DctSingle _ t -> [t]; DctMulti _ ts -> ts }
            , Just cls <- [unLocWithUserRdr <$> getLHsInstDeclClass_maybe ty] ]
      ++ [ cls | L _ DerivDecl{deriv_type = HsWC{hswc_body = ty}} <- hs_derivds grp
               , Just cls <- [unLocWithUserRdr <$> getLHsInstDeclClass_maybe ty] ]

    -- An INCOHERENT or NONCANONICAL instance does not count. See the Note.
    can_overlap :: OverlapMode p -> Bool
    can_overlap Overlappable{} = True
    can_overlap Overlapping{}  = True
    can_overlap Overlaps{}     = True
    can_overlap _              = False

-- | The classes of the instances of the rest group that a derived instance of
-- the early batch can need: class instances and standalone deriving whose
-- head names no type of the rest group. The first argument has the type
-- binders of the rest group. See Note [Deriving for early source tables].
restInstanceClasses :: NameSet -> HsGroup GhcRn -> NameSet
restInstanceClasses rest_ty_names rest = mkNameSet
  [ cls
  | ty <- [ ty | tg <- hs_tyclds rest
               , L _ ClsInstD{cid_inst = ClsInstDecl{cid_poly_ty = ty}} <- group_instds tg ]
          ++ [ ty | L _ DerivDecl{deriv_type = HsWC{hswc_body = ty}} <- hs_derivds rest ]
  , Just cls_occ <- [getLHsInstDeclClass_maybe ty]
  , let cls = unLocWithUserRdr cls_occ
  , not (any (\n -> n /= cls && n `elemNameSet` rest_ty_names) (names_in (getLHsInstDeclHead ty))) ]
  where
    names_in :: Data a => a -> [Name]
    names_in node = maybeToList (cast node) ++ concat (gmapQ names_in node)

-- | The classes that a deriving clause derives.
derivClauseClasses :: LHsDerivingClause GhcRn -> [Name]
derivClauseClasses (L _ HsDerivingClause{deriv_clause_tys = L _ dct}) =
  [ unLocWithUserRdr cls
  | ty <- case dct of { DctSingle _ t -> [t]; DctMulti _ ts -> ts }
  , Just cls <- [getLHsInstDeclClass_maybe ty] ]

-- | Is a name from outside the current module, or already checked?
checkedName :: TcGblEnv -> Name -> Bool
checkedName env n =
  not (isExternalName n) || not (nameIsLocalOrFrom (tcg_semantic_mod env) n)
  || isJust (lookupTypeEnv (tcg_type_env env) n)

-- | The transitive superclasses of each checked class that a deriving clause
-- names. See Note [Deriving for early source tables].
derivSuperclasses :: TcGblEnv -> [DerivInfo] -> TcM (NameEnv [Name])
derivSuperclasses env infos = mkNameEnv <$> mapM supers classes
  where
    classes = nameSetElemsStable $ mkNameSet
      [ cls | info <- infos, clause <- di_clauses info, cls <- derivClauseClasses clause
            , checkedName env cls ]
    supers name = do
      cls <- tcLookupClass name
      let pred = mkClassPred cls (mkTyVarTys (classTyVars cls))
      pure (name, [ getName sc | sc_pred <- transSuperClasses pred
                               , Just (sc, _) <- [getClassPredTys_maybe sc_pred] ])

closedSourceFamilyUsesIn :: HsGroup GhcRn -> Name -> Bool
closedSourceFamilyUsesIn grp fam = check_closed_uses grp
  where
    rest_local_vals = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds grp))
    check_closed_uses :: Data a => a -> Bool
    check_closed_uses node = case cast node :: Maybe (LHsType GhcRn) of
      Just lty -> check_lty [] lty
      Nothing  -> and (gmapQ check_closed_uses node)
    check_lty acc (L _ t) = case t of
      HsParTy _ inner -> check_lty acc inner
      HsAppTy _ fn arg -> check_lty (arg : acc) fn && check_lty [] arg
      HsAppKindTy _ fn k -> check_lty acc fn && check_lty [] k
      HsTyVar _ _ (L _ (WithUserRdr _ nm))
        | nm == fam -> not (null acc) && all closed_ty_arg acc
        | otherwise -> True
      _ -> and (gmapQ check_closed_uses t)
    closed_ty_arg arg =
      not (any (\n -> isInternalName n || isTyVarName n || n `elemNameSet` rest_local_vals)
               (local_ty_names arg))
    local_ty_names :: Data a => a -> [Name]
    local_ty_names node = maybeToList (cast node) ++ concat (gmapQ local_ty_names node)

-- | A signed value binding whose checked equations can be staged.
data LargeElimOwner = LargeElimOwner
  { leo_term    :: Name
  , leo_family  :: Name
  , leo_sig_loc :: SrcSpanAnnA
  , leo_sig     :: LHsSigWcType GhcRn
  , leo_arity   :: Int
  , leo_uses    :: NameSet
  }

-- | Local types and the source tables they need in one recursive stage.
-- See Note [Staging mutually recursive large eliminations].
data MutualLargeElimStage = MutualLargeElimStage
  { mles_owners       :: [LargeElimOwner]
  , mles_pre_tycls    :: [TyClGroup GhcRn]
  , mles_mutual_tycls :: [TyClGroup GhcRn]
  , mles_binds        :: [(RecFlag, LHsBinds GhcRn)]
  , mles_sigs         :: [LSig GhcRn]
  , mles_rest         :: HsGroup GhcRn
  }

{- Note [Staging mutually recursive large eliminations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A logical relation can eliminate an earlier datatype into Type while a
mutual datatype stores that relation in a constructor field:

  data Val = Bot | Arr Val Val | Join Val Val
  data HaltsV (v :: Val) where
    MkHaltsV :: logVLam v -> HaltsV v
  newtype LogArr (v :: Val) (w :: Val) =
    MkLogArr { runLogArr :: HaltsV v -> HaltsV w }
  logVLam :: Val -> Type
  logVLam Bot        = type ()
  logVLam (Arr v w)  = type (LogArr v w)
  logVLam (Join u v) = type (logVLam u, logVLam v)

This cycle is well-founded at the kind level when two conditions hold:
1. Every type in the signature of logVLam is an earlier declaration.
2. Every datatype or synonym in the mutual cycle has a header kind that
   depends only on earlier declarations, not on logVLam.

splitMutualLargeElim selects a stage when no non-mutual table is ready.
Find the strongly connected components of eligible table bodies and
TyClGroups. A table body depends on the type declarations it uses.
A TyClGroup depends on each table that its declarations use. Check the
one-table components first, in the order of the requested tables. More
than one table in a component requires a standalone kind signature for
each type declaration. Those signatures, the declaration headers and the
value signatures must be checkable before any selected table. Use only
the renamed declarations of this splice group.
Each table body can use its own table under the existing certification
rules, or another eligible pending table in the same stage (which
certifyMutualEmbScc checks for mutual size-change termination).

First, check any prerequisite TyClGroups (such as Val). Then check
each explicit value signature and build an abstract family placeholder
(CTF_Abstract) and a TcTyCon of the same kind. Check the mutual
TyClGroups and the value bindings under these placeholders, and
certify all selected tables before publishing any of them. Run fixM
over the mutual TyClGroups with the certified tables rebuilt to point
to the final TyCons. Check the value bindings against those TyCons,
certify the final bindings, and install the tables. Then continue on
the rest of the declaration group.
-}

-- | Identify a mutually recursive stage of local types and source tables.
-- See Note [Staging mutually recursive large eliminations].
splitMutualLargeElim :: NameEnv [Name] -> TcGblEnv -> [(Name, Name)] -> HsGroup GhcRn -> Maybe MutualLargeElimStage
splitMutualLargeElim group_names env needed group@HsGroup
  { hs_valds = XValBindsLR (HsVBG binds sigs)
  , hs_tyclds = tycls }
  | not (null indexed_owners)
  = listToMaybe (mapMaybe build_component components)
  where
    value_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds group))
    sigs_by_owner = signaturesByOwner sigs
    indexed_tgs =
      [ (i, tg { group_instds = [] })
      | (i, tg) <- zip [0 :: Int ..] tycls
      , not (null (group_tyclds tg)) ]
    tg_binders =
      [ (b, i)
      | (i, tg) <- indexed_tgs
      , b <- hsTyClForeignBinders [tg] [] ]
    binder_to_tg = mkNameEnv tg_binders
    all_tg_binders = mkNameSet (map fst tg_binders)
    tg_map = M.fromList indexed_tgs
    tg_deps = M.mapWithKey type_group_deps tg_map
    group_uses names tg =
      let raw = case group_tyclds tg of
            first : _
              | Just refs <- lookupNameEnv group_names (tcdName (unLoc first))
              -> refs
            _ -> sourceTypeGroupNames tg
      in filter (`elemNameSet` names) raw

    type_group_deps idx tg =
      let raw = nameSetElemsStable (group_ext tg)
                ++ group_uses all_tg_binders tg
      in filter (/= idx) (type_group_roots raw)

    close_tgs = foldl' visit
      where
        visit seen i
          | S.member i seen = seen
          | otherwise = foldl' visit (S.insert i seen) (M.findWithDefault [] i tg_deps)

    demanded_terms = mkNameSet
      [ term | (term, fam) <- needed, not (fam `elemNameEnv` tcg_type_env env) ]
    declared_tables = mkOccEnv
      [ (nameOccName f, f)
      | f <- nameSetElemsStable (duDefs (tcg_dus env))
      , isJust (sourceTableTermOcc (nameOccName f))
      , nameModule_maybe f == Just (tcg_semantic_mod env) ]
    all_candidates = needed ++
      [ (term, fam)
      | term <- nameSetElemsStable value_names
      , not (term `elemNameSet` demanded_terms)
      , Just fam <- [lookupOccEnv declared_tables (mkSourceTableOcc (nameOccName term))]
      , not (fam `elemNameEnv` tcg_type_env env) ]
    pending_tables = mkNameSet
      [ fam | (_, fam) <- all_candidates, not (fam `elemNameEnv` tcg_type_env env) ]
    needed_terms = mkNameSet
      [ term | (term, fam) <- all_candidates, fam `elemNameSet` pending_tables ]
    table_uses = M.map (group_uses pending_tables) tg_map
    indexed_owners = zip [0 :: Int ..] (mapMaybe eligible_owner all_candidates)

    eligible_owner :: (Name, Name) -> Maybe LargeElimOwner
    eligible_owner (term, fam_name) = do
      guard (fam_name `elemNameSet` pending_tables)
      fb@FunBind{fun_matches = MG{mg_alts = L _ alts}, fun_ext = fvs} <- lookupNameEnv owner_binds term
      L _ Match{m_pats = L _ pats} : _ <- pure alts
      guard (not (hasSplice fb) && not (hasRnExprHole fb) && all is_emb_ty_match alts)
      (sig_loc, sig_wc) <- find_large_elim_sig term
      let other_values = value_names `delFromNameSet` term
          disallowed_values = value_names `minusNameSet` needed_terms
      guard (isEmptyNameSet (fvs `intersectNameSet` disallowed_values))
      guard (all (\n -> n `elemNameSet` pending_tables || n `elemNameEnv` tcg_type_env env)
                 [ n | n <- nameSetElemsStable fvs
                     , isJust (sourceTableTermOcc (nameOccName n))
                     , nameModule_maybe n == nameModule_maybe term ])
      guard (null (localUses (other_values `unionNameSet` pending_tables) sig_wc))
      pure LargeElimOwner
        { leo_term = term, leo_family = fam_name, leo_sig_loc = sig_loc
        , leo_sig = sig_wc, leo_arity = length pats, leo_uses = fvs }

    type_group_roots names =
      [ i | nm <- names, Just i <- [lookupNameEnv binder_to_tg nm] ]
    sig_roots = type_group_roots . localUses all_tg_binders . leo_sig
    body_roots = type_group_roots . nameSetElemsStable . leo_uses

    owner_by_index = M.fromList indexed_owners
    family_to_owner = mkNameEnv [(leo_family owner, i) | (i, owner) <- indexed_owners]
    owner_ref_to_index = mkNameEnv
      ([(leo_family owner, i) | (i, owner) <- indexed_owners] ++
       [(leo_term owner, i) | (i, owner) <- indexed_owners])

    -- Preserve the one-table stage order. Prefer those stages to any
    -- component that needs several tables.
    components = map snd (sortBy (comparing fst) indexed_components)
    indexed_components =
      [ ((not (null rest), i), (i : rest, S.fromList [j | Left j <- nodes]))
      | CyclicSCC nodes <- stronglyConnCompFromEdgedVerticesOrd (type_nodes ++ body_nodes)
      , i : rest <- [sort [j | Right j <- nodes]] ]
    type_nodes =
      [ let node = Left i
            uses = M.findWithDefault [] i table_uses
            table_deps = [j | n <- uses, Just j <- [lookupNameEnv family_to_owner n]]
        in DigraphNode node node (map Left deps ++ map Right table_deps)
      | (i, deps) <- M.toList tg_deps ]
    body_nodes =
      [ let peer_deps =
              [ j | n <- nameSetElemsStable (leo_uses owner)
                  , Just j <- [lookupNameEnv owner_ref_to_index n]
                  , j /= i ]
        in DigraphNode (Right i) (Right i) (map Left (body_roots owner) ++ map Right peer_deps)
      | (i, owner) <- indexed_owners ]

    build_component (indices, mutual_set) = do
      cycle_owners <- traverse (`M.lookup` owner_by_index) indices
      guard (any ((`elemNameSet` demanded_terms) . leo_term) cycle_owners)
      let sig_tgs = close_tgs S.empty (concatMap sig_roots cycle_owners)
          all_tgs = close_tgs sig_tgs (S.toList mutual_set ++ concatMap body_roots cycle_owners)
          pre_set = all_tgs `S.difference` mutual_set
      guard (S.null (S.intersection sig_tgs mutual_set))
      case indices of
        _ : _ : _ -> guard (all signed_tg (S.toList mutual_set))
        _ -> pure ()
      build_stage cycle_owners pre_set mutual_set

    signed_tg i = case M.lookup i tg_map of
      Just tg -> let ks = mkNameSet (map (standaloneKindSigName . unLoc) (group_kisigs tg))
                 in all ((`elemNameSet` ks) . tcdName . unLoc) (group_tyclds tg)
      Nothing -> False

    build_stage selected_owners pre_set mutual_set = do
      let selected_terms = mkNameSet (map leo_term selected_owners)
          selected_families = mkNameSet (map leo_family selected_owners)
          other_tables = pending_tables `minusNameSet` selected_families
          unfinished = (value_names `minusNameSet` selected_terms) `unionNameSet` other_tables
      guard (all (valid_pre_tg (unfinished `unionNameSet` selected_families)) (S.toList pre_set))
      guard (all (valid_mutual_tg unfinished selected_families) (S.toList mutual_set))
      guard (all (\o -> isEmptyNameSet (leo_uses o `intersectNameSet` unfinished)) selected_owners)
      let pre_tycls    = [ tg | (idx, tg) <- indexed_tgs, S.member idx pre_set ]
          mutual_tycls = [ tg | (idx, tg) <- indexed_tgs, S.member idx mutual_set ]
          moved_set    = S.union pre_set mutual_set
          rest_tycls   = mapMaybe (keep_rest_tg moved_set) (zip [0 :: Int ..] tycls)
          (m_binds, r_binds) = partition (any (selectedBind selected_terms) . snd) binds
          (m_sigs, r_sigs)   = splitSignatures selected_terms sigs
      guard (all (\(_, bs) -> all (selectedBind selected_terms) bs) m_binds)
      let rest_group = group { hs_valds = XValBindsLR (HsVBG r_binds r_sigs)
                             , hs_tyclds = rest_tycls }
      pure MutualLargeElimStage
        { mles_owners       = selected_owners
        , mles_pre_tycls    = pre_tycls
        , mles_mutual_tycls = mutual_tycls
        , mles_binds        = m_binds
        , mles_sigs         = m_sigs
        , mles_rest         = rest_group
        }

    owner_binds = mkNameEnv
      [(b, fb) | (_, grp_binds) <- binds, L _ fb@FunBind{fun_id = L _ b} <- grp_binds]
    type_sigs = extendNameEnvList_C (++) emptyNameEnv
      [(unLoc n, [(loc, wc)]) | L loc (TypeSig _ [] ns wc) <- sigs, n <- ns]

    is_emb_ty_match :: LMatch GhcRn (LHsExpr GhcRn) -> Bool
    is_emb_ty_match (L _ Match{m_pats = L _ (_ : _), m_grhss = GRHSs _ (L _ (GRHS _ [] rhs) :| []) (L _ EmptyLocalBinds{})}) =
      case unLoc (stripParensLHsExpr rhs) of
        HsEmbTy{}         -> True
        HsFunArr{}        -> True
        HsForAll{}        -> True
        HsQual{}          -> True
        HsStar{}          -> True
        HsVar{}           -> True
        HsApp{}           -> True
        HsAppType{}       -> True
        ExplicitTuple{}   -> True
        ExplicitList{}    -> True
        ExprWithTySig{}   -> True
        _                 -> False
    is_emb_ty_match _ = False

    find_large_elim_sig :: Name -> Maybe (SrcSpanAnnA, LHsSigWcType GhcRn)
    find_large_elim_sig target = do
      owner_sigs <- lookupNameEnv sigs_by_owner target
      guard (all allowed_owner_sig owner_sigs)
      [(sig_loc, sig_wc)] <- lookupNameEnv type_sigs target
      guard (isCompleteHsSig sig_wc && not (hasSplice sig_wc))
      let L _ HsSig{sig_body = body} = hswc_body sig_wc
      guard (has_arrow_to_type False body)
      pure (sig_loc, sig_wc)
      where
        allowed_owner_sig TypeSig{}   = True
        allowed_owner_sig InlineSig{} = True
        allowed_owner_sig SCCFunSig{} = True
        allowed_owner_sig _           = False

        has_arrow_to_type seen_arrow ty = case unLoc (ignoreParens ty) of
          HsForAllTy{hst_body = inner} -> has_arrow_to_type seen_arrow inner
          HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) _ cod ->
            has_arrow_to_type True cod
          HsStarTy{} -> seen_arrow
          HsTyVar _ _ (L _ (WithUserRdr _ nm)) ->
            seen_arrow && isLiftedTypeKindTyConName nm
          _ -> False

    valid_pre_tg :: NameSet -> Int -> Bool
    valid_pre_tg unfinished idx = case M.lookup idx tg_map of
      Nothing -> False
      Just tg ->
        let decls = (group_tyclds tg, group_kisigs tg)
        in not (hasSplice decls)
           && null (group_uses unfinished tg)
           && all (ordinary_pre_decl . unLoc) (group_tyclds tg)
      where
        ordinary_pre_decl SynDecl{}   = True
        ordinary_pre_decl FamDecl{}   = True
        ordinary_pre_decl DataDecl{}  = True
        ordinary_pre_decl ClassDecl{} = True
        ordinary_pre_decl _           = False

    valid_mutual_tg :: NameSet -> NameSet -> Int -> Bool
    valid_mutual_tg unfinished families idx = case M.lookup idx tg_map of
      Nothing -> False
      Just tg ->
        let decls = (group_tyclds tg, group_kisigs tg)
        in not (hasSplice decls)
           && null (group_uses unfinished tg)
           && null (localUses families (group_kisigs tg))
           && all (valid_mutual_decl families . unLoc) (group_tyclds tg)

    valid_mutual_decl :: NameSet -> TyClDecl GhcRn -> Bool
    valid_mutual_decl families DataDecl{tcdTyVars = tvs, tcdDataDefn = HsDataDefn{dd_ctxt = ctxt, dd_kindSig = ksig, dd_cons = cons}}
      | valid_cons cons
      = null (localUses families (tvs, ctxt, ksig))
      where
        valid_cons (DataTypeCons False _) = True
        valid_cons NewTypeCon{}           = True
        valid_cons _                      = False
    valid_mutual_decl families SynDecl{tcdTyVars = tvs}
      = null (localUses families tvs)
    valid_mutual_decl _ _ = False

    keep_rest_tg :: S.Set Int -> (Int, TyClGroup GhcRn) -> Maybe (TyClGroup GhcRn)
    keep_rest_tg moved_set (idx, tg)
      | not (S.member idx moved_set) = Just tg
      | null (group_instds tg)       = Nothing
      | otherwise                    = Just tg { group_tyclds = [], group_kisigs = [], group_roles = [] }
splitMutualLargeElim _ _ _ _ = Nothing

-- | Typecheck one mutually recursive large-elimination stage and continue on the remainder.
-- See Note [Staging mutually recursive large eliminations].
tcMutualLargeElimStageCont :: NameEnv [Name] -> NameSet -> Bool -> [DerivInfo] -> [DeferredMethods]
                           -> ([DerivInfo] -> [DeferredMethods] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                               -> TcM (TcGblEnv, TcLclEnv))
                           -> MutualLargeElimStage -> TcM (TcGblEnv, TcLclEnv)
tcMutualLargeElimStageCont group_names early_fam_deps has_open_demands prev_deriv prev_methods finish_cont MutualLargeElimStage
  { mles_owners       = owners
  , mles_pre_tycls    = pre_tycls
  , mles_mutual_tycls = mutual_tycls
  , mles_binds        = mutual_binds
  , mles_sigs         = mutual_sigs
  , mles_rest         = rest_group }
  = do
      (env_pre, th_pre, deriv_pre, evs_pre) <- if null pre_tycls
        then do
          e <- getGblEnv
          pure (e, emptyNameEnv, [], emptyBag)
        else do
          ((e_pre, _, th_p, _, d_pre), wanteds_pre) <-
            captureTopConstraints (tcTyClsInstDecls DeferDeriving pre_tycls [] [] [])
          evs_p <- setGblEnv e_pre (simplifyTop wanteds_pre)
          failIfErrsM
          pure (e_pre, th_p, d_pre, evs_p)

      updLclCtxt (\lcl -> lcl { tcl_th_bndrs = th_pre `plusNameEnv` tcl_th_bndrs lcl }) $
        setGblEnv env_pre $
        addTopEvBinds evs_pre $ do
          headers <- forM owners $ \LargeElimOwner
            { leo_term = term, leo_family = fam_name, leo_sig_loc = sig_loc
            , leo_sig = sig_wc, leo_arity = arity } -> do
              sig_ty <- setSrcSpanA sig_loc (tcHsSigWcType True (FunSigCtxt term NoRRC) sig_wc)
              failIfErrsM
              mb_hdr <- buildPendingLargeElimHeaderWithArity (Just arity) fam_name sig_ty
              case mb_hdr of
                Just (abstract_fam, tc_fam) -> pure (ATyCon abstract_fam, (fam_name, ATcTyCon tc_fam))
                Nothing -> no_source_table term

          let (abstract_fams, kind_env) = unzip headers
              with_abstract e =
                e { tcg_type_env = extendTypeEnvList (tcg_type_env e) abstract_fams }
          -- Phase A: validate mutual declarations and certify equations under CTF_Abstract.
          tables_A <- checkNoErrs $ do
            (phaseA_env, wanteds_A) <-
              setGblEnv (with_abstract env_pre) $
              captureTopConstraints $ do
                (ty_env_A, _, th_A, _, _) <- tcTyClsInstDecls DeferDeriving mutual_tycls [] [] []
                updLclCtxt (\lcl -> lcl { tcl_th_bndrs = th_A `plusNameEnv` tcl_th_bndrs lcl }) $
                  setGblEnv ty_env_A $
                  fst <$> tcTopBinds mutual_binds mutual_sigs
            setGblEnv phaseA_env $ do
              _ <- simplifyTop wanteds_A
              failIfErrsM
              map snd <$> certify_owners phaseA_env

          -- Phase B: rebuild the tables with the knot-tied TyCons and check the values.
          let mutual_tc_names = mkNameSet [tcdName (unLoc d) | tg <- mutual_tycls, d <- group_tyclds tg]
              mutual_dc_names = mkNameSet
                [ b | tg <- mutual_tycls, b <- hsTyClForeignBinders [tg] [], isDataConName b ]
          ((ty_env_B, th_B, deriv_mutual, final_fams), ty_wanteds_B) <-
            captureTopConstraints $
            fixM $ \ ~(rec_ty_env, _, _, _) -> do
              let rec_types = tcg_type_env rec_ty_env
                  fam_subst = mkNameEnv (zip (map tyConName tables_A) fams_B)
                  subst_tc tc
                    | Just fam' <- lookupNameEnv fam_subst (tyConName tc) = fam'
                    | tyConName tc `elemNameSet` mutual_tc_names =
                        case lookupTypeEnv rec_types (tyConName tc) of
                          Just (ATyCon tc') -> tc'
                          _ -> tc
                    | Just dc <- isPromotedDataCon_maybe tc
                    , dataConName dc `elemNameSet` mutual_dc_names =
                        case lookupTypeEnv rec_types (dataConName dc) of
                          Just (AConLike (RealDataCon dc')) -> promoteDataCon dc'
                          _ -> tc
                    | otherwise = tc
                  fams_B = map (rebuildSourceFamilyWith subst_tc) tables_A
                  start_env = env_pre { tcg_type_env = extendTypeEnvList (tcg_type_env env_pre) (map ATyCon fams_B) }
              (checked_ty_env, _, th_bndrs_B, _, derivs_B) <-
                setGblEnv start_env $
                tcExtendKindEnvList kind_env $
                tcTyClsInstDecls DeferDeriving mutual_tycls [] [] []
              pure (checked_ty_env, th_bndrs_B, derivs_B, fams_B)

          updLclCtxt (\lcl -> lcl { tcl_th_bndrs = th_B `plusNameEnv` tcl_th_bndrs lcl }) $
            setGblEnv ty_env_B $ do
              ty_evs_B <- simplifyTop ty_wanteds_B
              failIfErrsM
              addTopEvBinds ty_evs_B $ do
                ((val_env_B, val_lcl_B), val_wanteds_B) <-
                  setGblEnv (with_abstract ty_env_B) $
                  captureTopConstraints $
                  tcTopBinds mutual_binds mutual_sigs
                restoreEnvs (val_env_B, val_lcl_B) $ do
                  val_evs_B <- simplifyTop val_wanteds_B
                  owners_B <- map fst <$> certify_owners val_env_B
                  failIfErrsM
                  let clean_val_env = val_env_B
                        { tcg_type_env = delListFromNameEnv (tcg_type_env val_env_B)
                                           (map leo_family owners) }
                  addTopEvBinds val_evs_B $
                    setGblEnv clean_val_env $ do
                      tables_env <- installEarlyTables (zip owners_B final_fams, [], [])
                      setGblEnv tables_env $ do
                        mapM_ sourceTableFamilyUse final_fams
                        tcTopSrcTablesContWith group_names early_fam_deps has_open_demands
                          (prev_deriv ++ deriv_pre ++ deriv_mutual) prev_methods finish_cont rest_group
  where
    no_source_table term = do
      setSrcSpan (nameSrcSpan term) (addErr (TcRnNoSourceTable term))
      failM

    certify_owners env = do
      (certified, _) <- sourceTablesFor True (mkNameSet (map leo_term owners)) env
      let by_owner = extendNameEnvList_C const emptyNameEnv
            [(idName owner, pair) | pair@(owner, _) <- certified]
      forM owners $ \req ->
        case lookupNameEnv by_owner (leo_term req) of
          Just pair -> pure pair
          Nothing -> no_source_table (leo_term req)

{- Note [Scheduling a retained witness projection]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A dependent result signature can name a local ordinary witness
projection. The renamer's existing source-table dependency selects
the typed worker before the consumer signature, even in reversed
source order. Read its identity from the checked bindings. The
early group's value Ids may not be in the global type environment.

After solving the early group, obtain the demanded Core definitions
through the local observer. This checks for pending typed splices
before zonking. Use the same direct witness check as the final
interface writer. Install the resulting table through the normal
dependency and RULE checks. The renamer still owns group and cycle
eligibility.
-}

{- Note [Deriving for early source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A checked source worker can use a local datatype before the rest of its
declaration group. Check the datatype and worker first, then install the
worker's equations. The worker can use a derived instance of the datatype:

  data Colour = Red | Green deriving Show
  name :: Colour -> String
  name Red = "red"
  name c   = show c

So the early batch of tcTopSrcTablesCont derives the attached clauses of
its datatypes with DeriveReady. The ordinary deriving code can need the
explicit instances, defaults and other deriving declarations of the same
group. For example, deriving Show for a datatype with an imported field can
use a local Show instance for the field type. The early batch has the
instance heads of Note [Instances in early source-table batches] in
GHC.Rename.Module, but not the other instances of the group. So
readyDeriving derives a clause early only when:

* each local declaration that the clause names is checked, and
* no class of the clause, and no superclass of such a class, is blocked.

A class is blocked when holdBackOverlappingInstances keeps its instances in
the rest group, or when the rest group has an instance or a standalone
deriving declaration of the class whose head names no type of the rest
group (restInstanceClasses). Such an instance can be the one that the
derived instance needs, for a field or for a superclass. For example,
deriving Ord for T needs Eq T, which a standalone deriving declaration in
the rest group can give. A clause that is not ready also blocks its classes,
for the same reason, and readyDeriving repeats until no new class is
blocked. The batch returns the other clauses as DerivInfo, and the last
batch derives them with DeriveAll.

The early batch does not stage instance methods or derived bindings: the
methods of its instances, derived or explicit, go to the last batch, and it
checks the derived auxiliary bindings after its own values. Only a batch
with DeriveAll stages them.

The source certificate checks the early worker without the instance
environment of the rest group. It accepts only checked matches and
constructor equations without dictionary evidence.
-}

{- Note [Source tables under GHCi module scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHCi can put the full top-level scope of a loaded module M in scope with
`*M`. The GREs of M's own top-level names then have no import spec. Their
TyCons are not in the type environment of the prompt command. They are in
the home package table.

An empty import spec on a name of a different module therefore marks a
checked top-level name of M. M is a loaded source module, not a boot file.
So an early source-table candidate can use the name, as it can use an
import. A name of the current module without an import spec stays
rejected, because its TyCon is not checked yet.

A name of an earlier prompt command also has no import spec. It stays
rejected too, because nameIsLocalOrFrom treats every interactive module as
local. runTcInteractive puts the TyCons of earlier commands in the type
environment, so the ATyCon case above handles them.

GHC.Tc.Gen.SourceTable.nonBootGRE applies the same rule when GHC checks
whether the types of a table are public. It sees only names of other
modules, so it accepts every GRE without an import spec.
-}

-- | Map each external 'TyCon', 'DataCon', 'PatSyn', and 'Id' name referenced
-- by the current module to the subset of @fam_heads@ that its definition
-- transitively mentions. Returns the empty map immediately when @fam_heads@ is
-- empty. Ordinary algebraic 'TyCon' names inspect only their kind, because
-- using a datatype name does not expose its constructors' types unless a
-- constructor is also referenced.
-- See Note [Instances in early source-table batches] in GHC.Rename.Module.
externalNamesMentioningFamilies :: TcGblEnv -> NameSet -> TcM (NameEnv NameSet)
externalNamesMentioningFamilies env fam_heads
  | isEmptyNameSet fam_heads = pure emptyNameEnv
  | otherwise = do
      let cur_mod = tcg_semantic_mod env
          ext_names =
            [ nm
            | nm <- nameSetElemsStable (allUses (tcg_dus env))
            , isTyConName nm || isDataConName nm || isVarName nm
            , not (isWiredInName nm)
            , not (nameIsLocalOrFrom cur_mod nm) ]
          tc_fams :: [TyCon] -> NameSet
          tc_fams = go emptyNameSet emptyNameSet
            where
              go _ acc [] = acc
              go seen acc (tc : rest)
                | nm `elemNameSet` fam_heads = go seen (extendNameSet acc nm) rest
                | isWiredInName nm || isPrimTyCon tc || nm `elemNameSet` seen = go seen acc rest
                | otherwise =
                    let seen' = extendNameSet seen nm
                        tys   = tyConKind tc
                                : maybeToList (synTyConRhs_maybe tc)
                                ++ [ ty | isClassTyCon tc
                                        , dc <- tyConDataCons tc
                                        , ty <- [dataConRepType dc, dataConWrapperType dc] ]
                                ++ [ cab_rhs br
                                   | Just ax <- [closedFamilyTyConCoAxiom_maybe tc]
                                   , br <- fromBranches (coAxiomBranches ax) ]
                        next_tcs = nonDetEltsUniqSet
                                     (foldr (unionUniqSets . tyConsOfType) emptyUniqSet tys)
                    in go seen' acc (next_tcs ++ rest)
                where
                  nm = tyConName tc
          tys_fams tys =
            tc_fams (nonDetEltsUniqSet
                       (foldr (unionUniqSets . tyConsOfType) emptyUniqSet tys))
      entries <- forM ext_names $ \nm ->
        if nm `elemNameSet` fam_heads
          then pure (Just (nm, unitNameSet nm))
          else do
            mb_thing <- tryTcDiscardingErrs (pure Nothing) (Just <$> tcLookupGlobal nm)
            let fams = case mb_thing of
                  Just (ATyCon tc) -> tc_fams [tc]
                  Just (AConLike (RealDataCon dc)) ->
                    tc_fams [dataConTyCon dc]
                    `unionNameSet` tys_fams [dataConRepType dc, dataConWrapperType dc]
                  Just (AConLike (PatSynCon ps)) ->
                    let (_, req, _, prov, args, res) = patSynSig ps
                    in tys_fams (req ++ prov ++ map scaledThing args ++ [res])
                  Just (AnId fn) -> tys_fams [idType fn]
                  _ -> emptyNameSet
            pure (if isEmptyNameSet fams then Nothing else Just (nm, fams))
      pure (mkNameEnv (catMaybes entries))

-- | Check that an external 'TyCon' referenced by an early source-table
-- candidate is family-free and non-boot, or an already-installed source table.
-- See Note [Ordering local source tables] in GHC.Rename.Module.
sourceTableExternalTyConOk :: TcGblEnv -> Name -> Bool
sourceTableExternalTyConOk env name
  | isWiredInName name || isLiftedTypeKindTyConName name = True
  | isVarName name, nameModule_maybe name == Just (tcg_semantic_mod env)
  = case lookupTypeEnv (tcg_type_env env) name of
      Just (AnId fn) -> isJust (sourceTableId_maybe fn)
      _              -> False
  | Just (ATyCon tc) <- lookupTypeEnv (tcg_type_env env) name
  = isAlgTyCon tc
    || (isTypeSynonymTyCon tc && isFamFreeTyCon tc)
    || isJust (sourceTableTermOcc (nameOccName name))
  | Just gre <- lookupGRE_Name (tcg_rdr_env env) name
  = if isEmptyBag (gre_imp gre)
      -- See Note [Source tables under GHCi module scope].
      then not (nameIsLocalOrFrom (tcg_semantic_mod env) name)
      else any ((== NotBoot) . is_isboot . is_decl) (gre_imp gre)
  | otherwise = True

{- Note [Scheduling local open definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Only the new application-head fallback records a demand. It keeps the
resolved local term Name and the call's source span. Pass the group's
demands to the scheduler before checking its type declarations. A standalone
kind signature can make a synonym's binder rigid. The term producer still
needs a checked body. Its ordinary forall
is erased and does not bind a retained term in the caller's type.

Follow the producer's resolved RHS dependencies in renamed SCC order.
The producer and any unsigned helper use ordinary inference. Include
every member of a recursive value SCC. Ordinary checking handles the
recursive term bindings. A type dependency on an unavailable declaration
still prevents early checking. Observation uses the existing reduction
limit when it demands a divergent member. Check
selected signatures for dependencies on declarations that have not
been checked. If a signature or RHS needs a local datatype or synonym,
include its whole renamed TyClGroup and lexical prerequisites. A reference
to a constructor or field selects its parent group. group_ext omits term
names: inspect the declarations and standalone kind signatures before
moving them ahead of the value group. A dependency back to the requested
function is a mixed cycle. If a type needs a different local function,
stage the ready functions first, then retry the remaining calls with their
checked definitions in scope. Each pass removes at least one demand.
See Note [Prepare TyClGroup FVs] in GHC.Rename.Module.
Instance selection and defaulting can affect expressions that never
name the relevant declaration. Bring all deriving clauses, standalone
deriving declarations and default declarations into the first pass along
with their required type groups. tcTyClsInstDecls installs the defaults
and derives the instances before checking the selected functions.
Later groups inherit both environments. If an instance or default
needs a type that depends on an unfinished local value, report the edge.
Keep INLINE pragmas with their bindings. Split a shared
signature between the groups at its original location. Check the ordinary
instance heads with the early group. Their original instance groups can
depend on method bodies. Build dependencies from the heads, modifiers
and associated type equations before moving them. The first pass checks
these equations with the instance heads and saves the InstInfo for each
instance. Check the methods after the remaining value bindings and before
returning to the enclosing splice group. Run that pass inside the
continuations of all scheduled batches. A method can then use a producer
whose checked Core becomes available in a later batch.

Schedule family instances with the types in their equations, constructor
fields and deriving clauses. The ordinary instance pass introduces data
constructors, record selectors and derived instances before checking
the early value bindings. These constructors and selectors belong to
the instance. They do not need a separate type declaration group.
This order concerns term uses of constructors. See Note [No dependencies
on data instances] in GHC.Rename.Module for the limits on promotion.

The ordinary late source RULE check validates the owners the observer
actually uses. An unrelated RULE does not stop the split. A producer
after a splice cannot be renamed
from the group's prefix. For a producer in an earlier group, use the binds
and evidence solved before the splice. Build the Core map on demand.

Solve and zonk the early binds before desugaring. Drop duplicate
desugaring messages and keep ordinary runtime compilation unchanged.
Follow the checked bindings' resolved term references to find helpers
from earlier groups. Inspect only the resulting closure for pending
typed splices. Pass only its checked Core to the observer. The type
checker cannot execute an object for the current module.

For observation, desugar each AbsBinds export separately. Keep the full
monomorphic binding group, evidence and export wrapper. This uses the
single-export desugaring path instead of building a synthetic tuple
and selecting its field. Ordinary Core generation still receives the
original AbsBinds. When observation demands a monomorphic binder, its
ABExport identifies the source owner. Record that owner for RULE checks.
-}

-- | Check the independently schedulable local definitions first.
tcLocalOpenGroupWith :: [DerivInfo] -> [(Name, SrcSpan)] -> HsGroup GhcRn
                     -> ((TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv))
                     -> TcM (TcGblEnv, TcLclEnv)
tcLocalOpenGroupWith prev_deriv demands group@HsGroup
  { hs_valds = XValBindsLR (HsVBG binds sigs)
  , hs_tyclds = tycls
  , hs_derivds = standalone, hs_defds = defaults } finish
  = do
      init_env <- getGblEnv
      let local_val_by_occ = mkOccEnv
            [ (nameOccName v, v) | v <- nameSetElemsStable value_names ]
          demote_local_table nm
            | nameModule_maybe nm == Just (tcg_semantic_mod init_env)
            , not (nm `elemNameEnv` tcg_type_env init_env)
            , Just term_occ <- sourceTableTermOcc (nameOccName nm)
            , Just v <- lookupOccEnv local_val_by_occ term_occ
            = Just v
            | otherwise = Nothing
          localValueUses :: Data a => a -> [Name]
          localValueUses node =
            [ v
            | nm <- externalDeclUsesList node
            , Just v <- [if nm `elemNameSet` value_names then Just nm else demote_local_table nm] ]
      instances <- traverse (instance_group localValueUses . snd) (early_instancesWith localValueUses)
      for_ (late localValueUses) $ \(_, inst) ->
        when (hasSplice inst) $
          rejectLocalOpen (instance_calls (getLocA inst)) "This deferred type instance contains a splice."
      when (hasSplice (standalone, defaults)) $
        rejectLocalOpen demands "A splice prevents checking a standalone deriving or default declaration early."
      let late_list = late localValueUses
          late_call_list = late_calls localValueUses
          late_fam_leaders = mkNameSet [leader | (_, _, leader) <- late_call_list]
          heads = concatMap (nameSetElemsStable . group_ext) instances
          prerequisite_types = do
            with_heads <- closeLocalNames (typeDeps localValueUses "the instance declarations" instanceNeedsTerm)
                                          emptyNameSet heads
            closeLocalNames (typeDeps localValueUses "the deriving and default declarations" needsTerm)
                            with_heads instance_default_roots
      prerequisites <- case prerequisite_types of
        Left reason -> rejectLocalOpen demands reason
        Right names -> pure names
      for_ late_call_list $ \(inst, family, leader) ->
        when (leader `elemNameSet` prerequisites) $
          rejectLocalOpen (instance_calls (getLocA inst))
            ("Cannot defer this type instance because the earlier declarations require "
             ++ getOccString family ++ ". This may form a type dependency cycle.")
      let (selected, ready, blocked) = foldl' (tryDemand localValueUses late_fam_leaders) (prerequisites, [], []) demands
      case (ready, reverse blocked) of
        ([], (demand, reason) : _) -> rejectLocalOpen [demand] reason
        _ -> pure ()
      let (early_binds, rest_binds) = partition (any (selectedBind selected) . snd) binds
          (early_sigs, rest_sigs) = splitSignatures selected sigs
          type_groups = [tg { group_instds = [] } | tg <- tycls, not (null (group_tyclds tg))]
          (early_tys, rest_tys) = partition (any ((`elemNameSet` selected) . tcdName . unLoc)
                                                 . group_tyclds) type_groups
          early = emptyRnGroup { hs_valds = XValBindsLR (HsVBG early_binds early_sigs)
                               , hs_tyclds = early_tys ++ instances
                               , hs_derivds = standalone, hs_defds = defaults }
          rest = group { hs_valds = XValBindsLR (HsVBG rest_binds rest_sigs)
                       , hs_tyclds = rest_tys ++ map (uncurry make_instance_group) late_list
                       , hs_derivds = [], hs_defds = [] }
      let rest_ty_names = mkNameSet (hsTyClForeignBinders (hs_tyclds rest) [])
          rest_val_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds rest))
                           `unionNameSet` rest_ty_names
          deferred_vals
            | not (null instances) || not (null prev_deriv) = Just rest_val_names
            | otherwise                                     = Nothing
      ((envs@(early_env, _), methods, _), wanted) <- captureTopConstraints $
        tcTopSrcDeclGroupWithMethods deferred_vals (DeriveAll prev_deriv) early
      restoreEnvs envs $ do
        evs <- withLaterHoleSigIds (hsGroupTopSigs rest) wanted (checkNoErrs (simplifyTop wanted))
        let checked_demands = reverse ready
        (req_defs, req_owners) <- localOpenDefinitions checked_demands
                                    (tcg_ev_binds early_env `unionBags` evs) (tcg_binds early_env)
        (opp_defs, opp_owners) <- tryTcDiscardingErrs (pure (emptyNameEnv, emptyNameEnv))
                                    (opportunisticOpenDefinitions
                                      (tcg_ev_binds early_env `unionBags` evs) (tcg_binds early_env))
        let definitions@(def_map, _) = (opp_defs `plusNameEnv` req_defs, opp_owners `plusNameEnv` req_owners)
        has_tc_plugins <- hasTcPlugins
        strict_mode <- xoptM LangExt.Strict
        hpc_mode <- goptM Opt_Hpc
        let demoted_in_rest = M.toList $ M.fromList
              [ (term, fam_nm)
              | fam_nm <- externalDeclUsesList rest
              , Just term <- [demote_local_table fam_nm]
              , term `elemNameSet` selected ]
            -- See Note [Fallback for uncertified local source functions]
            -- in GHC.Tc.Gen.SourceTable.
            demoted_ok (term, fam_nm) = case lookupNameEnv def_map term of
              Just (_, rhs) ->
                has_tc_plugins
                || (not strict_mode && not hpc_mode)
                || (not (any (`hasKey` patErrorIdKey) (exprSomeFreeVarsList isId (pruneDeadNonRecLets rhs)))
                    && closedSourceFamilyUsesIn rest fam_nm)
              Nothing -> False
        addTopEvBinds evs $ withLocalCaseTables checked_demands definitions $ do
          env_with_cases <- getGblEnv
          for_ demoted_in_rest $ \(term, fam_nm) ->
            unless (fam_nm `elemNameEnv` tcg_type_env env_with_cases || demoted_ok (term, fam_nm)) $
              setSrcSpan (nameSrcSpan term) (addErr (TcRnNoSourceTable term))
          failIfErrsM
          tcTopSrcDeclsThen (map fst (reverse blocked)) rest $
            withDeferredMethods (maybeToList methods) finish
  where
    externalDeclUsesList :: Data a => a -> [Name]
    externalDeclUsesList node
      | Just name <- cast node = [name]
      | otherwise = concat (gmapQ externalDeclUsesList node)

    group_names = mkNameSet (hsGroupBinders group)
    value_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds group))
    all_instances = [(group_ext tg, inst) | tg <- tycls, inst <- group_instds tg]
    early_instancesWith :: (forall a. Data a => a -> [Name]) -> [((NameSet, LInstDecl GhcRn))]
    early_instancesWith lv = snd (partition (belongs_to_late_family lv . snd) all_instances)
    late :: (forall a. Data a => a -> [Name]) -> [(NameSet, LInstDecl GhcRn)]
    late lv = fst (partition (belongs_to_late_family lv . snd) all_instances)
    late_calls :: (forall a. Data a => a -> [Name]) -> [(LInstDecl GhcRn, Name, Name)]
    late_calls lv = mapMaybe (late_family_instance lv . snd) all_instances
    belongs_to_late_family :: (forall a. Data a => a -> [Name]) -> LInstDecl GhcRn -> Bool
    belongs_to_late_family lv inst =
      let lfs = mkNameSet [family | (_, family, _) <- late_calls lv]
      in case unLoc inst of
           TyFamInstD{tfid_inst = TyFamInstDecl{tfid_eqn = FamEqn{feqn_tycon = L _ family}}} ->
             family `elemNameSet` lfs
           _ -> False

    instance_group :: (forall a. Data a => a -> [Name]) -> LInstDecl GhcRn -> TcM (TyClGroup GhcRn)
    instance_group lv inst = do
      names <- case unLoc inst of
        ClsInstD{cid_inst = ClsInstDecl
          { cid_poly_ty = head_ty, cid_modifiers = modifiers
          , cid_ext = (_, HsNestedGroup { ng_tyfam_insts = equations
                                       , ng_datafam_insts = data_instances }) }} ->
          concat <$> sequence [ instance_part lv "This instance head"
                                  (getLocA head_ty : map getLocA modifiers) (head_ty, modifiers)
                              , instance_part lv "An associated type equation" (map getLocA equations) equations
                              , instance_part lv "An associated data instance" (map getLocA data_instances) data_instances ]
        TyFamInstD{tfid_inst = equation} -> instance_part lv "This type instance" [getLocA inst] equation
        DataFamInstD{dfid_inst = data_inst} -> instance_part lv "This data instance" [getLocA inst] data_inst
      let deps = [leader | name <- names, Just (leader, _) <- [lookupNameEnv types name]]
      pure (make_instance_group (mkNameSet deps) inst)

    make_instance_group deps inst =
      TyClGroup { group_ext = deps, group_tyclds = []
                , group_kisigs = [], group_roles = [], group_instds = [inst] }

    -- See Note [Deferring a local type instance].
    late_family_instance :: (forall a. Data a => a -> [Name]) -> LInstDecl GhcRn -> Maybe (LInstDecl GhcRn, Name, Name)
    late_family_instance lv inst
      | TyFamInstD{tfid_inst = equation@TyFamInstDecl
           {tfid_eqn = FamEqn{feqn_tycon = L _ family}}} <- unLoc inst
      , not (hasSplice equation)
      , not (null (lv equation))
      , Just (leader, tg) <- lookupNameEnv types family
      , any (declares_open_family family . unLoc) (group_tyclds tg) = Just (inst, family, leader)
      | otherwise = Nothing
    declares_open_family name FamDecl{tcdFam = FamilyDecl{fdLName = L _ family, fdInfo = info}} =
      name == family && isOpenTypeFamilyInfo info
    declares_open_family _ _ = False

    instance_calls loc =
      case filter ((`isSubspanOf` loc) . snd) demands of
        [] -> demands
        calls -> calls

    instance_part :: Data a => (forall b. Data b => b -> [Name]) -> String -> [SrcSpan] -> a -> TcM [Name]
    instance_part lv what locations part
      | hasSplice part = rejectLocalOpen demands (what ++ " contains a splice.")
      | term : _ <- lv part = do
          let calls = [d | d@(n, loc) <- demands, n == term, any (loc `isSubspanOf`) locations]
              reason = what ++ " requires the unfinished local function " ++ getOccString term ++ "."
          -- A generated declaration can have no real source span.
          rejectLocalOpen (if null calls then demands else calls) reason
      | otherwise = pure (localUses group_names part)

    instance_default_roots =
      [tcdName (unLoc decl) | decl <- tyClGroupTyClDecls tycls, not (no_deriving decl)]
      ++ localUses group_names (standalone, defaults)
    instanceNeedsTerm dep term = "Checking an instance declaration requires "
                              ++ getOccString dep
                              ++ ", whose declaration uses the local function "
                              ++ getOccString term ++ "."
    needsTerm dep term = "Checking the deriving and default declarations requires "
                      ++ getOccString dep ++ ", whose declaration uses the local function "
                      ++ getOccString term ++ "."
    types = mkNameEnv [(binder, (leader, tg)) | tg <- tycls, first : _ <- [group_tyclds tg]
                                             , let leader = tcdName (unLoc first)
                                             , binder <- hsTyClForeignBinders [tg { group_instds = [] }] []]
    instance_binders = mkNameSet (hsTyClForeignBinders [tg { group_tyclds = [] } | tg <- tycls] [])
    graph = mkNameEnv
      [ (owner, (bind, fvs, group_edge))
      | (_, scc_binds) <- binds
      , Just definitions <- [traverse functionBinding scc_binds]
      , (representative, _, _) : _ <- [definitions]
      , let members = mkNameSet [name | (name, _, _) <- definitions]
      , (owner, bind, fvs) <- definitions
      , let group_edge = if owner == representative then members else unitNameSet representative ]
    functionBinding bind@(L _ FunBind{fun_id = L _ name, fun_ext = fvs}) =
      Just (name, bind, fvs)
    functionBinding bind@(L _ (PatSynBind _ PSB{psb_id = L _ name, psb_ext = ext, psb_args = args}))
      | not (is_rec_pat_syn args) = Just (name, bind, psb_fvs ext)
      where
        is_rec_pat_syn RecCon{} = True
        is_rec_pat_syn _        = False
    functionBinding _ = Nothing
    signatures = signaturesByOwner sigs

    tryDemand :: (forall a. Data a => a -> [Name]) -> NameSet
              -> (NameSet, [(Name, SrcSpan)], [((Name, SrcSpan), String)])
              -> (Name, SrcSpan)
              -> (NameSet, [(Name, SrcSpan)], [((Name, SrcSpan), String)])
    tryDemand lv late_fam_leaders (selected, ready, blocked) demand@(name, _) =
      case visit lv late_fam_leaders name selected name of
        Right result -> (result, demand : ready, blocked)
        Left reason -> (selected, ready, (demand, reason) : blocked)

    visit :: (forall a. Data a => a -> [Name]) -> NameSet -> Name -> NameSet -> Name -> Either String NameSet
    visit lv late_fam_leaders root selected name
      | name `elemNameSet` selected = Right selected
      | otherwise = case lookupNameEnv graph name of
          Just (bind, fvs, members)
            | hasSplice bind -> Left ("A pending splice prevents observing " ++ getOccString name ++ ".")
            | otherwise -> do
                sig_deps <- mapM (signatureDeps lv name) (fromMaybe [] (lookupNameEnv signatures name))
                let rhs_val_uses = mkNameSet (lv bind) `delFromNameSet` name
                    rhs_deps = (fvs `intersectNameSet` group_names) `minusNameSet` value_names
                    required = unionNameSets (rhs_deps : sig_deps)
                    values = members `unionNameSet` (fvs `intersectNameSet` value_names) `unionNameSet` rhs_val_uses
                checked <- closeLocalNames (producerTypeDeps lv late_fam_leaders root name)
                                           (extendNameSet selected name)
                                           (nameSetElemsStable required)
                foldM (visit lv late_fam_leaders root) checked (nameSetElemsStable values)
          _ -> Left ("The local dependency " ++ getOccString name
                     ++ " is not an ordinary function binding.")
    signatureDeps :: (forall a. Data a => a -> [Name]) -> Name -> Sig GhcRn -> Either String NameSet
    signatureDeps lv name sig = case sig of
      TypeSig _ [] _ tau
        | not (isCompleteHsSig tau) ->
            Left ("The signature of " ++ getOccString name ++ " contains a wildcard.")
        | hasSplice tau ->
            Left ("The signature of " ++ getOccString name ++ " contains a splice.")
        | dep : _ <- lv tau ->
            Left ("The signature of " ++ getOccString name ++ " requires the local function "
                  ++ getOccString dep ++ " before it can be observed.")
        | otherwise -> Right (mkNameSet (localUses group_names tau))
      PatSynSig _ _ tau
        | not (isCompleteHsSig (HsWC [] tau)) ->
            Left ("The signature of " ++ getOccString name ++ " contains a wildcard.")
        | hasSplice tau ->
            Left ("The signature of " ++ getOccString name ++ " contains a splice.")
        | dep : _ <- lv tau ->
            Left ("The signature of " ++ getOccString name ++ " requires the local function "
                  ++ getOccString dep ++ " before it can be observed.")
        | otherwise -> Right (mkNameSet (localUses group_names tau))
      InlineSig{} -> Right emptyNameSet
      TotalSig{} -> Right emptyNameSet
      _ -> Left ("The local dependency " ++ getOccString name
                 ++ " has a signature or pragma that cannot be checked early.")

    valueNeedsTerm root owner dep term
      | term == root = "This call forms a type dependency cycle through " ++ getOccString owner
                       ++ " and " ++ getOccString dep ++ "."
      | otherwise = "The declaration of " ++ getOccString dep ++ " requires the local function "
                    ++ getOccString term ++ " before it can be observed."

    producerTypeDeps :: (forall a. Data a => a -> [Name]) -> NameSet -> Name -> Name -> Name -> Either String NameSet
    producerTypeDeps lv late_fam_leaders root owner dep
      | dep `elemNameSet` late_fam_leaders =
          Left ("The local function " ++ getOccString owner ++ " requires "
                ++ getOccString dep ++ " before the dependent type instance can be checked.")
      | otherwise =
          typeDeps lv ("local dependency " ++ getOccString owner) (valueNeedsTerm root owner) dep

    typeDeps :: (forall a. Data a => a -> [Name]) -> String -> (Name -> Name -> String) -> Name -> Either String NameSet
    -- An earlier stage of this HsGroup can check a local TyClGroup and remove
    -- it from group_names while remaining groups still list it in group_ext.
    typeDeps _ _ _ dep
      | dep `elemNameSet` instance_binders || not (dep `elemNameSet` group_names)
      = Right emptyNameSet
    typeDeps lv owner needs_term dep = case lookupNameEnv types dep of
      Just (leader, tg)
        | dep /= leader -> Right (unitNameSet leader)
        | let decls = (group_tyclds tg, group_kisigs tg)
        , term : _ <- lv decls -> Left (needs_term dep term)
        | all (ordinaryType . unLoc) (group_tyclds tg)
        , not (hasSplice (group_tyclds tg, group_kisigs tg)) ->
            -- group_ext contains type dependencies. A class default method
            -- can also use a local constructor, selector or class method.
            Right (group_ext tg `unionNameSet` mkNameSet
                    [use | L _ decl@ClassDecl{} <- group_tyclds tg, use <- localUses group_names decl])
      _ -> Left ("Cannot check " ++ owner ++ " before the same-group declaration "
                 ++ getOccString dep ++ ".")
    ordinaryType SynDecl{} = True
    ordinaryType FamDecl{} = True
    ordinaryType DataDecl{} = True
    ordinaryType ClassDecl{} = True
    ordinaryType _ = False

    no_deriving (L _ DataDecl{tcdDataDefn = HsDataDefn{dd_derivs = ds}}) =
      all empty_deriving ds
    no_deriving _ = True
    empty_deriving (L _ HsDerivingClause{deriv_clause_tys = L _ (DctMulti _ [])}) = True
    empty_deriving _ = False
tcLocalOpenGroupWith _ demands _ _ =
    rejectLocalOpen demands
      "Early checking of local definitions requires renamed value bindings."

{- Note [Deferring a local type instance]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A standalone type instance can need a local function in its RHS.
Delay an equation only for an open type family declared in the same
group. Keep class instances, data instances, deriving and defaults in
their ordinary early pass. The earlier batches must not check the
family declaration. This excludes references from their signatures,
bodies and instance environments, including transitive references.
Imported or earlier declarations cannot refer to the fresh family.

Keep all same-group equations for that family together and retain each
equation's renamed dependencies. Put the singleton instance groups after
the remaining type groups, in their original order. See Note [Put instances
at the end] in GHC.Rename.Module. The ordinary family instance checker
checks the LHS, RHS and consistency with other equations. The continuation keeps
the needed, solved Core in scope. This split does not move a splice or
change the class instance environment used to check an early producer.
-}

-- | Return the owners of signatures and pragmas relevant to scheduling.
-- 'CompleteMatchSig' stays in the remaining group so a pragma mentioning a
-- later constructor or pattern synonym does not move ahead of it.
signatureOwners :: Sig GhcRn -> [Name]
signatureOwners (TypeSig _ _ ns _) = map unLoc ns
signatureOwners (PatSynSig _ ns _) = map unLoc ns
signatureOwners (InlineSig _ (L _ n) _) = [n]
signatureOwners (SCCFunSig _ (L _ n) _) = [n]
signatureOwners (TerminatingSig _ (L _ n)) = [n]
signatureOwners (TotalSig _ (L _ n)) = [n]
signatureOwners (PartialSig _ (L _ n)) = [n]
signatureOwners (TrustedSig _ (L _ n)) = [n | isValName n]
signatureOwners (ProgrammaticSig _ (L _ n)) = [n | isValName n]
signatureOwners (SpecSig _ (L _ n) _ _) = [n]
signatureOwners (SpecSigE n _ _ _) = [n]
signatureOwners _ = []

-- | Collect the signatures and pragmas that move with each producer.
signaturesByOwner :: [LSig GhcRn] -> NameEnv [Sig GhcRn]
signaturesByOwner = foldr add emptyNameEnv
  where
    add (L _ sig) env =
      foldr (\owner acc -> extendNameEnv_C (++) acc owner [sig]) env (signatureOwners sig)

-- | Select the function and pattern-synonym bindings that belong to an early group.
selectedBind :: NameSet -> LHsBind GhcRn -> Bool
selectedBind names (L _ FunBind{fun_id = L _ b}) = b `elemNameSet` names
selectedBind names (L _ (PatSynBind _ PSB{psb_id = L _ b})) = b `elemNameSet` names
selectedBind _ _ = False

-- | Keep each shared signature with its corresponding set of owners.
splitSignatures :: NameSet -> [LSig GhcRn] -> ([LSig GhcRn], [LSig GhcRn])
splitSignatures selected = foldr split ([], [])
  where
    split sig@(L loc (TypeSig ext mods owners tau)) (early, rest) =
      case partition ((`elemNameSet` selected) . unLoc) owners of
        ([], _) -> (early, sig : rest)
        (_, []) -> (sig : early, rest)
        (before, after) ->
          (L loc (TypeSig ext mods before tau) : early,
           L loc (TypeSig ext mods after tau) : rest)
    split sig@(L loc (PatSynSig ext owners tau)) (early, rest) =
      case partition ((`elemNameSet` selected) . unLoc) owners of
        ([], _) -> (early, sig : rest)
        (_, []) -> (sig : early, rest)
        (before, after) ->
          (L loc (PatSynSig ext before tau) : early,
           L loc (PatSynSig ext after tau) : rest)
    split sig@(L _ decl) (early, rest)
      | any (`elemNameSet` selected) (signatureOwners decl) = (sig : early, rest)
      | otherwise = (early, sig : rest)

-- | Desugar only demanded bindings after their owning group has solved.
localOpenDefinitions :: [(Name, SrcSpan)] -> Bag EvBind -> LHsBinds GhcTc
                     -> TcM (NameEnv (Id, CoreExpr), NameEnv Id)
localOpenDefinitions demands evidence binds = do
    let requested = mkNameSet (map fst demands)
        named_binds =
          [ (mkNameSet (map idName owners), bind)
          | bind <- binds
          , let owners = collectHsBindBinders CollNoDictBinders (unLoc bind)
          , not (null owners) ]
        local_names = unionNameSets (map fst named_binds)
        by_owner = mkNameEnv
          [ (owner, bind) | (owners, bind) <- named_binds, owner <- nameSetElemsStable owners ]
        dependencies name = do
          case lookupNameEnv by_owner name of
            Just bind -> Right (mkNameSet (localOpenReferences bind) `intersectNameSet` local_names)
            Nothing -> Left "No checked Core definition is available for this call."
    selected <- case closeLocalNames dependencies emptyNameSet (nameSetElemsStable requested) of
      Right names -> pure names
      Left reason -> rejectLocalOpen demands reason
    let relevant_binds = [(owners, bind) | (owners, bind) <- named_binds
                                       , intersectsNameSet owners selected]
        relevant = map snd relevant_binds
        definition_names = unionNameSets (map fst relevant_binds)
    when (any hasPendingTypedSplice relevant) $
      rejectLocalOpen demands "This earlier definition contains a pending typed splice."
    when (any hasExprHole relevant) $
      rejectLocalOpen demands "This earlier definition contains an expression hole."
    (_, zonked_ev_binds, zonked, _, _, _, _) <- withReadOnlyFinalZonk $ zonkTopDecls evidence relevant [] [] [] []
    let collect_lets (Core.Let b e) = let (bs, body) = collect_lets e in (b : bs, body)
        collect_lets e              = ([], e)
    -- See Note [No pattern-match checks in certification] in GHC.Tc.Gen.SourceTable.
    (messages, proposal) <- initDsTcNoPmCheck $
      dsHsWrapper (WpLet (EvBinds zonked_ev_binds)) $ \wrap_ev -> do
        core_prs <- dsTopLHsBinds (concatMap singleExport zonked)
        let (ev_core_binds, _) = collect_lets (wrap_ev (Core.Var unitDataConId))
        return (flattenBinds ev_core_binds ++ fromOL core_prs)
    let owners = mkNameEnv (concatMap monoOwners zonked)
        all_pairs =
          [ (idName owner, (owner, rhs))
          | pairs <- maybeToList proposal, not (errorsFound messages)
          , (owner, rhs) <- pairs
          , exprType rhs `eqType` idType owner ]
        all_map = mkNameEnv all_pairs
        pair_deps nm = pure $ case lookupNameEnv all_map nm of
          Just (_, rhs) ->
            mkNameSet [ idName v | v <- exprSomeFreeVarsList (const True) rhs
                                 , idName v `elemNameEnv` all_map ]
          Nothing -> emptyNameSet
    reachable <- closeLocalNames pair_deps emptyNameSet
                   [ nm | nm <- nameSetElemsStable definition_names, nm `elemNameEnv` all_map ]
    let definitions = filterNameEnv (\(owner, _) -> idName owner `elemNameSet` reachable) all_map
        missing = filter (not . (`elemNameEnv` definitions) . fst) demands
    unless (null missing) $
      rejectLocalOpen missing "No checked Core definition is available for this call."
    pure (definitions, owners)
  where
    singleExport :: LHsBind GhcTc -> LHsBinds GhcTc
    singleExport (L loc (XHsBindsLR (abs_binds@AbsBinds{abs_exports = exports@(_ : _ : _)}))) =
      [L loc (XHsBindsLR (abs_binds { abs_exports = [owner] })) | owner <- exports]
    singleExport bind = [bind]

    monoOwners :: LHsBind GhcTc -> [(Name, Id)]
    monoOwners (L _ (XHsBindsLR AbsBinds{abs_exports = exports})) =
      [(idName mono, poly) | ABE{abe_mono = mono, abe_poly = poly} <- exports]
    monoOwners _ = []

-- | Close the requested names over the eligible bindings in the graph.
closeLocalNames :: Monad m => (Name -> m NameSet) -> NameSet -> [Name] -> m NameSet
closeLocalNames dependencies = foldM visit
  where
    visit checked name
      | name `elemNameSet` checked = pure checked
      | otherwise = do
          uses <- dependencies name
          foldM visit (extendNameSet checked name) (nameSetElemsStable uses)

-- | Select bindings transitively reachable from local dictionary functions
-- so 'certifyLocalInstanceMethods' does not zonk or desugar unrelated module
-- bindings.
instanceRelevantBinds :: [ClsInst] -> LHsBinds GhcTc -> LHsBinds GhcTc
instanceRelevantBinds insts binds =
  let named_binds =
        [ (mkNameSet (map idName owners), bind, [idName b | b <- owners, isDFunId b])
        | bind <- binds
        , let owners = collectHsBindBinders CollNoDictBinders (unLoc bind)
        , not (null owners) ]
      roots = map (idName . is_dfun) insts ++ concatMap (\(_, _, ds) -> ds) named_binds
  in if null roots
       then []
       else
         let local_names = unionNameSets [os | (os, _, _) <- named_binds]
             by_owner = mkNameEnv
               [ (owner, bind) | (os, bind, _) <- named_binds, owner <- nameSetElemsStable os ]
             deps name = case lookupNameEnv by_owner name of
               Just bind -> Right (mkNameSet (localOpenReferences bind) `intersectNameSet` local_names)
               Nothing   -> Right emptyNameSet
         in case closeLocalNames deps emptyNameSet roots of
              Right reachable ->
                [ bind | (os, bind, _) <- named_binds, intersectsNameSet os reachable ]
              Left () -> binds

-- | Opportunistically desugar solved bindings (such as early source-table
-- candidates, derived instances, and independent class instances) without
-- failing when an unrelated binding cannot be observed.
opportunisticOpenDefinitions :: Bag EvBind -> LHsBinds GhcTc
                             -> TcM (NameEnv (Id, CoreExpr), NameEnv Id)
opportunisticOpenDefinitions evidence binds = do
    let safe_binds = [ bind | bind <- binds, not (hasPendingTypedSplice bind), not (hasExprHole bind) ]
    if null safe_binds
      then pure (emptyNameEnv, emptyNameEnv)
      else do
        (_, zonked_ev_binds, zonked, _, _, _, _) <-
          withReadOnlyFinalZonk $ zonkTopDecls evidence safe_binds [] [] [] []
        let collect_lets (Core.Let b e) = let (bs, body) = collect_lets e in (b : bs, body)
            collect_lets e              = ([], e)
            single_export (L loc (XHsBindsLR (abs_binds@AbsBinds{abs_exports = exports@(_ : _ : _)}))) =
              [L loc (XHsBindsLR (abs_binds { abs_exports = [owner] })) | owner <- exports]
            single_export bind = [bind]
            mono_owners (L _ (XHsBindsLR AbsBinds{abs_exports = exports})) =
              [(idName mono, poly) | ABE{abe_mono = mono, abe_poly = poly} <- exports]
            mono_owners _ = []
        rep_ids <- earlyTypeableRepIds
        -- See Note [Typeable identifiers in speculative desugaring].
        let with_rep_ids action = case rep_ids of
              [] -> action
              _  -> updGblEnv (\env -> env
                      { tcg_type_env = extendTypeEnvWithIds (tcg_type_env env) rep_ids }) action
        -- See Note [No pattern-match checks in certification] in GHC.Tc.Gen.SourceTable.
        (messages, proposal) <- with_rep_ids $ initDsTcNoPmCheck $
          dsHsWrapper (WpLet (EvBinds zonked_ev_binds)) $ \wrap_ev -> do
            core_prs <- dsTopLHsBinds (concatMap single_export zonked)
            let (ev_core_binds, _) = collect_lets (wrap_ev (Core.Var unitDataConId))
            return (flattenBinds ev_core_binds ++ fromOL core_prs)
        let owners = mkNameEnv (concatMap mono_owners zonked)
            definitions = mkNameEnv
              [ (idName owner, (owner, rhs))
              | pairs <- maybeToList proposal, not (errorsFound messages)
              , (owner, rhs) <- pairs
              , exprType rhs `eqType` idType owner ]
        case rep_ids of
          [] -> pure (definitions, owners)
          _  -> do
            let rep_names = mkNameSet (map idName rep_ids)
                relevant v = isId v && (idName v `elemNameSet` rep_names ||
                                        idName v `elemNameEnv` definitions)
                dependencies =
                  [ (idName owner, map idName (exprSomeFreeVarsList relevant rhs))
                  | (owner, rhs) <- nonDetNameEnvElts definitions ]
                blocked = [name | (name, deps) <- dependencies,
                                  any (`elemNameSet` rep_names) deps]
            if null blocked
              then pure (definitions, owners)
              else do
                let dependents = extendNameEnvList_C unionNameSet emptyNameEnv
                      [ (dep, unitNameSet name) | (name, deps) <- dependencies, dep <- deps ]
                    users name = pure (lookupNameEnv dependents name `orElse` emptyNameSet)
                unavailable <- closeLocalNames users emptyNameSet blocked
                let ready owner = not (idName owner `elemNameSet` unavailable)
                pure (filterNameEnv (ready . fst) definitions, filterNameEnv ready owners)

{- Note [Typeable identifiers in speculative desugaring]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The normal Typeable pass runs after typechecking. Before that pass, an
opportunistic desugaring batch can contain a superclass dictionary that
needs the representation of a local type. Missing that identifier can
prevent desugaring of unrelated instance methods in the same batch.

For eligible local data types, use the same identifier as the final
Typeable pass. Extend only the type environment that initDsTc copies
into its private lookup knot. The shared typechecker knot and the set
of actual bindings stay as they are.

These representations have no binding yet. Exclude the definitions that
refer to them and the transitive users of those definitions before any
later phase can evaluate them. The reverse dependency map uses only
references to the batch and the missing representations. Find those
references once and build the map only if a representation is used.
-}

-- | Collect resolved term and evidence references from one checked binding.
localOpenReferences :: Data a => a -> [Name]
localOpenReferences node = case cast node :: Maybe (HsExpr GhcTc) of
    Just (HsVar _ (L _ v)) -> [idName v]
    -- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
    Just (XExpr (ReusedDefinitionTc _ facts)) -> sf_mentions facts
    Just HsTypedSplice{} -> []
    _ -> case cast node :: Maybe PatSyn of
           Just ps ->
             let (matcher_nm, _, _) = patSynMatcher ps
             in matcher_nm : [builder_nm | Just (builder_nm, _, _) <- [patSynBuilder ps]]
           Nothing ->
             maybe [] (\v -> [idName (v :: Id)]) (cast node)
             ++ concat (gmapQ localOpenReferences node)

-- | Confine the checked definitions to the current typechecking continuation.
withLocalOpenDefinitions :: (NameEnv (Id, CoreExpr), NameEnv Id)
                         -> TcM (TcGblEnv, TcLclEnv) -> TcM (TcGblEnv, TcLclEnv)
withLocalOpenDefinitions (definitions, owners) check = do
    env <- getGblEnv
    let old_defs = tcg_local_open_defs env
        old_owners = tcg_local_open_owners env
    (checked_env, checked_lcl) <- setGblEnv
      (env { tcg_local_open_defs = old_defs `plusNameEnv` definitions
           , tcg_local_open_owners = old_owners `plusNameEnv` owners }) check
    pure (checked_env { tcg_local_open_defs = old_defs
                      , tcg_local_open_owners = old_owners }, checked_lcl)

-- | Retain resolved external references that the local SCC graph omits.
externalDeclUses :: Data a => a -> NameSet
externalDeclUses node
  | Just name <- cast node =
      if isExternalName name && (isTyConName name || isDataConName name || isVarName name)
      then unitNameSet name else emptyNameSet
  | otherwise = unionNameSets (gmapQ externalDeclUses node)

-- | Find resolved local names in a renamed declaration or signature.
localUses :: Data a => NameSet -> a -> [Name]
localUses names node
  | Just name <- cast node = [name | name `elemNameSet` names]
  | otherwise = concat (gmapQ (localUses names) node)

-- | List the resolved names in the immutable parts of a type declaration group.
sourceTypeGroupNames :: TyClGroup GhcRn -> [Name]
sourceTypeGroupNames tg = names (group_tyclds tg, group_kisigs tg)
  where
    names :: Data a => a -> [Name]
    names node
      | Just name <- cast node = [name]
      | otherwise = concat (gmapQ names node)

hasSplice :: Data a => a -> Bool
hasSplice node =
    isJust (cast node :: Maybe (HsTypedSplice GhcRn))
    || isJust (cast node :: Maybe (HsUntypedSplice GhcRn))
    || or (gmapQ hasSplice node)

hasRnExprHole :: Data a => a -> Bool
hasRnExprHole node = case cast node :: Maybe (HsExpr GhcRn) of
    Just HsHole{}          -> True
    Just HsTypedSplice{}   -> False
    Just HsUntypedSplice{} -> False
    _                      -> or (gmapQ hasRnExprHole node)

{- Note [Complete signatures from later groups at early holes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When an early-staged binding group contains an expression hole, the remaining
declaration group can still hold top-level bindings with complete user type
signatures. Ordinary top-level checking puts every complete signature of the
group into tcl_env before checking any binding SCC. Mirror that scope around
simplifyTop when the captured constraints contain an expression hole, for each
complete signature in the remaining group whose local references are already in
scope.
-}

hsGroupTopSigs :: HsGroup GhcRn -> [LSig GhcRn]
hsGroupTopSigs HsGroup{hs_valds = XValBindsLR (HsVBG _ sigs)} = sigs
hsGroupTopSigs _ = []

-- | Bring complete user type signatures from the remaining group into scope
-- when simplifying an early group that contains an expression hole.
-- See Note [Complete signatures from later groups at early holes].
withLaterHoleSigIds :: [LSig GhcRn] -> WantedConstraints -> TcM a -> TcM a
withLaterHoleSigIds rest_sigs wanteds action
  | null rest_sigs || not (wcHasExprHole wanteds) = action
  | otherwise = do
      gbl_env <- getGblEnv
      lcl_env <- getLclTypeEnv
      let sem_mod  = tcg_semantic_mod gbl_env
          type_env = tcg_type_env gbl_env
          local_ref_ready nm
            | nameModule_maybe nm /= Just sem_mod = True
            | otherwise = nm `elemNameEnv` lcl_env || nm `elemNameEnv` type_env
          sig_refs :: Data d => d -> [Name]
          sig_refs node =
            [ nm | nm <- maybeToList (cast node), isExternalName nm ]
            ++ concat (gmapQ sig_refs node)
          check_one loc sig_wc (L _ nm)
            | nm `elemNameEnv` lcl_env || nm `elemNameEnv` type_env = pure Nothing
            | not (all local_ref_ready (sig_refs sig_wc))           = pure Nothing
            | otherwise =
                tryTcDiscardingErrs (pure Nothing) $ do
                  (mb_id, sig_cts) <- captureTopConstraints $
                    completeSigPolyId_maybe . TcIdSig <$> tcUserTypeSig (locA loc) sig_wc (Just nm)
                  if isEmptyWC sig_cts
                    then pure mb_id
                    else do
                      _ <- simplifyTop sig_cts
                      errs <- ifErrsM (pure True) (pure False)
                      pure (if errs then Nothing else mb_id)
      poly_ids <- fmap catMaybes $ sequence
        [ check_one loc sig_wc lnm
        | L loc (TypeSig _ [] lnames sig_wc) <- rest_sigs
        , isCompleteHsSig sig_wc
        , not (hasSplice sig_wc)
        , lnm <- lnames ]
      if null poly_ids
        then action
        else tcExtendSigIds TopLevel poly_ids action

rejectLocalOpen :: [(Name, SrcSpan)] -> String -> TcM a
rejectLocalOpen demands reason = do
    for_ demands $ \(name, loc) ->
      setSrcSpan loc (addErr (TcRnOpenTypeEval name Nothing reason))
    failM

-- | Solve independent source functions before retained calls in the same value group.
-- Also stage and certify any ready local instances whose value dependencies were
-- solved in earlier rounds.
-- See Note [Ordering local source tables] in GHC.Rename.Module.
tcSourceValueBindsWithInsts
  :: Bool -> [Id] -> NameSet -> NameSet -> [InstInfo GhcRn] -> HsGroup GhcRn
  -> TcM ((TcGblEnv, TcLclEnv), [InstInfo GhcRn], LHsBinds GhcTc)
tcSourceValueBindsWithInsts stages dm_ids late_class_names deferred_names init_insts group = do
    enabled <- xoptM LangExt.DependentTypes
    env <- getGblEnv
    let cur_mod = tcg_mod env
        simple_funs = if enabled then collect_simple_funs (hs_valds group) else emptyNameEnv
    prev_simple <- setLocalSimpleFunBinds cur_mod simple_funs
    let restore_simple res = do
          _ <- setLocalSimpleFunBinds cur_mod (fromMaybe emptyNameEnv prev_simple)
          pure res
    -- Keep one simple-function table for all rounds.
    -- See Note [Ordering local source tables] in GHC.Rename.Module.
    let check_rounds rem_insts acc_inst_binds grp =
          case if enabled then splitLocalSourceTables TableInTerm (tcg_dus env) (grp { hs_tyclds = [] }) else Nothing of
            Nothing -> do
              envs <- check_group grp
              pure (envs, rem_insts, acc_inst_binds)
            Just (_, first, rest) -> do
              (envs@(first_env, _), wanteds) <- captureTopConstraints (check_group first)
              restoreEnvs envs $ do
                evs <- withLaterHoleSigIds (hsGroupTopSigs rest) wanteds (simplifyTop wanteds)
                let names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds first))
                (tables, maybe_members) <- sourceTablesFor False names first_env
                let new_tcs = [ tc | (_, tbl) <- tables
                                   , tc <- tbl : [g | g <- fromMaybe [] (sourceTableCallees tbl), isSourceFilterGuard g]
                                   , not (tyConName tc `elemNameSet` maybe_members)
                                   , isNothing (lookupTypeEnv (tcg_type_env first_env) (tyConName tc)) ]
                addTopEvBinds evs $ do
                  env_tcs <- if null new_tcs then getGblEnv else fst <$> addTyConsToGblEnv new_tcs
                  env' <- setGblEnv env_tcs (installSourceTables tables)
                  let rest_val_names = mkNameSet (collectHsValBinders CollNoDictBinders (hs_valds rest))
                                       `unionNameSet` deferred_names
                      (ready_insts, still_late_insts)
                        | enabled && stages && not (null rem_insts)
                        = partition (\info ->
                            null (localUses rest_val_names (ib_binds (iBinds info)))
                            && null (localUses late_class_names (idType (instanceDFunId (iSpec info)))))
                            rem_insts
                        | otherwise = ([], rem_insts)
                  (env'', newly_staged_binds) <-
                    if null ready_insts
                      then pure (env', [])
                      else setGblEnv env' $ do
                        l0 <- getLclEnv
                        ((g1, l1, r_inst_binds), wanteds_inst) <- captureTopConstraints $
                          tcExtendGlobalValEnv dm_ids $ do
                            ib <- tcInstDecls2 [] ready_insts
                            (g_cur, l_cur) <- getEnvs
                            pure (g_cur, l_cur, ib)
                        evs_inst <- restoreEnvs (g1, l1) (simplifyTop wanteds_inst)
                        let g2 = (g1 `addEvBinds` evs_inst) { tcg_binds = tcg_binds env' ++ r_inst_binds }
                        errs <- ifErrsM (pure True) (pure False)
                        if errs
                          then pure (g2 { tcg_binds = tcg_binds env' }, r_inst_binds)
                          else restoreEnvs (g2, l1) $ do
                            (_, zonked_ev, zonked_insts, _, _, _, _) <-
                              withReadOnlyFinalZonk (zonkTopDecls (tcg_ev_binds g2) r_inst_binds [] [] [] [])
                            defer_on <- or <$> sequence
                              [ goptM Opt_DeferTypeErrors
                              , goptM Opt_DeferTypedHoles
                              , goptM Opt_DeferOutOfScopeVariables ]
                            (extra_meth_binds, extra_meth_tables, extra_dfuns) <-
                              if not defer_on && not (null r_inst_binds)
                                then do
                                  (def_map, _) <- tryTcDiscardingErrs (pure (emptyNameEnv, emptyNameEnv))
                                                    (opportunisticOpenDefinitions zonked_ev zonked_insts)
                                  certifyLocalInstanceMethods g2 zonked_insts (nonDetNameEnvElts def_map)
                                else pure ([], [], [])
                            g3 <- setGblEnv g2 (installSourceTables extra_meth_tables)
                            for_ extra_dfuns $ \(_, m_pairs) -> for_ m_pairs $ \(_, target) ->
                              keepAlive (idName target)
                            let upd_dfuns =
                                  [ let cur = case lookupTypeEnv (tcg_type_env g3) (idName dfun) of
                                          Just (AnId existing) -> existing
                                          _                    -> dfun
                                    in addSourceMethods cur m_pairs
                                  | (dfun, m_pairs) <- extra_dfuns ]
                            g3b <- setGblEnv g3 (tcExtendGlobalValEnv upd_dfuns getGblEnv)
                            let all_staged = r_inst_binds ++ extra_meth_binds
                                all_zonked = zonked_insts ++ extra_meth_binds
                            g4 <- installSourceMethods (const True) (g3b { tcg_binds = all_zonked, tcg_ev_binds = zonked_ev })
                            let g5 = g4 { tcg_binds = tcg_binds env', tcg_ev_binds = tcg_ev_binds g2 }
                            setLclEnv l0 (pure (g5, all_staged))
                  setGblEnv env'' (check_rounds still_late_insts (acc_inst_binds ++ newly_staged_binds) rest)
    res <- check_rounds init_insts [] group
    restore_simple res
  where
    check_group :: HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
    check_group HsGroup{hs_valds = XValBindsLR (HsVBG binds sigs)} = tcTopBinds binds sigs
    check_group _ = panic "tcSourceValueBindsWithInsts: expected renamed value bindings"

    collect_simple_funs :: HsValBinds GhcRn -> NameEnv (Maybe (LocatedN Name), LHsExpr GhcRn)
    collect_simple_funs (XValBindsLR (HsVBG binds _)) = mkNameEnv
      [ (fn, (mb_pat, rhs))
      | (NonRecursive, [L _ FunBind { fun_id = L _ fn, fun_ext = fvs
                                    , fun_matches = MG { mg_alts = L _ [L _ Match
                                        { m_pats = L _ [pat]
                                        , m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] rhs) :| []
                                                          , grhssLocalBinds = L _ EmptyLocalBinds{} } }] } }])
          <- binds
      , isExternalName fn
      , not (fn `elemNameSet` fvs)
      , Just mb_pat <- [simple_pat (unLoc pat)] ]
    collect_simple_funs _ = emptyNameEnv

    simple_pat (ParPat _ inner) = simple_pat (unLoc inner)
    simple_pat (VarPat _ lname) = Just (Just lname)
    simple_pat WildPat{}        = Just Nothing
    simple_pat _                = Nothing

tcTopSrcDeclGroup :: HsGroup GhcRn -> TcM (TcGblEnv, TcLclEnv)
tcTopSrcDeclGroup group = do
    (envs, _, _) <- tcTopSrcDeclGroupWithMethods Nothing (DeriveAll []) group
    pure envs

-- | Check a source batch. If deriving info is absent, save the attached
-- deriving clauses for a later batch. When @deferred_val_names@ is 'Just',
-- defer only class and instance methods that reference those later value bindings.
tcTopSrcDeclGroupWithMethods :: Maybe NameSet -> BatchDeriving -> HsGroup GhcRn
  -> TcM ((TcGblEnv, TcLclEnv), Maybe ([Id], [LTyClDecl GhcRn], [InstInfo GhcRn]), [DerivInfo])
tcTopSrcDeclGroupWithMethods deferred_val_names previous_deriving group@(HsGroup { hs_tyclds = tycl_decls,
                         hs_derivds = deriv_decls,
                         hs_fords  = foreign_decls,
                         hs_defds  = default_decls,
                         hs_annds  = annotation_decls,
                         hs_ruleds = rule_decls,
                         hs_valds  = hs_val_binds@(XValBindsLR
                                              (HsVBG val_binds val_sigs)) })
 = do {         -- Type-check the type and class decls, and all imported decls
                -- The latter come in via tycl_decls
        traceTc "Tc2 (src)" empty ;

                -- Source-language instances, including derivings,
                -- and import the supporting declarations
        traceTc "Tc3" empty ;
        dep_types <- xoptM LangExt.DependentTypes ;
        let { -- Stage methods and derived bindings only in a batch that derives
              -- all its clauses. See Note [Deriving for early source tables].
              stages = case previous_deriving of { DeriveAll{} -> True; _ -> False }
            ; is_syn_only_group tg =
                null (group_instds tg) && null (group_roles tg)
                && all (isSynDecl . unLoc) (group_tyclds tg)
            ; tg_defs tg = mkNameSet (map (tcdName . unLoc) (group_tyclds tg))
            ; tg_uses tg = group_ext tg `unionNameSet` externalDeclUses (group_tyclds tg, group_kisigs tg, group_instds tg)
            ; close_needed needed
                | let more = unionNameSets [ tg_uses tg | tg <- tycl_decls, is_syn_only_group tg
                                           , not (isEmptyNameSet (tg_defs tg `intersectNameSet` needed)) ]
                , not (isEmptyNameSet (more `minusNameSet` needed))
                = close_needed (needed `unionNameSet` more)
                | otherwise = needed
            ; non_syn_uses = externalDeclUses (deriv_decls, default_decls) `unionNameSet`
                             unionNameSets [ tg_uses tg | tg <- tycl_decls, not (is_syn_only_group tg) ]
            ; needed_early_syns = close_needed non_syn_uses
            ; val_bind_names = mkNameSet (collectHsValBinders CollNoDictBinders hs_val_binds)
            ; group_method_names = mkNameSet [ b | t <- tycl_decls, b <- hsTyClForeignBinders [t] [], isVarName b ]
            ; syn_val_triggers = val_bind_names `unionNameSet` group_method_names
                                 `unionNameSet` fromMaybe emptyNameSet deferred_val_names
            ; close_trailing deferred
                | let more = unionNameSets
                        [ tg_defs tg | tg <- tycl_decls, is_syn_only_group tg
                        , not (isEmptyNameSet (tg_uses tg `intersectNameSet` (syn_val_triggers `unionNameSet` deferred))) ]
                , not (isEmptyNameSet (more `minusNameSet` deferred))
                = close_trailing (deferred `unionNameSet` more)
                | otherwise = deferred
            ; wanted_trailing_syns = close_trailing emptyNameSet
            ; (trailing_syn_decls, main_tycl_decls) =
                if dep_types && stages && not (isEmptyNameSet wanted_trailing_syns)
                  then partition (\tg -> is_syn_only_group tg
                                      && not (isEmptyNameSet (tg_defs tg `intersectNameSet` wanted_trailing_syns))
                                      && isEmptyNameSet (tg_defs tg `intersectNameSet` needed_early_syns))
                                 tycl_decls
                  else ([], tycl_decls)
            ; trailing_syn_names = unionNameSets (map tg_defs trailing_syn_decls)
            ; unready_val_names = val_bind_names
                                  `unionNameSet` trailing_syn_names
                                  `unionNameSet` fromMaybe emptyNameSet deferred_val_names } ;
        (tcg_env0, inst_infos, th_bndrs0,
         XValBindsLR (HsVBG deriv_binds deriv_sigs), deferred_deriving)
            <- tcTyClsInstDecls previous_deriving main_tycl_decls deriv_decls default_decls val_binds ;

        updLclCtxt (\tcl_env -> tcl_env { tcl_th_bndrs = th_bndrs0 `plusNameEnv` tcl_th_bndrs tcl_env }) $
        setGblEnv tcg_env0 $ do {
        let { all_method_classes = tyClGroupTyClDecls main_tycl_decls
            ; (early_deriv_binds, early_deriv_sigs, late_deriv_binds, late_deriv_sigs)
                | dep_types, stages
                , null (localUses unready_val_names (deriv_binds, deriv_sigs))
                = (deriv_binds, deriv_sigs, [], [])
                | otherwise = ([], [], deriv_binds, deriv_sigs)
            ; (early_classes, late_classes)
                | dep_types, stages
                = partition (null . localUses unready_val_names) all_method_classes
                | otherwise = ([], all_method_classes)
            ; late_class_names = mkNameSet (map (tcdName . unLoc) late_classes)
            ; (early_insts, late_insts)
                | dep_types, stages
                = partition (\info ->
                    null (localUses unready_val_names (ib_binds (iBinds info)))
                    && null (localUses late_class_names (idType (instanceDFunId (iSpec info)))))
                    inst_infos
                | otherwise = ([], inst_infos) } ;

        (tcg_env_staged, early_dm_ids, early_open_defs, early_staged_binds) <-
          if null early_deriv_binds && null early_classes && null early_insts
            then do { g <- getGblEnv ; pure (g, [], (emptyNameEnv, emptyNameEnv), []) }
            else do {
              let { prev_bind_count = length (tcg_binds tcg_env0) } ;
              ((g1, l1, e_inst_binds), wanteds_inst) <- captureTopConstraints $ do {
                envs_d <- discardWarnings (tcTopBinds early_deriv_binds early_deriv_sigs) ;
                restoreEnvs envs_d $ do {
                  ib <- tcInstDecls2 early_classes early_insts ;
                  (g_cur, l_cur) <- getEnvs ;
                  pure (g_cur, l_cur, ib) } } ;
              let { new_deriv_binds = drop prev_bind_count (tcg_binds g1)
                  ; staged_binds = new_deriv_binds ++ e_inst_binds
                  ; dm_ids =
                      [ v
                      | bind <- e_inst_binds
                      , v <- collectHsBindBinders CollNoDictBinders (unLoc bind)
                      , take 3 (getOccString v) == "$dm" ] } ;
              evs_inst <- restoreEnvs (g1, l1) (simplifyTop wanteds_inst) ;
              let { g2 = (g1 `addEvBinds` evs_inst) { tcg_binds = tcg_binds tcg_env0 ++ staged_binds } } ;
              errs <- ifErrsM (pure True) (pure False) ;
              if errs
                then pure (g2, dm_ids, (emptyNameEnv, emptyNameEnv), staged_binds)
                else restoreEnvs (g2, l1) $ do {
                  (_, zonked_ev, zonked_staged, _, _, _, _) <-
                    withReadOnlyFinalZonk (zonkTopDecls (tcg_ev_binds g2) staged_binds [] [] [] []) ;
                  defer_on <- or <$> sequence
                    [ goptM Opt_DeferTypeErrors
                    , goptM Opt_DeferTypedHoles
                    , goptM Opt_DeferOutOfScopeVariables ] ;
                  (meth_tables0, _, _) <- sourceTableTyCons bindingCore True False zonked_staged ;
                  g3 <- installSourceTables meth_tables0 ;
                  (inst_defs, extra_meth_binds, extra_meth_tables, extra_dfuns) <-
                    if not defer_on && not (null staged_binds)
                      then do {
                        defs@(def_map, _) <- tryTcDiscardingErrs (pure (emptyNameEnv, emptyNameEnv))
                                               (opportunisticOpenDefinitions zonked_ev zonked_staged) ;
                        let { ds_pairs = nonDetNameEnvElts def_map } ;
                        (m_binds, m_tables, m_dfuns) <- certifyLocalInstanceMethods g3 zonked_staged ds_pairs ;
                        pure (defs, m_binds, m_tables, m_dfuns) }
                      else pure ((emptyNameEnv, emptyNameEnv), [], [], []) ;
                  g3b <- setGblEnv g3 (installSourceTables extra_meth_tables) ;
                  for_ extra_dfuns $ \(_, m_pairs) -> for_ m_pairs $ \(_, target) ->
                    keepAlive (idName target) ;
                  let { upd_dfuns =
                          [ let cur = case lookupTypeEnv (tcg_type_env g3b) (idName dfun) of
                                  Just (AnId existing) -> existing
                                  _                    -> dfun
                            in addSourceMethods cur m_pairs
                          | (dfun, m_pairs) <- extra_dfuns ] } ;
                  g3c <- setGblEnv g3b (tcExtendGlobalValEnv upd_dfuns getGblEnv) ;
                  let { all_staged = staged_binds ++ extra_meth_binds
                      ; all_zonked = zonked_staged ++ extra_meth_binds } ;
                  g4 <- installSourceMethods (const True) (g3c { tcg_binds = all_zonked, tcg_ev_binds = zonked_ev }) ;
                  let { g5 = g4 { tcg_binds = tcg_binds tcg_env0, tcg_ev_binds = tcg_ev_binds g2 } } ;
                  pure (g5, dm_ids, inst_defs, all_staged) } } ;

        setGblEnv tcg_env_staged $ do {
        (tcg_env, th_bndrs_syn) <-
          if null trailing_syn_decls
            then pure (tcg_env_staged, emptyNameEnv)
            else do {
              th_ref <- newTcRef emptyNameEnv ;
              (g_syn, _) <- withLocalOpenDefinitions early_open_defs $ do {
                (g_s, _, _, th_s) <- tcTyAndClassDecls trailing_syn_decls ;
                writeTcRef th_ref th_s ;
                l_s <- getLclEnv ;
                pure (g_s, l_s) } ;
              th_s <- readTcRef th_ref ;
              pure (g_syn, th_s) } ;

        updLclCtxt (\tcl_env -> tcl_env { tcl_th_bndrs = th_bndrs_syn `plusNameEnv` tcl_th_bndrs tcl_env }) $
        setGblEnv tcg_env       $ do {

                -- Foreign import declarations next.
        traceTc "Tc4" empty ;
        (fi_ids, fi_decls, fi_gres) <- tcForeignImports foreign_decls ;
        tcExtendGlobalValEnv fi_ids     $ do {

                -- Value declarations next.
                -- It is important that we check the top-level value bindings
                -- before the GHC-generated derived bindings, since the latter
                -- may be defined in terms of the former. (For instance,
                -- the bindings produced in a Data instance.)
        traceTc "Tc5" empty ;
        (tc_envs, rem_late_insts, mid_staged_inst_binds) <- do {
          mid_ref <- newTcRef ([], []) ;
          tc_envs' <- withLocalOpenDefinitions early_open_defs $ do {
            (envs', rem_insts, mid_binds) <-
              tcSourceValueBindsWithInsts stages early_dm_ids late_class_names
                (trailing_syn_names `unionNameSet` fromMaybe emptyNameSet deferred_val_names)
                late_insts group ;
            writeTcRef mid_ref (rem_insts, mid_binds) ;
            pure envs' } ;
          (rem_insts, mid_binds) <- readTcRef mid_ref ;
          pure (tc_envs', rem_insts, mid_binds) } ;
        restoreEnvs tc_envs $ do {

                -- Now GHC-generated derived bindings, generics, and selectors
                -- Do not generate warnings from compiler-generated code;
                -- hence the use of discardWarnings
        tc_envs@(tcg_env, tcl_env)
            <- discardWarnings (tcTopBinds late_deriv_binds late_deriv_sigs) ;
        restoreEnvs tc_envs $ do {  -- Environment doesn't change now

                -- Second pass over class and instance declarations,
                -- now using the kind-checked decls
        traceTc "Tc6" empty ;
        (inst_binds, pending_methods) <- case deferred_val_names of {
          Just _  -> pure ([], Just (early_dm_ids, late_classes, rem_late_insts)) ;
          Nothing -> tcExtendGlobalValEnv early_dm_ids $
                       (, Nothing) <$> tcInstDecls2 late_classes rem_late_insts } ;

                -- Foreign exports
        traceTc "Tc7" empty ;
        (foe_binds, foe_decls, foe_gres) <- tcForeignExports foreign_decls ;

                -- Annotations
        annotations <- tcAnnotations annotation_decls ;

                -- Rules
        rules <- tcRules rule_decls ;

                -- Wrap up
        traceTc "Tc7a" empty ;
        let { all_binds = early_staged_binds ++ mid_staged_inst_binds ++ inst_binds ++ foe_binds

            ; fo_gres = fi_gres `unionBags` foe_gres
            ; fo_fvs = foldr (\gre fvs -> fvs `addOneFN` (greName gre))
                                emptyFNs fo_gres

            ; sig_names = mkNameSet (collectHsValBinders CollNoDictBinders hs_val_binds)
                          `minusNameSet` getTypeSigNames val_sigs

                -- Extend the GblEnv with the (as yet un-zonked)
                -- bindings, rules, foreign decls
            ; tcg_env' = tcg_env { tcg_binds   = tcg_binds tcg_env ++ all_binds
                                 , tcg_sigs    = tcg_sigs tcg_env `unionNameSet` sig_names
                                 , tcg_rules   = tcg_rules tcg_env
                                                      ++ flattenRuleDecls rules
                                 , tcg_anns    = tcg_anns tcg_env ++ annotations
                                 , tcg_ann_env = extendAnnEnvList (tcg_ann_env tcg_env) annotations
                                 , tcg_fords   = tcg_fords tcg_env ++ foe_decls ++ fi_decls
                                 , tcg_dus     = tcg_dus tcg_env `plusDU` usesOnly fo_fvs } } ;
                                 -- tcg_dus: see Note [Newtype constructor usage in foreign declarations]

        -- See Note [Newtype constructor usage in foreign declarations]
        addUsedGREs NoDeprecationWarnings (bagToList fo_gres) ;

        tcg_env'' <- installForgetMTyCons tcg_env' ;
        return ((tcg_env'', tcl_env), pending_methods, deferred_deriving)
    }}}}}}}

tcTopSrcDeclGroupWithMethods _ _ _ = panic "tcTopSrcDeclGroup: ValBindsIn"

installForgetMTyCons :: TcGblEnv -> TcM TcGblEnv
installForgetMTyCons env = do
  forget_tcs <- drainForgetMTyCons (tcg_mod env)
  synth_funs <- drainSynthesizedSourceFuns (tcg_mod env)
  uninterp_owners <- drainUninterpRetainedOwners (tcg_mod env)
  let synth_ids   = [fid | (fid, _, _) <- synth_funs]
      synth_binds = [fb  | (_, fb, _)  <- synth_funs]
      synth_tcs   = [ftc | (_, _, ftc) <- synth_funs]
      all_cands   = forget_tcs ++ synth_tcs
      new_tcs     = [tc | tc <- all_cands
                        , isNothing (lookupTypeEnv (tcg_type_env env) (tyConName tc))]
  -- See Note [Names of synthesized families] in GHC.Tc.Gen.HsType.
  sequence_ [ checkSameSynthTyCon old (synthTyConEquations tc)
            | tc <- all_cands, Just (ATyCon old) <- [lookupTypeEnv (tcg_type_env env) (tyConName tc)] ]
  env1 <- if null new_tcs
          then pure env
          else setGblEnv env (fst <$> addTyConsToGblEnv new_tcs)
  let (matched_uninterp, pending_uninterp) =
        partition (\(owner_nm, _) -> case lookupTypeEnv (tcg_type_env env1) owner_nm of
                                       Just (AnId _) -> True
                                       _             -> False)
                  uninterp_owners
      upd_uninterp_ids =
        [ setIdDetails v (UninterpTableId owner_nm fam_tc' (isWithheldBodyId v))
        | (owner_nm, fam_tc) <- matched_uninterp
        , Just (AnId v) <- [lookupTypeEnv (tcg_type_env env1) owner_nm]
        , case idDetails v of { VanillaId -> True; WithheldBodyId -> True; _ -> False }
        , let fam_tc' = case lookupTypeEnv (tcg_type_env env1) (tyConName fam_tc) of
                          Just (ATyCon existing) -> existing
                          _                      -> fam_tc ]
  -- Keep owners whose top-level bindings have not entered tcg_type_env yet so
  -- the post-zonk installForgetMTyCons call attaches their UninterpTableId.
  unless (null pending_uninterp) $
    setGblEnv env1 $ for_ pending_uninterp (uncurry recordUninterpRetainedOwner)
  env1b <- if null upd_uninterp_ids
           then pure env1
           else setGblEnv env1 (tcExtendGlobalValEnv upd_uninterp_ids getGblEnv)
  if null synth_funs
    then pure env1b
    else setGblEnv env1b $ do
      env2 <- tcExtendGlobalValEnv synth_ids getGblEnv
      pure (env2 `addTypecheckedBinds` [synth_binds])

---------------------------
tcTyClsInstDecls :: BatchDeriving
                 -> [TyClGroup GhcRn]
                 -> [LDerivDecl GhcRn]
                 -> [LDefaultDecl GhcRn]
                 -> [(RecFlag, LHsBinds GhcRn)]
                 -> TcM (TcGblEnv,            -- The full inst env
                         [InstInfo GhcRn],    -- Source-code instance decls to
                                              -- process; contains all dfuns for
                                              -- this module
                          ThBindEnv,          -- TH binding levels
                          HsValBinds GhcRn,  -- Supporting bindings for derived instances
                         [DerivInfo])        -- Attached deriving for a later batch

tcTyClsInstDecls previous_deriving tycl_decls deriv_decls default_decls binds
 = tcAddDataFamConPlaceholders (tycl_decls >>= group_instds) $
   tcAddPatSynPlaceholders (getPatSynBinds binds) $
   do { (tcg_env, inst_info, deriv_info, th_bndrs)
          <- tcTyAndClassDecls tycl_decls ;

      ; setGblEnv tcg_env $ do {

          -- With the @TyClDecl@s and @InstDecl@s checked we're ready to
          -- process the deriving clauses, including data family deriving
          -- clauses discovered in @tcTyAndClassDecls@.
          --
          -- But only after we've typechecked 'default' declarations.
          -- See Note [Typechecking default declarations]
          defaults <- tcDefaultDecls default_decls
          ; extendDefaultEnvWithLocalDefaults defaults $ do {

          -- Careful to quit now in case there were instance errors, so that
          -- the deriving errors don't pile up as well.
          ; failIfErrsM
          ; let derive now later = do
                  (tcg_env', inst_info', val_binds) <- tcInstDeclsDeriv now deriv_decls
                  setGblEnv tcg_env' $ do
                    failIfErrsM
                    pure (tcg_env', inst_info' ++ inst_info, th_bndrs, val_binds, later)
          ; case previous_deriving of
              DeferDeriving -> pure (tcg_env, inst_info, th_bndrs, emptyValBindsRn, deriv_info)
              DeriveAll earlier -> derive (deriv_info ++ earlier) []
              DeriveReady blocked earlier -> do
                let infos = deriv_info ++ earlier
                supers <- derivSuperclasses tcg_env infos
                uncurry derive (readyDeriving tcg_env supers blocked infos)
      }}}

-- | How a source batch handles the attached deriving clauses of its types.
-- See Note [Deriving for early source tables].
data BatchDeriving
  = DeferDeriving
    -- ^ Return all attached deriving clauses for a later batch.
  | DeriveAll [DerivInfo]
    -- ^ Derive these clauses of earlier batches and all clauses of this batch.
  | DeriveReady NameSet [DerivInfo]
    -- ^ Derive the clauses that 'readyDeriving' selects, and return the
    -- others for a later batch. The set names the blocked classes.

-- | Split deriving clauses into the clauses that an early batch derives and
-- the clauses that it returns for a later batch. A clause is ready when
-- each local name in it is checked, and none of its classes and their
-- superclasses is blocked. A clause that is not ready blocks its classes,
-- because a ready clause can need its instance. The second argument gives
-- the superclasses of each checked class.
-- See Note [Deriving for early source tables].
readyDeriving :: TcGblEnv -> NameEnv [Name] -> NameSet -> [DerivInfo] -> ([DerivInfo], [DerivInfo])
readyDeriving env supers blocked0 infos = go blocked0
  where
    clauses = [ (idx, clause) | (idx, info) <- zip [0 :: Int ..] infos, clause <- di_clauses info ]
    go blocked
      | isEmptyNameSet (later_classes `minusNameSet` blocked) = (regroup now, regroup later)
      | otherwise = go (blocked `unionNameSet` later_classes)
      where
        (now, later) = partition (ready blocked . snd) clauses
        later_classes = mkNameSet (concatMap (clause_classes . snd) later)
    ready blocked clause =
      all (checkedName env) (names_in clause)
      && not (any (`elemNameSet` blocked) (concatMap with_supers (clause_classes clause)))
    with_supers cls = cls : fromMaybe [] (lookupNameEnv supers cls)
    clause_classes = derivClauseClasses
    names_in :: Data a => a -> [Name]
    names_in node = maybeToList (cast node) ++ concat (gmapQ names_in node)
    regroup pairs =
      [ info { di_clauses = cs }
      | (idx, info) <- zip [0 ..] infos
      , let cs = [ c | (i, c) <- pairs, i == idx ]
      , not (null cs) ]

{- *********************************************************************
*                                                                      *
        Checking for 'main'
*                                                                      *
************************************************************************
-}

-- | A module consisting solely of wired-in declarations must not define
-- instances or rules: GHC never loads its interface to look for them.
-- See Note [Loading instances for wired-in things] in GHC.Iface.Load.
checkWiredInOnlyModule :: TcGblEnv -> TcM ()
checkWiredInOnlyModule tcg_env
  | isWiredInOnlyModule (tcg_mod tcg_env)
  , not (null (tcg_insts tcg_env) && null (tcg_fam_insts tcg_env) && null (tcg_rules tcg_env))
  = pprPanic "checkWiredInOnlyModule" $
      vcat [ ppr (tcg_mod tcg_env) <+> text "must not declare instances or rules."
           , text "See Note [Loading instances for wired-in things] in GHC.Iface.Load." ]
  | otherwise
  = return ()

checkMainType :: TcGblEnv -> TcRn WantedConstraints
-- If this is the Main module, and it defines a function main,
--   check that its type is of form IO tau.
-- If not, do nothing
-- See Note [Dealing with main]
checkMainType tcg_env
  = do { hsc_env <- getTopEnv
       ; if tcg_mod tcg_env /= mainModIs (hsc_HUE hsc_env)
         then return emptyWC else

    do { rdr_env <- getGlobalRdrEnv
       ; let dflags    = hsc_dflags hsc_env
             main_occ  = getMainOcc dflags
             main_gres = lookupGRE rdr_env (LookupOccName main_occ SameNameSpace)
       ; case filter isLocalGRE main_gres of {
            []         -> return emptyWC ;
            (_:_:_)    -> return emptyWC ;
            [main_gre] ->

    do { let main_name = greName main_gre
             ctxt      = FunSigCtxt main_name NoRRC
       ; main_id   <- tcLookupId main_name
       ; (io_ty,_) <- getIOType
       ; let main_ty   = idType main_id
             eq_orig   = TypeEqOrigin { uo_actual    = main_ty
                                      , uo_expected  = io_ty
                                      , uo_thing     = Nothing
                                      , uo_invisible = Nothing }
       ; (_, lie)  <- captureTopConstraints       $
                      setMainCtxt main_name io_ty $
                      tcSubTypeSigma eq_orig ctxt main_ty io_ty
       ; return lie } } } }

checkMain :: Bool              -- False => no 'module M(..) where' header at all
          -> Maybe [LIE GhcPs] -- Export specs of Main module
          -> TcM TcGblEnv
-- If we are in module Main, check that 'main' is exported,
-- and generate the runMainIO binding that calls it
-- See Note [Dealing with main]
checkMain explicit_mod_hdr export_ies
 = do { hsc_env  <- getTopEnv
      ; tcg_env <- getGblEnv

      ; let dflags      = hsc_dflags hsc_env
            main_mod    = mainModIs (hsc_HUE hsc_env)
            main_occ    = getMainOcc dflags

            exported_mains :: [Name]
            -- Exported things that are called 'main'
            exported_mains  = [ name | avail <- tcg_exports tcg_env
                                     , name  <- availNames avail
                                     , nameOccName name == main_occ ]

      ; if | tcg_mod tcg_env /= main_mod
           -> -- Not the main module
              return tcg_env

           | [main_name] <- exported_mains
           -> -- The module indeed exports a function called 'main'
              generateMainBinding tcg_env main_name

           | otherwise
           -> assert (null exported_mains) $
              -- A fully-checked export list can't contain more
              -- than one function with the same OccName
              do { complain_no_main dflags main_mod main_occ
                 ; return tcg_env } }
  where
    complain_no_main dflags main_mod main_occ
      = unless (interactive && not explicit_mod_hdr) $
        addErrTc (noMainMsg main_mod main_occ)          -- #12906
      where
        interactive = ghcLink dflags == LinkInMemory
        -- Without an explicit module header...
        -- in interactive mode, don't worry about the absence of 'main'.
        -- in other modes, add error message and go on with typechecking.

    noMainMsg main_mod main_occ
      = TcRnMissingMain explicit_export_list main_mod main_occ
    explicit_export_list = explicit_mod_hdr && isJust export_ies

-- | Get the unqualified name of the function to use as the \"main\" for the main module.
-- Either returns the default name or the one configured on the command line with -main-is
getMainOcc :: DynFlags -> OccName
getMainOcc dflags = case mainFunIs dflags of
                      Just fn -> mkVarOccFS (mkFastString fn)
                      Nothing -> mkVarOccFS (fsLit "main")

generateMainBinding :: TcGblEnv -> Name -> TcM TcGblEnv
-- There is a single exported 'main' function, called 'foo' (say),
-- which may be locally defined or imported
-- Define and typecheck the binding
--     :Main.main :: IO res_ty = runMainIO res_ty foo
-- This wraps the user's main function in the top-level stuff
-- defined in runMainIO (eg catching otherwise un-caught exceptions)
-- See Note [Dealing with main]
generateMainBinding tcg_env main_name = do
    { traceTc "checkMain found" (ppr main_name)
    ; (io_ty, res_ty) <- getIOType
    ; let loc = getSrcSpan main_name
          main_expr_rn = L (noAnnSrcSpan loc) (mkHsVar (L (noAnnSrcSpan loc) main_name))
    ; (ev_binds, main_expr) <- setMainCtxt main_name io_ty $
                               tcCheckMonoExpr main_expr_rn io_ty

            -- See Note [Root-main Id]
            -- Construct the binding
            --      :Main.main :: IO res_ty = runMainIO res_ty main
    ; run_main_id <- tcLookupKnownOccId runMainIOOcc
    ; let { root_main_name =  mkExternalName rootMainKey rOOT_MAIN
                               (mkVarOccFS (fsLit "main"))
                               (getSrcSpan main_name)
          ; root_main_id = Id.mkExportedVanillaId root_main_name io_ty
          ; co  = mkWpTyApps [res_ty]
          -- The ev_binds of the `main` function may contain deferred
          -- type errors when type of `main` is not `IO a`. The `ev_binds`
          -- must be put inside `runMainIO` to ensure the deferred type
          -- error can be emitted correctly. See #13838.
          ; rhs = nlHsApp (mkLHsWrap co (nlHsVar run_main_id)) $
                    mkHsDictLet ev_binds main_expr
          ; main_bind = mkVarBind root_main_id rhs }

    ; return (tcg_env { tcg_main  = Just main_name
                      , tcg_binds = tcg_binds tcg_env
                                    ++ [main_bind]
                      , tcg_dus   = tcg_dus tcg_env
                                    `plusDU` usesOnly (unitFN main_name) })
                    -- Record the use of 'main', so that we don't
                    -- complain about it being defined but not used
    }

getIOType :: TcM (TcType, TcType)
-- Return (IO alpha, alpha) for fresh alpha
getIOType = do { ioTyCon <- tcLookupKnownKeyTyCon ioTyConKey
               ; res_ty <- newFlexiTyVarTy liftedTypeKind
               ; return (mkTyConApp ioTyCon [res_ty], res_ty) }

setMainCtxt :: Name -> TcType -> TcM a -> TcM (TcEvBinds, a)
setMainCtxt main_name io_ty thing_inside
  = setSrcSpan (getSrcSpan main_name) $
    addErrCtxt (MainCtxt main_name)   $
    checkConstraints skol_info [] []  $  -- Builds an implication if necessary
    thing_inside                         -- e.g. with -fdefer-type-errors
  where
    skol_info = SigSkol (FunSigCtxt main_name NoRRC) io_ty []

{- Note [Dealing with main]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
Dealing with the 'main' declaration is surprisingly tricky. Here are
the moving parts:

* The flag -main-is=M.foo allows you to set the main module to 'M',
  and the main function to 'foo'.  We access them through
      mainModIs  :: HscEnv -> Module     -- returns M
      getMainOcc :: DynFlags -> OccName  -- returns foo
  Of course usually M = Main, and foo = main.

* checkMainType: when typechecking module M, we add an extra check that
    foo :: IO tau, for some type tau.
  This avoids getting ambiguous-type errors from the monomorphism restriction
  applying to things like
      main = return ()
  Note that checkMainType does not consult the export list because
  we have not yet done rnExports (and can't do it until later).

* rnExports: checks the export list.  Very annoyingly, we can only do
  this after running any finalisers, which may add new declarations.
  That's why checkMainType and checkMain have to be separate.

* checkMain: does two things:
  - check that the export list does indeed export something called 'foo'
  - generateMainBinding: generate the root-main binding
       :Main.main = runMainIO M.foo
  See Note [Root-main Id]

An annoying consequence of having both checkMainType and checkMain is
that, when (but only when) -fdefer-type-errors is on, we may report an
ill-typed 'main' twice (as warnings): once in checkMainType and once
in checkMain. See test typecheck/should_fail/T13292.

We have the following tests to check this processing:
----------------+----------------------------------------------------------------------------------+
                |                                  Module Header:                                  |
                +-------------+-------------+-------------+-------------+-------------+------------+
                | module      | module Main | <No Header> | module Main |module       |module Main |
                |  Main(main) |             |             |   (module X)|   Main ()   |  (Sub.main)|
----------------+==================================================================================+
`main` function | ERROR:      | Main.main   | ERROR:      | Main.main   | ERROR:      | Sub.main   |
in Main module  |  Ambiguous  |             |  Ambiguous  |             |  `main` not |            |
and in imported |             |             |             |             |  exported   |            |
module Sub.     | T19397E1    | T16453M0    | T19397E2    | T16453M3    |             | T16453M1   |
                |             |             |             | X = Main    | Remark 2)   |            |
----------------+-------------+-------------+-------------+-------------+-------------+------------+
`main`function  | Sub.main    | ERROR:      | Sub.main    | Sub.main    | ERROR:      | Sub.main   |
only in imported|             | No `main` in|             |             |  `main` not |            |
submodule Sub.  |             |   `Main`    |             |             |  exported   |            |
                | T19397M0    | T16453E1    | T19397M1    | T16453M4    |             | T16453M5   |
                |             |             |             | X = Sub     | Remark 2)   |            |
----------------+-------------+-------------+-------------+-------------+-------------+------------+
`foo` function  | Sub.foo     | ERROR:      | Sub.foo     | Sub.foo     | ERROR:      | Sub.foo    |
in submodule    |             | No `foo` in |             |             |  `foo` not  |            |
Sub.            |             |   `Main`    |             |             |  exported   |            |
GHC option:     |             |             |             |             |             |            |
  -main-is foo  | T19397M2    | T19397E3    | T19397M3    | T19397M4    | T19397E4    | T16453M6   |
                | Remark 1)   |             |             | X = Sub     |             | Remark 3)  |
----------------+-------------+-------------+-------------+-------------+-------------+------------+

Remarks:
* The first line shows the exported `main` function or the error.
* The second line shows the coresponding test case.
* The module `Sub` contains the following functions:
     main :: IO ()
     foo :: IO ()
* Remark 1) Here the header is `Main (foo)`.
* Remark 2) Here we have no extra test case. It would exercise the same code path as `T19397E4`.
* Remark 3) Here the header is `Main (Sub.foo)`.


Note [Root-main Id]
~~~~~~~~~~~~~~~~~~~
The function that the RTS invokes is always :Main.main, which we call
root_main_id.  (Because GHC allows the user to have a module not
called Main as the main module, we can't rely on the main function
being called "Main.main".  That's why root_main_id has a fixed module
":Main".)

This is unusual: it's a LocalId whose Name has a Module from another
module. Tiresomely, we must filter it out again in GHC.Iface.Make, less we
get two defns for 'main' in the interface file!

When using `-fwrite-if-simplified-core` the root_main_id can end up in an interface file.
When the interface is read back in we have to add a special case when creating the
Id because otherwise we would go looking for the :Main module which obviously doesn't
exist. For this logic see GHC.IfaceToCore.mk_top_id.

There is also some similar (probably dead) logic in GHC.Rename.Env which says it
was added for External Core which faced a similar issue.

Note [runTcInteractive module graph]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The `withInteractiveModuleNode` function sets up the module graph which contains
the interactive module used by `runTcInteractive`.

The module graph is essentially the ambient module graph which is set up when
ghci loads a module using `load`, with the addition of the interactive module (Ghci<N>),
which imports the parts specified by the `InteractiveImports`.

Therefore `downsweepInteractiveImports` presumes that any import which is
determined to be from the home module is already present in the module graph.
This saves resummarising and performing the whole downsweep again if it's already been
done.

On the other hand, when GHCi starts up, and no modules have been loaded yet, the
module graph will be empty. Therefore `downsweepInteractiveImports` will perform
for the unit portion of the graph, if it's not already been performed.


Note [Interactive family instance visibility]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The home family instance environment also contains instances from modules
that GHCi has loaded but the prompt has not imported. Collect the family
instance modules from each interactive import, just as rnImports does for
a source module. Do not add interactive prompt modules (interactive:Ghci<N>)
to imp_finsts: those modules have no interface files on disk, and
loadDependentFamInstModules loads every matching module in imp_finsts.
Earlier prompt instances are already present in tcg_fam_inst_env via
ic_finsts, and GHC.Tc.Gen.HsType.tcConvertedNumeral treats interactive
prompt instances as visible when typechecking interactive inputs. A type
numeral in Vec Bool (n + 1) can then use a visible FromNatural instance
from either an interactive import or an earlier prompt declaration.
See Note [Registered type numerals] in GHC.Tc.Gen.HsType.

*********************************************************
*                                                       *
                GHCi stuff
*                                                       *
*********************************************************
-}

-- See Note [runTcInteractive module graph]
withInteractiveModuleNode :: HscEnv -> TcM a -> TcM a
withInteractiveModuleNode hsc_env thing_inside = do
  mg <- liftIO $ downsweepInteractiveImports hsc_env (hsc_IC hsc_env)
  -- The interactive module is not defined by a file, so the known home modules
  -- are unchanged.
  updTopEnv (\ env -> setModuleGraph (hsc_known_home_modules env) mg env) thing_inside

runTcInteractive
  :: TcMPluginHandling
  -> HscEnv
  -> TcRn a
  -> IO (Messages TcRnMessage, Maybe a)
-- ^ Initialise the tcg_inst_env with instances from all home modules.
-- This mimics the more selective call to hptInstances in tcRnImports
runTcInteractive tcm_plugin_handling hsc_env thing_inside
  = initTcInteractive tcm_plugin_handling hsc_env $
    withInteractiveModuleNode hsc_env $
    do { traceTc "setInteractiveContext" $
            vcat [ text "ic_tythings:" <+> vcat (map ppr (ic_tythings icxt))
                 , text "ic_insts:" <+> vcat (map (pprBndr LetBind . instanceDFunId) (instEnvElts ic_insts))
                 , text "icReaderEnv (LocalDef)" <+>
                      vcat (map ppr [ local_gres | gres <- nonDetOccEnvElts (icReaderEnv icxt)
                                                 , let local_gres = filter isLocalGRE gres
                                                 , not (null local_gres) ]) ]

       ; !(orphs, finsts) <- fmap (force . mconcat) . forM (ic_imports icxt) $ \i -> do
             -- Force the result to release the imported interfaces. See #15111.
             iface <- case i of
               IIModule m -> loadModuleInterface (text "runTcInteractive") m
               IIDecl decl -> do
                 let m = hsModuleName (unLoc (ideclName decl))
                     pkg = renameRawPkgQual (hsc_unit_env hsc_env) m (ideclPkgQual decl)
                 loadSrcInterface (text "runTcInteractive") LookupUser m NotBoot pkg
             pure (mi_module iface : dep_orphs (mi_deps iface), importedFamInstModules iface)

       ; (home_insts, home_fam_insts) <- liftIO $ UnitEnv.hugAllInstances (hsc_unit_env hsc_env)

       ; let imports = emptyImportAvails { imp_orphs = orphs
                                         , imp_finsts = moduleSetElts (mkModuleSet finsts) }

             upd_envs (gbl_env, lcl_env) = (gbl_env', lcl_env')

               where
                 gbl_env' = gbl_env
                   { tcg_rdr_env      = icReaderEnv icxt
                   , tcg_type_env     = type_env
                   , tcg_inst_env     = tcg_inst_env gbl_env `unionInstEnv` ic_insts `unionInstEnv` home_insts
                   , tcg_fam_inst_env = extendFamInstEnvList
                              (extendFamInstEnvList (tcg_fam_inst_env gbl_env)
                                                    ic_finsts)
                              home_fam_insts
                   , tcg_fix_env      = ic_fix_env icxt
                   , tcg_default      = ic_default icxt
                        -- See Note [Interactive family instance visibility].
                   , tcg_imports      = imports }

                 lcl_env' = modifyLclCtxt (tcExtendLocalTypeEnv lcl_ids) lcl_env

       ; updEnvs upd_envs thing_inside }
  where
    icxt = hsc_IC hsc_env
    (ic_insts, ic_finsts) = ic_instances icxt
    (lcl_ids, top_ty_things) = partitionWith is_closed (ic_tythings icxt)

    is_closed :: TyThing -> Either (Name, TcTyThing) TyThing
    -- Put Ids with free type variables (always RuntimeUnks)
    -- in the *local* type environment
    -- See Note [Initialising the type environment for GHCi]
    is_closed thing
      | AnId id <- thing
      , not (isTypeClosedLetBndr id)
      = Left (idName id, ATcId { tct_id = id
                               , tct_info = NotLetBound })
      | otherwise
      = Right thing

    type_env1 = mkTypeEnvWithImplicits top_ty_things
    type_env  = extendTypeEnvWithIds type_env1
              $ map instanceDFunId (instEnvElts ic_insts)
                -- Putting the dfuns in the type_env
                -- is just to keep Core Lint happy

{- Note [Initialising the type environment for GHCi]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Most of the Ids in ic_things, defined by the user in 'let' stmts,
have closed types. E.g.
   ghci> let foo x y = x && not y

However the GHCi debugger creates top-level bindings for Ids whose
types have free RuntimeUnk skolem variables, standing for unknown
types.  If we don't register these free TyVars as global TyVars then
the typechecker will try to quantify over them and fall over in
skolemiseQuantifiedTyVar. so we must add any free TyVars to the
typechecker's global TyVar set.  That is done by using
tcExtendLocalTypeEnv.

We do this by splitting out the Ids with open types, using 'is_closed'
to do the partition.  The top-level things go in the global TypeEnv;
the open, NotTopLevel, Ids, with free RuntimeUnk tyvars, go in the
local TypeEnv.

Note that we don't extend the local RdrEnv (tcl_rdr); all the in-scope
things are already in the interactive context's GlobalRdrEnv.
Extending the local RdrEnv isn't terrible, but it means there is an
entry for the same Name in both global and local RdrEnvs, and that
lead to duplicate "perhaps you meant..." suggestions (e.g. T5564).

We don't bother with the tcl_th_bndrs environment either.
-}

{- Note [Large eliminations in GHCi let statements]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A declaration at the GHCi prompt goes through tcRnDeclsi, so the
source-table finisher certifies its large eliminations. A `let` statement
goes through tcRnStmt, which never runs the finisher. So after
`let { g :: Nat -> Type; g x = Fin (Succ x) }`, a later type cannot reduce
`g Zero` or use `g` unapplied. The User's Guide documents this limit, and
the declaration form is the workaround.

sourceTableTyCons needs owners with external Names: it names each table
from its owner and looks the owner up in the type environment. The
binds of a `let` statement bind internal Ids. tcRnStmt externalises
them only after type checking, and the typechecked binds still mention
the internal Ids. Two ways to remove the limit:
  B1. Rename the statement binds to the externalised Ids before
      certification, and add the new tables to the interactive context
      with the bound Ids.
  B2. Give sourceTableTyCons a statement variant that makes external
      Names for the tables of local owners.
-}

-- | The returned [Id] is the list of new Ids bound by this statement. It can
-- be used to extend the InteractiveContext via extendInteractiveContext.
--
-- The returned TypecheckedHsExpr is of type IO [ Any ], a list of the bound
-- values, coerced to Any.
-- TODO: See Note [Large eliminations in GHCi let statements].
tcRnStmt :: HscEnv -> GhciLStmt GhcPs
         -> IO (Messages TcRnMessage, Maybe ([Id], LHsExpr GhcTc, FixityEnv))
tcRnStmt hsc_env rdr_stmt =
  fmap (fmap (fmap bind_aliases)) (tcRnStmtWithAliases hsc_env rdr_stmt)
  where
    bind_aliases (ids, aliases, expr, fix_env) =
      (ids, bindGhciPromptAliases aliases expr, fix_env)

-- | Return the selected plan's zonked aliases separately for desugaring.
tcRnStmtWithAliases :: HscEnv -> GhciLStmt GhcPs
                    -> IO (Messages TcRnMessage,
                           Maybe ([Id], [(Id, Id)], LHsExpr GhcTc, FixityEnv))
tcRnStmtWithAliases hsc_env rdr_stmt
  = runTcInteractive StartAndStopTcMPlugins hsc_env $ do {
    -- Don't bother to keep TcM plugins running, as the consumer of
    -- the output of 'tcRnStmt' is 'deSugarExpr' which has no need to
    -- invoke 'TcM' plugins, unlike Note [Stop TcM plugins after desugaring] in GHC.Driver.Main.

    -- The real work is done here
    ((bound_ids, aliases, tc_expr), fix_env) <- tcUserStmt rdr_stmt ;
    _ <- drainForgetMTyCons =<< getModule ;
    _ <- drainSynthesizedSourceFuns =<< getModule ;
    _ <- drainUninterpRetainedOwners =<< getModule ;
    (zonked_aliases, zonked_expr) <- zonkTopGhciExpr aliases tc_expr ;
    zonked_ids  <- zonkTopBndrs bound_ids ;
    env <- getGblEnv ;
    checkOptionalSourceUses env ;

    failIfErrsM ;  -- we can't do the next step if there are
                   -- representation polymorphism errors
                   -- test case: ghci/scripts/T13202{,a}

        -- None of the Ids should be of unboxed type, because we
        -- cast them all to HValues in the end!
    mapM_ (addErr . TcRnGhciUnliftedBind) $
      filter (mightBeUnliftedType . idType) zonked_ids ;

    traceTc "tcs 1" empty ;
    this_mod <- getModule ;
    global_ids <- mapM (externaliseAndTidyId this_mod) zonked_ids ;
        -- Note [Interactively-bound Ids in GHCi] in GHC.Driver.Env

    traceOptTcRn Opt_D_dump_tc
        (vcat [text "Bound Ids" <+> pprWithCommas ppr global_ids,
               text "Typechecked expr" <+> ppr (bindGhciPromptAliases zonked_aliases zonked_expr)]) ;

    return (global_ids, zonked_aliases, zonked_expr, fix_env)
    }

{-
--------------------------------------------------------------------------
                Typechecking Stmts in GHCi

Here is the grand plan, implemented in tcUserStmt

        What you type                   The IO [HValue] that hscStmt returns
        -------------                   ------------------------------------
        let pat = expr          ==>     let pat = expr in return [coerce HVal x, coerce HVal y, ...]
                                        bindings: [x,y,...]

        pat <- expr             ==>     expr >>= \ pat -> return [coerce HVal x, coerce HVal y, ...]
                                        bindings: [x,y,...]

        expr (of IO type)       ==>     expr >>= \ it -> return [coerce HVal it]
          [NB: result not printed]      bindings: [it]

        expr (of non-IO type,   ==>     let it = expr in print it >> return [coerce HVal it]
          result showable)              bindings: [it]

        expr (of non-IO type,
          result not showable)  ==>     error
-}

-- | A plan is an attempt to lift some code into the IO monad.
type PlanResult = ([Id], [(Id, Id)], LHsExpr GhcTc)
type Plan = TcM PlanResult

-- | Try the plans in order. If one fails (by raising an exn), try the next.
-- If one succeeds, take it.
runPlans :: NonEmpty Plan -> Plan
runPlans = foldr1 (flip tryTcDiscardingErrs)

-- | Typecheck (and 'lift') a stmt entered by the user in GHCi into the
-- GHCi 'environment'.
--
-- By 'lift' and 'environment we mean that the code is changed to
-- execute properly in an IO monad. See Note [Interactively-bound Ids
-- in GHCi] in GHC.Driver.Env for more details. We do this lifting by trying
-- different ways ('plans') of lifting the code into the IO monad and
-- type checking each plan until one succeeds.
tcUserStmt :: GhciLStmt GhcPs -> TcM (PlanResult, FixityEnv)

-- An expression typed at the prompt is treated very specially
tcUserStmt (L loc (BodyStmt _ expr _ _))
  = do  { (rn_expr, fvs) <- checkNoErrs (rnLExpr expr)
        ; aliases <- ghciPromptAliases fvs

        ; dumpOptTcRn Opt_D_dump_rn_ast "Renamer" FormatHaskell
            (showAstData NoBlankSrcSpan NoBlankEpAnnotations rn_expr)
               -- Don't try to typecheck if the renamer fails!
        ; ghciStep <- getGhciStepIO
        ; uniq <- newUnique
        ; let loc' = noAnnSrcSpan $ locA loc
        ; interPrintName <- getInteractivePrintName
        ; bindIOName     <- rnLookupKnownOccName bindIOIdOcc
        ; thenIOName     <- rnLookupKnownOccName thenIOIdOcc
        ; let fresh_it  = itName uniq (locA loc)
              matches   = [mkMatch (mkPrefixFunRhs (L loc' fresh_it) noAnn) (noLocA []) rn_expr
                                   (noLocA emptyLocalBinds)]
              -- [it = expr]
              the_bind  = L loc $ (mkTopFunBind FromSource
                                     (L loc' fresh_it) matches)
                                         { fun_ext = fvs }
              -- Care here!  In GHCi the expression might have
              -- free variables, and they in turn may have free type variables
              -- (if we are at a breakpoint, say).  We must put those free vars

              -- [let it = expr]
              let_stmt  = L loc $ LetStmt noAnn $ noLocA $ HsValBinds noAnn
                           $ XValBindsLR
                               (HsVBG [(NonRecursive,[the_bind])] [])

              -- [it <- e]
              bind_stmt = L loc $ BindStmt
                                       (XBindStmtRn
                                          { xbsrn_bindOp = mkRnSyntaxExpr bindIOName
                                          , xbsrn_failOp = Nothing
                                          })
                                       (L loc (VarPat noExtField (L loc' fresh_it)))
                                       (nlHsApp ghciStep rn_expr)

              -- [; print it]
              print_it  = L loc $ BodyStmt noExtField
                                           (nlHsApp (nlHsVar interPrintName)
                                           (nlHsVar fresh_it))
                                           (mkRnSyntaxExpr thenIOName)
                                                  noSyntaxExpr

              -- NewA
              no_it_a = L loc $ BodyStmt noExtField (nlHsApps bindIOName
                                       [rn_expr , nlHsVar interPrintName])
                                       (mkRnSyntaxExpr thenIOName)
                                       noSyntaxExpr

              no_it_b = L loc $ BodyStmt noExtField (rn_expr)
                                       (mkRnSyntaxExpr thenIOName)
                                       noSyntaxExpr

              no_it_c = L loc $ BodyStmt noExtField
                                      (nlHsApp (nlHsVar interPrintName) rn_expr)
                                      (mkRnSyntaxExpr thenIOName)
                                      noSyntaxExpr

              -- See Note [GHCi Plans]

              it_plans =
                    -- Plan A
                    do { stuff@([it_id], _, _) <- tcGhciStmts aliases [bind_stmt, print_it]
                       ; it_ty <- liftZonkM $ zonkTcType (idType it_id)
                       ; when (isUnitTy it_ty) failM
                       ; return stuff } :|

                        -- Plan B; a naked bind statement
                  [ tcGhciStmts aliases [bind_stmt]

                        -- Plan C; check that the let-binding is typeable all by itself.
                        -- If not, fail; if so, try to print it.
                        -- The two-step process avoids getting two errors: one from
                        -- the expression itself, and one from the 'print it' part
                        -- This two-step story is very clunky, alas
                  , do { _ <- checkNoErrs (discardWarnings (tcGhciStmts aliases [let_stmt]))
                                --- checkNoErrs defeats the error recovery of let-bindings
                                --- discardWarnings: warnings come from the second typecheck
                       ; tcGhciStmts aliases [let_stmt, print_it] } ]

              -- Plans where we don't bind "it"
              no_it_plans =
                tcGhciStmts aliases [no_it_a] :|
                tcGhciStmts aliases [no_it_b] :
                tcGhciStmts aliases [no_it_c] :
                []

        ; generate_it <- goptM Opt_NoIt

        -- We disable `-fdefer-type-errors` in GHCi for naked expressions.
        -- See Note [Deferred type errors in GHCi]

        -- NB: The flag `-fdefer-type-errors` implies `-fdefer-type-holes`
        -- and `-fdefer-out-of-scope-variables`. However the flag
        -- `-fno-defer-type-errors` doesn't imply `-fdefer-type-holes` and
        -- `-fno-defer-out-of-scope-variables`. Thus the later two flags
        -- also need to be unset here.
        ; plan <- unsetGOptM Opt_DeferTypeErrors $
                  unsetGOptM Opt_DeferTypedHoles $
                  unsetGOptM Opt_DeferOutOfScopeVariables $
                    runPlans $ if generate_it
                                 then no_it_plans
                                 else it_plans

        ; dumpOptTcRn Opt_D_dump_tc_ast "Typechecker AST" FormatHaskell
              (showAstData NoBlankSrcSpan NoBlankEpAnnotations plan)

        ; fix_env <- getFixityEnv
        ; return (plan, fix_env) }

{- Note [Deferred type errors in GHCi]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In GHCi, we ensure that type errors don't get deferred when type checking the
naked expressions. Deferring type errors here is unhelpful because the
expression gets evaluated right away anyway. It also would potentially emit
two redundant type-error warnings, one from each plan.

#14963 reveals another bug that when deferred type errors is enabled
in GHCi, any reference of imported/loaded variables (directly or indirectly)
in interactively issued naked expressions will cause ghc panic. See more
detailed discussion in #14963.

The interactively issued declarations, statements, as well as the modules
loaded into GHCi, are not affected. That means, for declaration, you could
have

    Prelude> :set -fdefer-type-errors
    Prelude> x :: IO (); x = putStrLn True
    <interactive>:14:26: warning: [-Wdeferred-type-errors]
        ? Couldn't match type ‘Bool’ with ‘[Char]’
          Expected type: String
            Actual type: Bool
        ? In the first argument of ‘putStrLn’, namely ‘True’
          In the expression: putStrLn True
          In an equation for ‘x’: x = putStrLn True

But for naked expressions, you will have

    Prelude> :set -fdefer-type-errors
    Prelude> putStrLn True
    <interactive>:2:10: error:
        ? Couldn't match type ‘Bool’ with ‘[Char]’
          Expected type: String
            Actual type: Bool
        ? In the first argument of ‘putStrLn’, namely ‘True’
          In the expression: putStrLn True
          In an equation for ‘it’: it = putStrLn True

    Prelude> let x = putStrLn True
    <interactive>:2:18: warning: [-Wdeferred-type-errors]
        ? Couldn't match type ‘Bool’ with ‘[Char]’
          Expected type: String
            Actual type: Bool
        ? In the first argument of ‘putStrLn’, namely ‘True’
          In the expression: putStrLn True
          In an equation for ‘x’: x = putStrLn True
-}

tcUserStmt rdr_stmt@(L loc _)
  = do { (([rn_stmt], fix_env), fvs) <- checkNoErrs $
           rnStmts (HsDoStmt GhciStmtCtxt) rnExpr [rdr_stmt] $ \_ -> do
             fix_env <- getFixityEnv
             return (fix_env, emptyFNs)
            -- Don't try to typecheck if the renamer fails!
       ; aliases <- ghciPromptAliases fvs
       ; traceRn "tcRnStmt" (vcat [ppr rdr_stmt, ppr rn_stmt, ppr fvs])
       ; rnDump rn_stmt ;

       ; opt_pr_flag <- goptM Opt_PrintBindResult
       ; ghciStep   <- getGhciStepIO
       ; printName  <- rnLookupKnownOccName printIdOcc
       ; thenIOName <- rnLookupKnownOccName thenIOIdOcc
       ; let gi_stmt | (L loc (BindStmt x pat expr)) <- rn_stmt
                     = L loc $ BindStmt x pat (nlHsApp ghciStep expr)
                     | otherwise
                     = rn_stmt

             mk_print_result_plan stmt v
               = do { stuff@([v_id], _, _) <- tcGhciStmts aliases [stmt, mk_print v]
                    ; v_ty <- liftZonkM $ zonkTcType (idType v_id)
                    ; when (isUnitTy v_ty || not (isTauTy v_ty)) failM
                    ; return stuff }

             mk_print v = L loc $ BodyStmt noExtField (nlHsApp (nlHsVar printName)
                                           (nlHsVar v))
                                           (mkRnSyntaxExpr thenIOName) noSyntaxExpr

             print_result_plan
               | opt_pr_flag                         -- The flag says "print result"
               , [v] <- collectLStmtBinders CollNoDictBinders gi_stmt  -- One binder
               = Just $ mk_print_result_plan gi_stmt v
               | otherwise = Nothing

        -- The plans are:
        --      [stmt; print v]         if one binder and not v::()
        --      [stmt]                  otherwise
       ; plan <- runPlans $ maybe id (NE.<|) print_result_plan $
                 NE.singleton $ tcGhciStmts aliases [gi_stmt]
       ; return (plan, fix_env) }

{-
Note [GHCi Plans]
~~~~~~~~~~~~~~~~~
When a user types an expression in the repl we try to print it in three different
ways. Also, depending on whether -fno-it is set, we bind a variable called `it`
which can be used to refer to the result of the expression subsequently in the repl.

The normal plans are :
  A. [it <- e; print e]     but not if it::()
  B. [it <- e]
  C. [let it = e; print it]

When -fno-it is set, the plans are:
  A. [e >>= print]
  B. [e]
  C. [let it = e in print it]

The reason for -fno-it is explained in #14336. `it` can lead to the repl
leaking memory as it is repeatedly queried.
-}

-- | Create one lazy alias per eligible earlier prompt binding. Use the
-- renamed Name to distinguish different bindings of the same identifier.
-- See Note [Runtime indices from earlier GHCi commands].
ghciPromptAliases :: NameSet -> TcM [(Id, Id)]
ghciPromptAliases names = do
  enabled <- xoptM LangExt.DependentTypes
  if not enabled then return [] else do
    env <- tcg_type_env <$> getGblEnv
    fmap catMaybes $ forM (nameSetElemsStable names) $ \name ->
      case lookupTypeEnv env name of
        Just (AnId rhs)
          | Just mod <- nameModule_maybe name, isInteractiveModule mod
          , isGlobalId rhs, isManyTy (idMult rhs), isVarOcc (nameOccName name)
          , let ty = idType rhs
          , isTauTy ty, not (isFunTy ty), noFreeVarsOfType ty
          , isNativeOpaqueValueType ty -> do
              alias_name <- newName (nameOccName name)
              return (Just (mkLocalId alias_name ManyTy ty, rhs))
        _ -> return Nothing

bindGhciPromptAliases :: [(Id, Id)] -> LHsExpr GhcTc -> LHsExpr GhcTc
bindGhciPromptAliases [] body = body
bindGhciPromptAliases aliases body =
  noLocA (HsLet noExtField (noLocA binds) body)
  where
    binds = HsValBinds noAnn (XValBindsLR (HsVBG
      [(NonRecursive, [bind alias rhs]) | (alias, rhs) <- aliases] []))
    bind alias rhs = noLocA PatBind
      { pat_ext = XPatBindTc (idType alias) [] [] ManyTy
      , pat_lhs = noLocA (LazyPat noExtField (noLocA (VarPat noExtField (noLocA alias))))
      , pat_mods = []
      , pat_rhs = unguardedGRHSs (nameSrcSpan (idName rhs)) (nlHsVar rhs) noAnn }

{- Note [Runtime indices from earlier GHCi commands]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A previous command's value has an external Name so the bytecode compiler
can find the existing closure. Look up the global Id in ordinary
expressions. Retained operands use a fresh local Id and the usual
lexical scope rules. Repeated occurrences share one alias. Rebinding
the same spelling resolves to a different global Name.

The normal driver passes the aliases to the desugarer. A lazy Core let
binds each alias that occurs in the Core expression, including in its
types and coercions. The 'tcRnStmt' API returns a self-contained
expression. It binds the aliases with explicit lazy patterns. Both forms
stay lazy under Strict.

The aliases live only in the statements and expressions of this command.
After solving its constraints, check the exported result types with
`tcCloseRuntimeScope` before giving GHCi a new Id or a visible type. A
closed result can leave. A nominal family reduction can close the type
without changing the value passed through `Any`. An exposed type cannot
refer to an alias. A constructor that packages the index with its value
can leave the command because its result type binds the index internally.
-}

any_lifted :: Type
any_lifted = anyTypeOfKind liftedTypeKind

-- | Typecheck the statements given and then return the results of the
-- statement in the form 'IO [Any]'.
tcGhciStmts :: [(Id, Id)] -> [GhciLStmt GhcRn] -> TcM PlanResult
tcGhciStmts aliases stmts
 = tcExtendGhciPromptAliases aliases $ do { ioTyCon <- tcLookupKnownKeyTyCon ioTyConKey
      ; ret_id  <- tcLookupKnownOccId returnIOIdOcc             -- return @ IO
      ; let ret_ty      = mkListTy any_lifted
            io_ret_ty   = mkTyConApp ioTyCon [ret_ty]
            tc_io_stmts = tcStmtsAndThen (HsDoStmt GhciStmtCtxt) tcDoStmt stmts
                                         (mkCheckExpType io_ret_ty)
            names = collectLStmtsBinders CollNoDictBinders stmts

        -- OK, we're ready to typecheck the stmts
      ; traceTc "GHC.Tc.Module.tcGhciStmts: tc stmts" empty
      ; ((tc_stmts, ids), lie) <- captureTopConstraints $
                                  tc_io_stmts $ \ _ ->
                                  mapM tcLookupId names
                        -- Look up the names right in the middle,
                        -- where they will all be in scope

        -- Simplify the context
      ; traceTc "GHC.Tc.Module.tcGhciStmts: simplify ctxt" empty
      ; const_binds <- checkNoErrs (simplifyInteractive lie)
                -- checkNoErrs ensures that the plan fails if context redn fails


      ; exposed <- forM ids $ \ident -> do
          Reduction _ ty <- setSrcSpan (nameSrcSpan (idName ident)) $
            tcCloseRuntimeScope (map (idName . fst) aliases)
              (OccurrenceOf (idName ident)) (idType ident)
          return (setIdType ident ty)

      ; traceTc "GHC.Tc.Module.tcGhciStmts: done" empty

      -- ret_expr is the expression
      --      returnIO @[Any] [unsafeCoerce# @Any x, ..,  unsafeCoerce# @Any z]
      --
      -- Despite the inconvenience of building the type applications etc,
      -- this *has* to be done in type-annotated post-typecheck form
      -- because we are going to return a list of *polymorphic* values
      -- coerced to type Any. If we built a *source* stmt
      --      return [coerce x, ..., coerce z]
      -- then the type checker would instantiate x..z, and we wouldn't
      -- get their *polymorphic* values.  (And we'd get ambiguity errs
      -- if they were overloaded, since they aren't applied to anything.)
      --
      -- We use Any rather than a dummy type such as () because of
      -- the rules of unsafeCoerce#; see Unsafe/Coerce.hs for the details.

      ; unsafe_coerce_id <- tcLookupKnownKeyId unsafeCoercePrimIdKey
           -- We use unsafeCoerce# here because of (U11) in
           -- Note [Implementing unsafeCoerce] in base:Unsafe.Coerce

      ; let ret_expr = nlHsApp (nlHsTyApp ret_id [ret_ty]) $
                       noLocA $ ExplicitList any_lifted $
                       map mk_item ids

            mk_item id = unsafe_coerce_id `nlHsTyApp` [ getRuntimeRep (idType id)
                                                      , getRuntimeRep any_lifted
                                                      , idType id, any_lifted]
                                          `nlHsApp` nlHsVar id
            stmts = tc_stmts ++ [noLocA (mkLastStmt ret_expr)]

      ; return (exposed, aliases, mkHsDictLet (EvBinds const_binds) $
                 noLocA (HsDo io_ret_ty GhciStmtCtxt (noLocA stmts)))
    }

-- | Generate a typed ghciStepIO expression (ghciStep :: Ty a -> IO a)
getGhciStepIO :: TcM (LHsExpr GhcRn)
getGhciStepIO = do
    ghciTy <- getGHCiMonad
    a_tv <- newName (mkTyVarOccFS (fsLit "a"))
    ioTyCon <- tcLookupKnownKeyTyCon ioTyConKey
    let ghciM   = nlHsAppTy (nlHsTyVar NotPromoted ghciTy) (nlHsTyVar NotPromoted a_tv)
        ioM     = nlHsAppTy (nlHsTyVar NotPromoted (tyConName ioTyCon)) (nlHsTyVar NotPromoted a_tv)

        step_ty :: LHsSigType GhcRn
        step_ty = noLocA $ HsSig
                     { sig_bndrs = HsOuterImplicit{hso_ximplicit = [a_tv]}
                     , sig_ext = noExtField
                     , sig_body = nlHsFunTy ghciM ioM }

        stepTy :: LHsSigWcType GhcRn
        stepTy = mkEmptyWildCardBndrs step_ty

    ghciStepIoMName <- idName <$> tcLookupKnownOccId ghciStepIoMOcc
    return (noLocA $ ExprWithTySig noExtField (nlHsVar ghciStepIoMName) stepTy)

getGHCiMonad :: TcRn Name
getGHCiMonad = do { hsc <- getTopEnv
                  ; monad_id <- case ic_monad $ hsc_IC hsc of
                      ExactOcc occ -> tyConName <$> tcLookupKnownOccTyCon occ
                      ExactName nm -> pure nm
                  ; return monad_id }

getInteractivePrintName :: TcRn Name
getInteractivePrintName = do { hsc <- getTopEnv
                             ; print_id <- case ic_int_print $ hsc_IC hsc of
                                 ExactOcc occ -> idName <$> tcLookupKnownOccId occ
                                 ExactName nm -> pure nm
                             ; return print_id }

isGHCiMonad :: HscEnv -> String -> IO (Messages TcRnMessage, Maybe Name)
isGHCiMonad hsc_env ty
  = runTcInteractive NoTcMPlugins hsc_env $ do
        rdrEnv <- getGlobalRdrEnv
        let occIO = lookupOccEnv rdrEnv (mkOccName tcName ty)
        case occIO of
            Just [n] -> do
                let name = greName n
                ghciClass <- tcLookupKnownOccClass ghciIoClassOcc
                userTyCon <- tcLookupTyCon name
                let userTy = mkTyConApp userTyCon []
                _ <- tcLookupInstance ghciClass [userTy]
                return name
            _ -> failWithTc $ TcRnGhciMonadLookupFail ty occIO

-- | How should we infer a type? See Note [TcRnExprMode]
data TcRnExprMode = TM_Inst     -- ^ Instantiate inferred quantifiers only (:type)
                  | TM_Default  -- ^ Instantiate all quantifiers,
                                --   and do eager defaulting (:type +d)

-- | tcRnExpr just finds the type of an expression
--   for :type
tcRnExpr :: HscEnv
         -> TcRnExprMode
         -> LHsExpr GhcPs
         -> IO (Messages TcRnMessage, Maybe Type)
tcRnExpr hsc_env mode rdr_expr
  = runTcInteractive StartAndStopTcMPlugins hsc_env $
    do {

    (rn_expr, fvs) <- rnLExpr rdr_expr ;
    failIfErrsM ;
    aliases <- ghciPromptAliases fvs ;
    tcExtendGhciPromptAliases aliases $ do {

    -- Typecheck the expression
    ((tclvl, (_tc_expr, res_ty)), lie)
          <- captureTopConstraints $
             pushTcLevelM          $
             (if inst then tcInferRho rn_expr
                      else tcInferSigma rn_expr);

    -- Generalise
    uniq <- newUnique ;
    let { fresh_it = itName uniq (getLocA rdr_expr) } ;
    ((qtvs, dicts, _, _), residual)
         <- captureConstraints $
            simplifyInfer TopLevel tclvl infer_mode
                          []    {- No sig vars -}
                          [(fresh_it, res_ty)]
                          lie ;

    -- Ignore the dictionary bindings
    _ <- perhaps_disable_default_warnings $
         simplifyInteractive residual ;

    let { all_expr_ty = mkInfForAllTys [(unmatchableDataConTy,tv) | tv <- qtvs] $
                        mkPhiTy (map idType dicts) res_ty } ;
    Reduction _ closed_ty <- setSrcSpanA (getLoc rn_expr) $
      tcCloseRuntimeScope (map (idName . fst) aliases) (lexprCtOrigin rn_expr) all_expr_ty ;
    ty <- liftZonkM $ zonkTcType closed_ty ;

    -- See Note [Normalising the type in :type]
    fam_envs <- tcGetFamInstEnvs ;
    let { normalised_type = reductionReducedType $ normaliseTypeWithFuel 2000 fam_envs Nominal ty
          -- normaliseType returns a coercion which we discard, so the Role is irrelevant.
        ; final_type = if isSigmaTy res_ty then ty else normalised_type } ;
    return final_type } }
  where
    -- Optionally instantiate the type of the expression
    -- See Note [TcRnExprMode]
    (inst, infer_mode, perhaps_disable_default_warnings) = case mode of
      TM_Inst    -> (False, NoRestrictions,  id)
      TM_Default -> (True,  EagerDefaulting, unsetWOptM Opt_WarnTypeDefaults)

{- Note [Implementing :type]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider   :type const

We want    forall a b. a -> b -> a
and not    forall {a}{b}. a -> b -> a

The latter is what we'd get if we eagerly instantiated and then
re-generalised with Inferred binders.  It makes a difference, because
it tells us we where we can use Visible Type Application (VTA).

And also for   :type const @Int
we want        forall b. Int -> b -> Int
and not        forall {b}. Int -> b -> Int

Solution: use tcInferSigma, which in turn uses tcInferApp, which
has a special case for application chains.

Note [Normalising the type in :type]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In :t <expr> we usually normalise the type (to simplify type functions)
before displaying the result.  Reason (see #10321): otherwise we may show
types like
    <expr> :: Vec (1+2) Int
rather than the simpler
    <expr> :: Vec 3 Int
In GHC.Tc.Gen.Bind.mkInferredPolyId we normalise for a very similar reason.

However this normalisation is less helpful when <expr> is just
an identifier, whose user-written type happens to contain type-function
applications.  E.g. (#20974)
    test :: F [Monad, A, B] m => m ()
where F is a type family.  If we say `:t test`, we'd prefer to see
the type family un-expanded.

We adopt the following ad-hoc solution: if the type inferred for <expr>
(before generalisation, namely res_ty) is a SigmaType (i.e. is not
fully instantiated) then do not normalise; otherwise normalise.
This is not ideal; for example, suppose  x :: F Int.  Then
  :t x
would be normalised because `F Int` is not a SigmaType.  But
anything here is ad-hoc, and it's a user-sought improvement.
-}

--------------------------
tcRnImportDecls :: HscEnv
                -> [LImportDecl GhcPs]
                -> IO (Messages TcRnMessage, Maybe GlobalRdrEnv)
-- Find the new chunk of GlobalRdrEnv created by this list of import
-- decls.  In contract tcRnImports *extends* the TcGblEnv.
tcRnImportDecls hsc_env import_decls
 =  runTcInteractive NoTcMPlugins hsc_env $
    do { (_, gbl_env) <- updGblEnv zap_rdr_env $
                         tcRnImports hsc_env $ map (,text "is directly imported") import_decls
       ; return (tcg_rdr_env gbl_env) }
  where
    zap_rdr_env gbl_env = gbl_env { tcg_rdr_env = emptyGlobalRdrEnv }


tcRnTypeSkolemising :: HscEnv
                    -> LHsType GhcPs
                    -> IO (Messages TcRnMessage, Maybe (Type, Kind))
-- tcRnTypeSkolemising skolemisese any free unification variables,
-- and normalises the type
tcRnTypeSkolemising env ty
  = do { skol_tv_ref <- liftIO (newIORef [])
       ; tcRnType env (SkolemiseFlexi skol_tv_ref) True ty }

-- tcRnType just finds the kind of a type
tcRnType :: HscEnv
         -> ZonkFlexi
         -> Bool        -- Normalise the returned type
         -> LHsType GhcPs
         -> IO (Messages TcRnMessage, Maybe (Type, Kind))
tcRnType hsc_env flexi normalise rdr_type
  = runTcInteractive StartAndStopTcMPlugins hsc_env $
    setXOptM LangExt.PolyKinds $   -- See Note [Kind-generalise in tcRnType]
    do { (HsWC { hswc_ext = wcs, hswc_body = rn_sig_type@(L _ (HsSig{sig_bndrs = outer_bndrs, sig_body = body })) }, _fvs)
                 -- we are using 'rnHsSigWcType' to bind the unbound type variables
                 -- and in combination with 'tcOuterTKBndrs' we are able to
                 -- implicitly quantify them as if the user wrote 'forall' by
                 -- hand (see #19217). This allows kind check to work in presence
                 -- of free type variables :
                 -- ghci> :k [a]
                 -- [a] :: *
               <- rnHsSigWcType GHCiCtx (mkHsWildCardBndrs $ noLocA (mkHsImplicitSigType rdr_type))
                  -- The type can have wild cards, but no implicit
                  -- generalisation; e.g.   :kind (T _)
       ; failIfErrsM

        -- We follow Note [Recipe for checking a signature] in GHC.Tc.Gen.HsType here

        -- Now kind-check the type
        -- It can have any rank or kind
        -- First bring into scope any wildcards
       ; traceTc "tcRnType" (vcat [ppr wcs, ppr rn_sig_type])
       ; si <- mkSkolemInfo $ SigTypeSkol (GhciCtxt True)
       ; ((_, (ty, kind)), wanted)
               <- captureTopConstraints $
                  pushTcLevelM_         $
                  bindNamedWildCardBinders wcs $ \ wcs' ->
                  do { mapM_ emitNamedTypeHole wcs'
                     ; tcOuterTKBndrs si outer_bndrs $ tcInferLHsTypeUnsaturated body }
       -- Since all the wanteds are equalities, the returned bindings will be empty
       ; empty_binds <- simplifyTop wanted
       ; massertPpr (isEmptyBag empty_binds) (ppr empty_binds)

       -- Do kind generalisation; see Note [Kind-generalise in tcRnType]
       ; kvs <- kindGeneralizeAll unkSkol kind

       ; ty  <- initZonkEnv flexi $ zonkTcTypeToTypeX ty

       -- Do validity checking on type
       ; checkValidType (GhciCtxt True) ty

       -- Optionally (:k vs :k!) normalise the type. Does two things:
       --   normaliseType: expand type-family applications
       --   expandTypeSynonyms: expand type synonyms (#18828)
       ; fam_envs <- tcGetFamInstEnvs
       ; let ty' | normalise = expandTypeSynonyms $ reductionReducedType $
                               normaliseType fam_envs Nominal ty
                 | otherwise = ty

       ; traceTc "tcRnExpr" (debugPprType ty $$ debugPprType ty')
       ; return (ty', mkInfForAllTys [(matchableDataConTy,kv) | kv <- kvs] (typeKind ty')) }


{- Note [TcRnExprMode]
~~~~~~~~~~~~~~~~~~~~~~
How should we infer a type when a user asks for the type of an expression e
at the GHCi prompt? We offer 2 different possibilities, described below. Each
considers this example, with -fprint-explicit-foralls enabled.  See also
https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0179-printing-foralls.rst

:type / TM_Inst

  In this mode, we report the type obtained by instantiating only the
  /inferred/ quantifiers of e's type, solving constraints, and
  re-generalising, as discussed in #11376.

  > :type reverse
  reverse :: forall a. [a] -> [a]

  -- foo :: forall a f b. (Show a, Num b, Foldable f) => a -> f b -> String
  > :type foo @Int
  forall f b. (Show Int, Num b, Foldable f) => Int -> f b -> String

  Note that Show Int is still reported, because the solver never got a chance
  to see it.

:type +d / TM_Default

  This mode is for the benefit of users who wish to see instantiations
  of generalized types, and in particular to instantiate Foldable and
  Traversable.  In this mode, all type variables (inferred or
  specified) are instantiated.  Because GHCi uses
  -XExtendedDefaultRules, this means that Foldable and Traversable are
  defaulted.

  > :type +d reverse
  reverse :: forall {a}. [a] -> [a]

  -- foo :: forall a f b. (Show a, Num b, Foldable f) => a -> f b -> String
  > :type +d foo @Int
  Int -> [Integer] -> String

  Note that this mode can sometimes lead to a type error, if a type variable is
  used with a defaultable class but cannot actually be defaulted:

  bar :: (Num a, Monoid a) => a -> a
  > :type +d bar
  ** error **

  The error arises because GHC tries to default a but cannot find a concrete
  type in the defaulting list that is both Num and Monoid. (If this list is
  modified to include an element that is both Num and Monoid, the defaulting
  would succeed, of course.)

  Note that the variables and constraints are reordered here, because this
  is possible during regeneralization. Also note that the variables are
  reported as Inferred instead of Specified.

Note [Kind-generalise in tcRnType]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We switch on PolyKinds when kind-checking a user type, so that we will
kind-generalise the type, even when PolyKinds is not otherwise on.
This gives the right default behaviour at the GHCi prompt, where if
you say ":k T", and T has a polymorphic kind, you'd like to see that
polymorphism. Of course.  If T isn't kind-polymorphic you won't get
anything unexpected, but the apparent *loss* of polymorphism, for
types that you know are polymorphic, is quite surprising.  See Trac
#7688 for a discussion.

Note that the goal is to generalise the *kind of the type*, not
the type itself! Example:
  ghci> data SameKind :: k -> k -> Type
  ghci> :k SameKind _

We want to get `k -> Type`, not `Any -> Type`, which is what we would
get without kind-generalisation. Note that `:k SameKind` is OK, as
GHC will not instantiate SameKind here, and so we see its full kind
of `forall k. k -> k -> Type`.

************************************************************************
*                                                                      *
                 tcRnDeclsi
*                                                                      *
************************************************************************

tcRnDeclsi exists to allow class, data, and other declarations in GHCi.
-}

tcRnDeclsi :: HscEnv
           -> [LHsDecl GhcPs]
           -> IO (Messages TcRnMessage, Maybe TcGblEnv)
tcRnDeclsi hsc_env local_decls
  -- Keep 'TcM' plugins running, so that the desugarer can invoke them
  -- without having to re-initialise them.
  --
  -- See Note [Stop TcM plugins after desugaring] in GHC.Driver.Main.
  = runTcInteractive StartAndKeepRunningTcMPlugins hsc_env $ do
    checkLogicalModuleSource hsc_env HsSrcFile False local_decls
    tcRnSrcDecls Nothing False Nothing local_decls

externaliseAndTidyId :: Module -> Id -> TcM Id
externaliseAndTidyId this_mod id
  = do { name' <- externaliseName this_mod (idName id)
       ; return $ globaliseId id
                     `setIdName` name'
                     `setIdType` tidyTopType (idType id) }


{-
************************************************************************
*                                                                      *
        More GHCi stuff, to do with browsing and getting info
*                                                                      *
************************************************************************
-}

-- | ASSUMES that the module is either in the 'HomePackageTable' or is
-- a package module with an interface on disk.  If neither of these is
-- true, then the result will be an error indicating the interface
-- could not be found.
getModuleInterface :: HscEnv -> Module -> IO (Messages TcRnMessage, Maybe ModIface)
getModuleInterface hsc_env mod
  = runTcInteractive NoTcMPlugins hsc_env $
    loadModuleInterface (text "getModuleInterface") mod

tcRnLookupRdrName :: HscEnv -> LocatedN RdrName
                  -> IO (Messages TcRnMessage, Maybe [Name])
-- ^ Find all the Names that this RdrName could mean, in GHCi
tcRnLookupRdrName hsc_env (L loc rdr_name)
  = runTcInteractive NoTcMPlugins hsc_env $
    setSrcSpanA loc $
    do {   -- If the identifier is a constructor (begins with an
           -- upper-case letter), then we need to consider both
           -- constructor and type class identifiers.
         let rdr_names = dataTcOccs rdr_name
       ; names_s <- mapM lookupInfoOccRn rdr_names
       ; let names = concat names_s
       ; when (null names) (addErrTc $ TcRnNotInScope NotInScope rdr_name)
       ; return names }

tcRnLookupName :: HscEnv -> Name -> IO (Messages TcRnMessage, Maybe TyThing)
tcRnLookupName hsc_env name
  = runTcInteractive NoTcMPlugins hsc_env $
    tcRnLookupName' name

-- To look up a name we have to look in the local environment (tcl_lcl)
-- as well as the global environment, which is what tcLookup does.
-- But we also want a TyThing, so we have to convert:

tcRnLookupName' :: Name -> TcRn TyThing
tcRnLookupName' name = do
   tcthing <- tcLookup name
   case tcthing of
     AGlobal thing    -> return thing
     ATcId{tct_id=id} -> return (AnId id)
     _ -> panic "tcRnLookupName'"

tcRnGetInfo :: HscEnv
            -> Name
            -> IO ( Messages TcRnMessage
                  , Maybe (TyThing, Fixity, [ClsInst], [FamInst], SDoc))

-- Used to implement :info in GHCi
--
-- Look up a RdrName and return all the TyThings it might be
-- A capitalised RdrName is given to us in the DataName namespace,
-- but we want to treat it as *both* a data constructor
--  *and* as a type or class constructor;
-- hence the call to dataTcOccs, and we return up to two results
tcRnGetInfo hsc_env name
  = runTcInteractive NoTcMPlugins hsc_env $
    do { loadUnqualIfaces hsc_env (hsc_IC hsc_env)
           -- Load the interface for all unqualified types and classes
           -- That way we will find all the instance declarations
           -- (Packages have not orphan modules, and we assume that
           --  in the home package all relevant modules are loaded.)

       ; thing  <- tcRnLookupName' name
       ; fixity <- lookupFixityRn name
       ; (cls_insts, fam_insts) <- lookupInsts thing
       ; let info = lookupKnownNameInfo name
       ; return (thing, fixity, cls_insts, fam_insts, info) }


-- Lookup all class and family instances for a type constructor.
--
-- This function filters all instances in the type environment, so there
-- is a lot of duplicated work if it is called many times in the same
-- type environment. If this becomes a problem, the NameEnv computed
-- in GHC.getNameToInstancesIndex could be cached in TcM and both functions
-- could be changed to consult that index.
lookupInsts :: TyThing -> TcM ([ClsInst],[FamInst])
lookupInsts (ATyCon tc)
  = do  { InstEnvs { ie_global = pkg_ie, ie_local = home_ie, ie_visible = vis_mods } <- tcGetInstEnvs
        ; (pkg_fie, home_fie) <- tcGetFamInstEnvs
                -- Load all instances for all classes that are
                -- in the type environment (which are all the ones
                -- we've seen in any interface file so far)

          -- Return only the instances relevant to the given thing, i.e.
          -- the instances whose head contains the thing's name.
        ; let cls_insts =
                 [ ispec        -- Search all
                 | ispec <- instEnvElts home_ie ++ instEnvElts pkg_ie
                 , instIsVisible vis_mods ispec
                 , tc_name `elemNameSet` orphNamesOfClsInst ispec ]
        ; let fam_insts =
                 [ fispec
                 | fispec <- famInstEnvElts home_fie ++ famInstEnvElts pkg_fie
                 , tc_name `elemNameSet` orphNamesOfFamInst fispec ]
        ; return (cls_insts, fam_insts) }
  where
    tc_name     = tyConName tc

lookupInsts _ = return ([],[])

loadUnqualIfaces :: HscEnv -> InteractiveContext -> TcM ()
-- Load the interface for everything that is in scope unqualified
-- This is so that we can accurately report the instances for
-- something
loadUnqualIfaces hsc_env ictxt
  = initIfaceTcRn $
    mapM_ (loadSysInterface doc) (moduleSetElts (mkModuleSet unqual_mods))
  where
    home_unit = hsc_home_unit hsc_env

    unqual_mods = [ nameModule name
                  | gre <- globalRdrEnvElts (icReaderEnv ictxt)
                  , let name = greName gre
                  , nameIsFromExternalPackage home_unit name
                  , isTcOcc (nameOccName name)   -- Types and classes only
                  , unQualOK gre ]               -- In scope unqualified
    doc = text "Need interface for module whose export(s) are in scope unqualified"



{-
************************************************************************
*                                                                      *
                Debugging output
      This is what happens when you do -ddump-types
*                                                                      *
************************************************************************
-}

-- | Dump, with a banner, if -ddump-rn
rnDump :: (Outputable a, Data a) => a -> TcRn ()
rnDump rn = dumpOptTcRn Opt_D_dump_rn "Renamer" FormatHaskell (ppr rn)

tcDump :: TcGblEnv -> TcRn ()
tcDump env
 = do { unit_state <- hsc_units <$> getTopEnv ;
        logger <- getLogger ;

        -- Dump short output if -ddump-types or -ddump-tc
        when (logHasDumpFlag logger Opt_D_dump_types || logHasDumpFlag logger Opt_D_dump_tc)
          (dumpTcRn True Opt_D_dump_types
            "" FormatText (pprWithUnitState unit_state short_dump)) ;

        -- Dump bindings if -ddump-tc
        dumpOptTcRn Opt_D_dump_tc "Typechecker" FormatHaskell full_dump;

        -- Dump bindings as an hsSyn AST if -ddump-tc-ast
        dumpOptTcRn Opt_D_dump_tc_ast "Typechecker AST" FormatHaskell ast_dump
   }
  where
    short_dump = pprTcGblEnv env
    full_dump  = pprLHsBinds (tcg_binds env)
        -- NB: foreign x-d's have undefined's in their types;
        --     hence can't show the tc_fords
    ast_dump = showAstData NoBlankSrcSpan NoBlankEpAnnotations (tcg_binds env)

-- It's unpleasant having both pprModGuts and pprModDetails here
pprTcGblEnv :: TcGblEnv -> SDoc
pprTcGblEnv (TcGblEnv { tcg_type_env  = type_env,
                        tcg_insts     = insts,
                        tcg_fam_insts = fam_insts,
                        tcg_rules     = rules,
                        tcg_imports   = imports })
  = getPprDebug $ \debug ->
    vcat [ ppr_types debug type_env
         , ppr_tycons debug fam_insts type_env
         , ppr_datacons debug type_env
         , ppr_patsyns type_env
         , ppr_insts insts
         , ppr_fam_insts fam_insts
         , ppr_rules rules
         , text "Dependent modules:" <+>
                (ppr . sort . installedModuleEnvElts $ imp_direct_dep_mods imports)
         , text "Dependent packages:" <+>
                ppr (S.toList $ imp_dep_direct_pkgs imports)]
                -- The use of sort is just to reduce unnecessary
                -- wobbling in testsuite output

ppr_rules :: [LRuleDecl GhcTc] -> SDoc
ppr_rules rules
  = ppUnless (null rules) $
    hang (text "RULES")
       2 (vcat (map ppr rules))

ppr_types :: Bool -> TypeEnv -> SDoc
ppr_types debug type_env
  = ppr_things "TYPE SIGNATURES" ppr_sig
             (sortBy (comparing getOccName) ids)
  where
    ids = [id | id <- typeEnvIds type_env, want_sig id]
    want_sig id
      | debug     = True
      | otherwise = hasTopUserName id
                    && case idDetails id of
                         VanillaId              -> True
                         WithheldBodyId         -> True
                         UninterpTableId {}     -> True
                         SourceTableId {}       -> True
                         WorkerLikeId {}        -> True
                         RecSelId {}            -> True
                         ClassOpId {}           -> True
                         FCallId {}             -> True
                         _                      -> False
             -- Data cons (workers and wrappers), pattern synonyms,
             -- etc are suppressed (unless -dppr-debug),
             -- because they appear elsewhere

    ppr_sig id = hang (pprPrefixOcc id <+> dcolon) 2 (ppr (tidyTopType (idType id)))

ppr_tycons :: Bool -> [FamInst] -> TypeEnv -> SDoc
ppr_tycons debug fam_insts type_env
  = vcat [ ppr_things "TYPE CONSTRUCTORS" ppr_tc tycons
         , ppr_things "COERCION AXIOMS" ppr_ax
                      (typeEnvCoAxioms type_env) ]
  where
    fi_tycons = famInstsRepTyCons fam_insts

    tycons = sortBy (comparing getOccName) $
             [tycon | tycon <- typeEnvTyCons type_env
                    , want_tycon tycon]
             -- Sort by OccName to reduce unnecessary changes
    want_tycon tycon | debug      = True
                     | otherwise  = isExternalName (tyConName tycon) &&
                                    not (tycon `elem` fi_tycons)
    ppr_tc tc
       = vcat [ hang (ppr (tyConFlavour tc) <+> pprPrefixOcc (tyConName tc)
                      <> braces (ppr (tyConArity tc)) <+> dcolon)
                   2 (ppr (tidyTopType (tyConKind tc)))
              , nest 2 $
                ppWhen show_roles $
                text "roles" <+> (sep (map ppr roles)) ]
       where
         show_roles = debug || not (all (== boring_role) roles)
         roles = tyConRoles tc
         boring_role | isClassTyCon tc = Nominal
                     | otherwise       = Representational
            -- Matches the choice in GHC.Iface.Syntax, calls to pprRoles

    ppr_ax ax = ppr (coAxiomToIfaceDecl ax)
      -- We go via IfaceDecl rather than using pprCoAxiom
      -- This way we get the full axiom (both LHS and RHS) with
      -- wildcard binders tidied to _1, _2, etc.

ppr_datacons :: Bool -> TypeEnv -> SDoc
ppr_datacons debug type_env
  = ppr_things "DATA CONSTRUCTORS" ppr_dc wanted_dcs
      -- The filter gets rid of class data constructors
  where
    ppr_dc dc = ppr dc <+> dcolon <+> ppr (dataConWrapperType dc)
    all_dcs    = typeEnvDataCons type_env
    wanted_dcs | debug     = all_dcs
               | otherwise = filterOut is_cls_dc all_dcs
    is_cls_dc dc = isClassTyCon (dataConTyCon dc)

ppr_patsyns :: TypeEnv -> SDoc
ppr_patsyns type_env
  = ppr_things "PATTERN SYNONYMS" ppr_ps
               (typeEnvPatSyns type_env)
  where
    ppr_ps ps = pprPrefixOcc ps <+> dcolon <+> pprPatSynType ps

ppr_insts :: [ClsInst] -> SDoc
ppr_insts ispecs
  = ppr_things "CLASS INSTANCES" pprInstance ispecs

ppr_fam_insts :: [FamInst] -> SDoc
ppr_fam_insts fam_insts
  = ppr_things "FAMILY INSTANCES" pprFamInst fam_insts

ppr_things :: String -> (a -> SDoc) -> [a] -> SDoc
ppr_things herald ppr_one things
  | null things = empty
  | otherwise   = text herald $$ nest 2 (vcat (map ppr_one things))

hasTopUserName :: NamedThing x => x -> Bool
-- A top-level thing whose name is not "derived"
-- Thus excluding things like $tcX, from Typeable boilerplate
-- and C:Coll from class-dictionary data constructors
hasTopUserName x
  = isExternalName name && not (isDerivedOccName (nameOccName name))
  where
    name = getName x

{-
********************************************************************************

                         Running plugins

********************************************************************************
-}

runRenamerPlugin :: TcGblEnv
                 -> HsGroup GhcRn
                 -> TcM (TcGblEnv, HsGroup GhcRn)
runRenamerPlugin gbl_env hs_group = do
    hsc_env <- getTopEnv
    withPlugins (hsc_plugins hsc_env)
      (\p opts (e, g) -> ( mark_plugin_unsafe (hsc_dflags hsc_env)
                            >> renamedResultAction p opts e g))
      (gbl_env, hs_group)


-- XXX: should this really be a Maybe X?  Check under which circumstances this
-- can become a Nothing and decide whether this should instead throw an
-- exception/signal an error.
type RenamedStuff =
        (Maybe (HsGroup GhcRn, [LImportDecl GhcRn], Maybe [(LIE GhcRn, Avails)],
                Maybe (LHsDoc GhcRn), Maybe (XRec GhcRn HsModuleName)))

-- | Extract the renamed information from TcGblEnv.
getRenamedStuff :: TcGblEnv -> RenamedStuff
getRenamedStuff tc_result
  = fmap (\decls -> ( decls, tcg_rn_imports tc_result
                    , tcg_rn_exports tc_result, doc_hdr, name_hdr ))
         (tcg_rn_decls tc_result)
  where (doc_hdr, name_hdr) = tcg_hdr_info tc_result

-- | Verify every zonked call to @closeCo@ / @closeCo#@ in the module:
-- the target family @c :: ExtSize %U -> Type@ must reduce to a concrete,
-- non-trusted @CoinductiveData@ application whose @ExtSize@ parameter occurs
-- directly in a contravariant or irrelevant slot.
checkCloseCoUses :: TcGblEnv -> TcM ()
checkCloseCoUses tcg_env
  | tcg_mod tcg_env == gHC_INTERNAL_SIZE = return ()
  | otherwise = do
      has_close_co <- readTcRef (tcg_has_close_co tcg_env)
      when has_close_co $ do
        let uses = collectCloseCoUses (tcg_binds tcg_env)
        unless (null uses) $ do
          fam_envs <- tcGetFamInstEnvs
          forM_ uses $ \(sp, mb_c_ty) -> case mb_c_ty of
            Nothing ->
              addErrAt sp (TcRnInvalidCloseCo Nothing (CloseCoNotCoinductiveApp extSizeTy))
            Just c_ty ->
              case checkCloseCoTarget (Just fam_envs) c_ty of
                Right ()         -> pure ()
                Left fail_reason -> addErrAt sp (TcRnInvalidCloseCo (Just c_ty) fail_reason)
  where
    collectCloseCoUses :: Data a => a -> [(SrcSpan, Maybe Type)]
    collectCloseCoUses x
      | Just (_ :: Type)          <- cast x = []
      | Just (_ :: Coercion)      <- cast x = []
      | Just (_ :: Name)          <- cast x = []
      | Just (_ :: Id)            <- cast x = []
      | Just (_ :: SrcSpan)       <- cast x = []
      | Just (_ :: SrcSpanAnnA)   <- cast x = []
      | Just (_ :: SrcSpanAnnN)   <- cast x = []
      | Just (_ :: EpAnnComments) <- cast x = []
      | Just (_ :: TcEvBinds)     <- cast x = []
      | Just (_ :: FastString)    <- cast x = []
      | Just (_ :: HsWrapper)     <- cast x = []
      | Just (L sp expr :: LHsExpr GhcTc) <- cast x =
          case peelCloseCo (locA sp) [] expr of
            Just res -> [res]
            Nothing  -> concat (gmapQ collectCloseCoUses expr)
      | Just (expr :: HsExpr GhcTc) <- cast x =
          case peelCloseCo noSrcSpan [] expr of
            Just res -> [res]
            Nothing  -> concat (gmapQ collectCloseCoUses expr)
      | otherwise = concat (gmapQ collectCloseCoUses x)

    peelCloseCo :: SrcSpan -> [Type] -> HsExpr GhcTc -> Maybe (SrcSpan, Maybe Type)
    peelCloseCo sp acc (XExpr (WrapExpr w inner)) =
      peelCloseCo sp (wpTyApps w ++ acc) inner
    peelCloseCo sp acc (HsAppType ty (L inner_sp inner) _) =
      let sp' = if isGoodSrcSpan sp then sp else locA inner_sp
      in peelCloseCo sp' (ty : acc) inner
    peelCloseCo sp acc (HsPar _ (L inner_sp inner)) =
      let sp' = if isGoodSrcSpan sp then sp else locA inner_sp
      in peelCloseCo sp' acc inner
    peelCloseCo sp acc (HsPragE _ _ (L inner_sp inner)) =
      let sp' = if isGoodSrcSpan sp then sp else locA inner_sp
      in peelCloseCo sp' acc inner
    peelCloseCo sp acc (XExpr (ExpandedThingTc (HSE _ (L inner_sp inner)))) =
      let sp' = if isGoodSrcSpan sp then sp else locA inner_sp
      in peelCloseCo sp' acc inner
    peelCloseCo sp acc (HsVar _ (L vloc v))
      | isCloseCoId v =
          let sp' = if isGoodSrcSpan sp then sp else locA vloc
          in Just (sp', listToMaybe acc)
    peelCloseCo _ _ _ = Nothing

    wpTyApps :: HsWrapper -> [Type]
    wpTyApps WpHole            = []
    wpTyApps (WpTyApp ty)      = [ty]
    wpTyApps (WpSubType w)     = wpTyApps w
    wpTyApps (WpCompose w1 w2) = wpTyApps w2 ++ wpTyApps w1
    wpTyApps _                 = []

runTypecheckerPlugin :: ModSummary -> TcGblEnv -> TcM TcGblEnv
runTypecheckerPlugin sum gbl_env = do
    hsc_env <- getTopEnv
    withPlugins (hsc_plugins hsc_env)
      (\p opts env -> mark_plugin_unsafe (hsc_dflags hsc_env)
                        >> typeCheckResultAction p opts sum env)
      gbl_env

mark_plugin_unsafe :: DynFlags -> TcM ()
mark_plugin_unsafe dflags = unless (gopt Opt_PluginTrustworthy dflags) $
  recordUnsafeInfer pluginUnsafe
  where
    !diag_opts = initDiagOpts dflags
    pluginUnsafe =
      singleMessage $
      mkPlainMsgEnvelope diag_opts noSrcSpan TcRnUnsafeDueToPlugin


-- Note [Typechecking default declarations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Typechecking default declarations requires careful placement:
--
-- 1. We must check them after types (tcTyAndClassDecls) because they can refer
-- to them. E.g.
--
--    data T = MkT ...
--    default(Int, T, Integer)
--
--    -- or even (tested by T11974b and T2245)
--    default(Int, T, Integer)
--    data T = MkT ...
--
-- 2. We must check them before typechecking deriving clauses (tcInstDeclsDeriv)
-- otherwise we may lookup default default types (Integer, Double) while checking
-- deriving clauses, ignoring the default declaration.
--
-- Before this careful placement (#24566), compiling the following example
-- (T24566) with "-ddump-if-trace -ddump-tc-trace" showed a call to
-- `applyDefaultingRules` with default types set to "(Integer,Double)":
--
--     module M where
--
--     import GHC.Classes
--     default ()
--
--     data Foo a = Nothing | Just a
--       deriving (Eq, Ord)
--
-- This was an issue while building modules like M in the ghc-internal package
-- because they would spuriously fail to build if the module defining Integer
-- (ghc-bignum:GHC.Num.Integer) wasn't compiled yet and its interface not to be
-- found. The implicit dependency between M and GHC.Num.Integer isn't known to
-- the build system.
-- In addition, trying to explicitly avoid the implicit dependency with `default
-- ()` didn't work, except if *standalone* deriving was used, which was an
-- inconsistent behavior.
