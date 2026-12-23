{-# LANGUAGE PatternSynonyms            #-}
{-
(c) The University of Glasgow 2006-2012
(c) The GRASP Project, Glasgow University, 1992-2002

-}

-- | Various types used during typechecking.
--
-- Please see "GHC.Tc.Utils.Monad" as well for operations on these types. You probably
-- want to import it, instead of this module.
--
-- All the monads exported here are built on top of the same IOEnv monad. The
-- monad functions like a Reader monad in the way it passes the environment
-- around. This is done to allow the environment to be manipulated in a stack
-- like fashion when entering expressions... etc.
--
-- For state that is global and should be returned at the end (e.g not part
-- of the stack mechanism), you should use a TcRef (= IORef) to store them.
module GHC.Tc.Types(
        TcRnIf, TcRn, TcM, RnM, IfM, IfL, IfG, -- The monad is opaque outside this module
        TcRef,

        -- The environment types
        Env(..),
        TcGblEnv(..), SourceRuleUses(..), emptySourceRuleUses, plusSourceRuleUses, plusRuleTypes,
        SourceCheckState(..), emptySourceCheckState,
        SynthTypeState(..), emptySynthTypeState,
        TcLclEnv(..), modifyLclCtxt, TcLclCtxt(..),
        OpeningKey, OpenedPkg(..), AppUnpackEnv(..), AppUnpackState(..),
        setLclEnvTcLevel, getLclEnvTcLevel,
        setLclEnvLoc, getLclEnvLoc, lclEnvInGeneratedCode,
        IfGblEnv(..), IfLclEnv(..),
        tcVisibleOrphanMods,
        RewriteEnv(..), RewriteCoercionPolicy(..), TypeEvalEvents(..),
        noTypeEvalEvents, re_zap_coercions, re_type_eval_plugins,
        re_closed_eval_ref, disableZapAndTypeEval,

        -- Frontend types (shouldn't really be here)
        FrontendResult(..),

        -- Renamer types
        HsCtxt,
        LocalSignatureKinds,
        ImportAvails(..), emptyImportAvails, plusImportAvails,
        ImportUserSpec(..),
        ImpUserList(..), isDependOnlyImport,
        mkModDeps,

        -- Typechecker types
        CoinductiveOrigin(..), isCodataDecl,
        TcTypeEnv, TcBinderStack, TcBinder(..),
        TcTyThing(..), tcTyThingTyCon_maybe,
        PromotionErr(..),
        IdBindingInfo(..), ClosedTypeId,
        SelfBootInfo(..), bootExports,
        tcTyThingCategory, pprTcTyThingCategory,
        peCategory, pprPECategory,
        CompleteMatch, CompleteMatches,

        -- Template Haskell
        ThLevel(..), SpliceType(..), SpliceOrBracket(..), PendingStuff(..),
        topLevel, topAnnLevel, topSpliceLevel,
        ThLevelIndex,
        topLevelIndex,
        spliceLevelIndex,
        quoteLevelIndex,

        thLevelIndex,

        ForeignSrcLang(..), THDocs, DocLoc(..),
        ThBindEnv,

        -- Arrows
        ArrowCtxt(..),

        -- TcSigInfo
        TcSigFun,
        LexicalGivens(..), emptyLexicalGivens,
        TcSigInfo(..), TcIdSig(..),
        TcCompleteSig(..), TcPartialSig(..), TcPatSynSig(..), TcPatSynLateItem(..),
        TcIdSigInst(..), TcPendingTypeCall(..),
        isPartialSig, hasCompleteSig, tcSigInfoName, tcIdSigLoc,
        completeSigPolyId_maybe,

        -- Misc other types
        TcId,
        NameShape(..),
        removeBindingShadowing,
        getPlatform,

        -- 'TcM' plugins
        TcMPluginsState(..), RunningTcMPlugins(..), emptyRunningTcMPlugins,
        TcMPluginsRun(..), emptyTcMPluginsRun,
        TcMPluginsPostTc(..), emptyTcMPluginsPostTc,
        TcMPluginsShutdown(..), emptyTcMPluginsShutdown,

        runningTcMPlugins,
        tcMPluginsRunActions,
        tcMPluginsPostTcActions,
        tcMPluginsShutdownActions,

        -- Constraint solver plugins
        TcPlugin(..),
        TcPluginSolveResult(TcPluginContradiction, TcPluginOk, ..),
        TcPluginRewriteResult(..),
        TcPluginSolver, TcPluginRewriter,
        TcPluginM(runTcPluginM), unsafeTcPluginTcM,

        -- Defaulting plugin
        DefaultingPlugin(..), DefaultingProposal(..),
        FillDefaulting,

        -- Open type-evaluation plugins
        TypeEvalPlugin(..), TypeEvalCtx(..), TypeEvalResult(..),
        TypeEvalStep,

        -- Totality-checking plugins
        TotalityCheckPlugin(..), TotalityCheckCtx(..),
        TotalityBinding(..), TotalityPluginResult(..),

        -- Role annotations
        RoleAnnotEnv, emptyRoleAnnotEnv, mkRoleAnnotEnv,
        lookupRoleAnnot, getRoleAnnots,

        -- Linting
        lintGblEnv,

        -- Diagnostics
        TcRnMessage
  ) where

import GHC.Prelude
import GHC.Platform

import GHC.Driver.Env
import GHC.Driver.Env.KnotVars
import GHC.Driver.Config.Core.Lint
import GHC.Driver.DynFlags
import {-# SOURCE #-} GHC.Driver.Hooks

import GHC.Linker.Types

import GHC.Hs
import Language.Haskell.Syntax.Module.Name (HsModuleName)

import GHC.Tc.Utils.TcType
import GHC.Tc.Types.Constraint
import GHC.Tc.Types.CtLoc( CtLoc )
import GHC.Tc.Types.Evidence
import GHC.Tc.Types.TH
import GHC.Tc.Types.TcRef
import GHC.Tc.Types.LclEnv
import GHC.Tc.Types.BasicTypes
import GHC.Tc.Types.ErrCtxt
import {-# SOURCE #-} GHC.Tc.Errors.Hole.Plugin ( HoleFitPlugin )
import GHC.Tc.Errors.Types

import GHC.Core.Reduction ( Reduction(..) )
import GHC.Core.Coercion (LiftingContext)
import GHC.Core.Coercion.Axiom (CoAxiomRule)
import GHC.Core (CoreExpr)
import GHC.Core.Map.Expr (CoreMap)
import GHC.Core.Type
import GHC.Core.TyCo.Rep ( Coercion, UnivCoDeps )
import GHC.Core.TyCon  ( TyCon )
import GHC.Core.PatSyn ( PatSyn )
import GHC.Core.Lint   ( lintAxioms )
import GHC.Core.InstEnv
import GHC.Core.FamInstEnv
import GHC.Core.Predicate
import GHC.Core.Rules ( RuleEnv )
import GHC.Iface.Syntax ( IfaceIdDetails, IfaceInfoItem, IfaceTypeEvalBodies )

import GHC.Types.DefaultEnv ( DefaultEnv )
import GHC.Types.Fixity.Env
import GHC.Types.Annotations
import GHC.Types.CompleteMatch
import GHC.Types.Name.Reader
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Set
import GHC.Types.Avail
import GHC.Types.Var
import GHC.Types.Var.Env (VarEnv, emptyVarEnv)
import GHC.Types.Var.Set (VarSet)
import GHC.Types.Totality (ReasonKind, TotalityInfo, TotalityVerdict)
import GHC.Types.TypeEnv
import GHC.Types.SourceFile
import GHC.Types.SrcLoc
import GHC.Types.Unique.FM
import GHC.Types.Basic
import GHC.Types.CostCentre.State

import GHC.Data.IOEnv
import GHC.Data.Bag
import GHC.Data.List.SetOps

import GHC.Unit
import GHC.Unit.Module.Warnings
import GHC.Unit.Module.Deps
import GHC.Tc.Reuse.State ( ReuseState )
import GHC.Unit.Module.ModDetails
import GHC.Unit.Module.ModIface ( ModIface )

import GHC.Utils.Error
import GHC.Utils.Misc ( HasDebugCallStack )
import GHC.Utils.Outputable
import GHC.Utils.Fingerprint
import GHC.Utils.Panic
import GHC.Utils.Logger

import GHC.Builtin ( isUnboundName )

import GHCi.Message
import GHCi.RemoteTypes

import Data.Set      ( Set )
import qualified Data.Set as S
import qualified Data.Map as M
import Data.Dynamic  ( Dynamic )
import Data.Map ( Map )
import Data.Typeable ( TypeRep )
import Data.Maybe    ( mapMaybe )


-- | The import specification as written by the user, including
-- the list of explicitly imported names. Used in 'ModIface' to
-- allow GHCi to reconstruct the top level environment on demand.
--
-- This is distinct from 'ImportSpec' because we don't want to store
-- the list of explicitly imported names along with each 'GRE'
--
-- We don't want to store the entire GlobalRdrEnv for modules that
-- are imported without explicit export lists, as these may grow
-- to be very large. However, GlobalRdrEnvs which are the result
-- of explicit import lists are typically quite small.
--
-- Why do we not store something like (Maybe (ImportListInterpretation, [IE GhcPs]) in such a case?
-- Because we don't want to store source syntax including annotations in
-- interface files.
data ImportUserSpec
  = ImpUserSpec { ius_decl :: !ImpDeclSpec
                , ius_imports :: !ImpUserList
                }

data ImpUserList
  = ImpUserAll -- ^ no user import list
  | ImpUserExplicit
      { iul_avails :: ![AvailInfo]
      , iul_non_explicit_parents :: !NameSet
        -- ^ The @T@s in import list items of the form @T(..)@
      }
  | ImpUserEverythingBut !NameSet
  | ImpUserDependOnly
    -- ^ The import binds nothing at all, but the importer nevertheless depends
    -- on the whole export list of the imported module.
    --
    -- Used only for the implicit import of 'GHC.Essentials'.
    -- See Note [Finding GHC.Essentials] in GHC.Builtin.

-- | Is this import only a recorded dependency ('ImpUserDependOnly'), rather
-- than something the module imports in the ordinary sense?
isDependOnlyImport :: ImpUserList -> Bool
isDependOnlyImport = \case
  ImpUserDependOnly       -> True
  ImpUserAll              -> False
  ImpUserExplicit {}      -> False
  ImpUserEverythingBut {} -> False

-- | A 'NameShape' is a substitution on 'Name's that can be used
-- to refine the identities of a hole while we are renaming interfaces
-- (see "GHC.Iface.Rename").  Specifically, a 'NameShape' for
-- 'ns_module_name' @A@, defines a mapping from @{A.T}@
-- (for some 'OccName' @T@) to some arbitrary other 'Name'.
--
-- The most intriguing thing about a 'NameShape', however, is
-- how it's constructed.  A 'NameShape' is *implied* by the
-- exported 'AvailInfo's of the implementor of an interface:
-- if an implementor of signature @\<H>@ exports @M.T@, you implicitly
-- define a substitution from @{H.T}@ to @M.T@.  So a 'NameShape'
-- is computed from the list of 'AvailInfo's that are exported
-- by the implementation of a module, or successively merged
-- together by the export lists of signatures which are joining
-- together.
--
-- It's not the most obvious way to go about doing this, but it
-- does seem to work!
--
-- NB: Can't boot this and put it in NameShape because then we
-- start pulling in too many DynFlags things.
data NameShape = NameShape {
        ns_mod_name :: ModuleName,
        ns_exports :: [AvailInfo],
        ns_map :: OccEnv Name
    }


{-
************************************************************************
*                                                                      *
               Standard monad definition for TcRn
    All the combinators for the monad can be found in GHC.Tc.Utils.Monad
*                                                                      *
************************************************************************

The monad itself has to be defined here, because it is mentioned by ErrCtxt
-}

type TcRnIf a b = IOEnv (Env a b)
type TcRn       = TcRnIf TcGblEnv TcLclEnv    -- Type inference
type IfM lcl    = TcRnIf IfGblEnv lcl         -- Iface stuff
type IfG        = IfM ()                      --    Top level
type IfL        = IfM IfLclEnv                --    Nested

-- TcRn is the type-checking and renaming monad: the main monad that
-- most type-checking takes place in.  The global environment is
-- 'TcGblEnv', which tracks all of the top-level type-checking
-- information we've accumulated while checking a module, while the
-- local environment is 'TcLclEnv', which tracks local information as
-- we move inside expressions.

-- | Historical "renaming monad" (now it's just 'TcRn').
type RnM  = TcRn

-- | Erased binders and their optional written kinds in enclosing value signatures.
type LocalSignatureKinds = [(LocatedN Name, Maybe (LHsType GhcRn))]

-- | Historical "type-checking monad" (now it's just 'TcRn').
type TcM  = TcRn

-- We 'stack' these envs through the Reader like monad infrastructure
-- as we move into an expression (although the change is focused in
-- the lcl type).
data Env gbl lcl
  = Env {
        env_top  :: !HscEnv, -- Top-level stuff that never changes
                             -- Includes all info about imported things
                             -- BangPattern is to fix leak, see #15111

        env_ut   :: {-# UNPACK #-} !Char,   -- Tag for Uniques
                                            -- See Note [Performance implications of UniqueTag]

        env_gbl  :: gbl,     -- Info about things defined at the top level
                             -- of the module being compiled

        env_lcl  :: lcl      -- Nested stuff; changes as we go into
    }

instance ContainsDynFlags (Env gbl lcl) where
    extractDynFlags env = hsc_dflags (env_top env)

instance ContainsHooks (Env gbl lcl) where
    extractHooks env = hsc_hooks (env_top env)

instance ContainsLogger (Env gbl lcl) where
    extractLogger env = hsc_logger (env_top env)

instance ContainsModule gbl => ContainsModule (Env gbl lcl) where
    extractModule env = extractModule (env_gbl env)

{-
************************************************************************
*                                                                      *
*                            RewriteEnv
*                     The rewriting environment
*                                                                      *
************************************************************************
-}

-- | Per-rewrite counters and cached Given scope for type-evaluation plugins
-- and ground uninterpreted term-family evaluation.
-- See Note [Type-evaluation plugins and rewrite caching] and
-- Note [Ground evaluation of uninterpreted term families] in GHC.Tc.Solver.Rewrite.
data TypeEvalEvents = TypeEvalEvents
  { tee_stuck       :: !Int
  , tee_accepted    :: !Int
  , tee_closed_eval :: !Int
  , tee_given_scope :: !(Maybe VarSet)
  }

-- | Initial empty 'TypeEvalEvents' value.
noTypeEvalEvents :: TypeEvalEvents
noTypeEvalEvents = TypeEvalEvents 0 0 0 Nothing

-- | Store the evidence policy in the ordinary rewrite environment slot.
data RewriteCoercionPolicy
  = ZapRewriteCoercions
  | KeepRewriteCoercions
  | TrackDependentRewrite !Bool !(TcRef TypeEvalEvents)
  | TrackTypeEvalEvidence !Bool ![TypeEvalStep] !(TcRef TypeEvalEvents)

-- | Can this rewrite discard the derivation of its coercion when no
-- type-evaluation plugin step contributed to the reduction?
re_zap_coercions :: RewriteEnv -> Bool
re_zap_coercions env = not (re_keep_evidence env) && case re_coercion_policy env of
  ZapRewriteCoercions                -> True
  TrackDependentRewrite zap_flag _   -> zap_flag
  TrackTypeEvalEvidence zap_flag _ _ -> zap_flag
  KeepRewriteCoercions               -> False

-- | The installed type-evaluation steps applicable to this rewrite.
re_type_eval_plugins :: RewriteEnv -> [TypeEvalStep]
re_type_eval_plugins env = case re_coercion_policy env of
  TrackTypeEvalEvidence _ steps _ -> steps
  _                               -> []

-- | The per-rewrite event counter reference when @-XDependentTypes@ is enabled.
re_closed_eval_ref :: RewriteEnv -> Maybe (TcRef TypeEvalEvents)
re_closed_eval_ref env = case re_coercion_policy env of
  TrackDependentRewrite _ ref   -> Just ref
  TrackTypeEvalEvidence _ _ ref -> Just ref
  _                             -> Nothing

-- | Disable zapping and plugin dispatch while keeping stuck-family and
-- closed-evaluation tracking.
disableZapAndTypeEval :: RewriteCoercionPolicy -> RewriteCoercionPolicy
disableZapAndTypeEval (TrackDependentRewrite _ ref)   = TrackDependentRewrite False ref
disableZapAndTypeEval (TrackTypeEvalEvidence _ _ ref) = TrackTypeEvalEvidence False [] ref
disableZapAndTypeEval _                               = KeepRewriteCoercions

-- | A 'RewriteEnv' carries the necessary context for performing rewrites
-- (i.e. type family reductions and following filled-in metavariables)
-- in the solver.
data RewriteEnv
  = RE { re_loc     :: !CtLoc
       -- ^ In which context are we rewriting?
       --
       -- Type-checking plugins might want to use this location information
       -- when emitting new Wanted constraints when rewriting type family
       -- applications. This ensures that such Wanted constraints will,
       -- when unsolved, give rise to error messages with the
       -- correct source location.

       -- Within GHC, we use this field to keep track of reduction depth.
       -- See Note [Rewriter CtLoc] in GHC.Tc.Solver.Rewrite.
       , re_flavour :: !CtFlavour
       , re_eq_rel  :: !EqRel
          -- ^ At what role are we rewriting?
          -- See Note [Rewriter EqRels] in GHC.Tc.Solver.Rewrite

       , re_rewriters :: !(TcRef CoHoleSet)  -- ^ See Note [Wanteds rewrite Wanteds: rewriter-sets]

       , re_used_cos :: !(TcRef UnivCoDeps)
          -- ^ Accumulates the coercions used to justify the rewrites
          -- performed in the current scope.
          --
          -- Accumulated whether or not we are zapping: we also consult this
          -- to determine whether a type family reduction may be recorded
          -- in the family application cache.
          --
          -- See Note [Computing coercion dependencies] in GHC.Tc.Solver.Rewrite.

       , re_source_proof :: !(Maybe (TcRef (Bool, [(CoAxiomRule, TcCoercion, Name, [SourceProofRule])])))
          -- ^ Active source-proof tracking for nominal Wanteds when dependent
          -- constructs are active; 'Nothing' during ordinary rewriting.
          -- See Note [Committing checked source family branches]
          -- in GHC.Tc.Solver.Rewrite.

       , re_evidence_path :: ![(EqRel, TcType)]
          -- ^ Family evidence already used on the current rewrite path.
          -- See Note [Mixed-flavour family rewrite cycles]
          -- in GHC.Tc.Solver.Rewrite.

       , re_native_lifting :: !LiftingContext
          -- ^ Source runtime binder relations in the common rewriting prefix.
          -- See Note [Lifting runtime binder domains] in GHC.Core.Coercion.

       , re_source_lets :: !(VarEnv CoVar)
          -- ^ Selected source definitions in this implication.
          -- See Note [Rewriting checked local indices] in GHC.Tc.Solver.Rewrite.

       , re_index_expanding :: !VarSet
          -- ^ Retained indices whose Given the rewriter is expanding now.
          -- The rewriter does not expand them again on this path.
          -- See Note [Rewriting with a Given on a retained index]
          -- in GHC.Tc.Solver.Rewrite.

       , re_native_binders :: !VarSet
          -- ^ Retained runtime binders in scope during normalization.
          -- Imported Given evidence must not depend on these Ids.
          -- New evidence and cache effects remain disabled in this scope.
          -- See Note [Rewriting retained dependent functions]
          -- in GHC.Tc.Solver.Rewrite.

       , re_fam_axioms_only :: !Bool
          -- ^ Reduce family axioms without inert evidence, plugins or caches.
          -- See Note [Solving retained function equalities]
          -- in GHC.Tc.Solver.Equality.

       , re_coercion_policy :: !RewriteCoercionPolicy
          -- ^ Evidence required by this rewrite.
          --
          -- See Note [Coercion zapping] in GHC.Tc.Solver.Rewrite

       , re_keep_evidence :: !Bool
          -- ^ Never zap, also not for the family application cache.
          -- See Note [Family steps in logical evidence] in GHC.Tc.Solver.Rewrite.

       , re_class_givens :: !(TcRef (Maybe ([Id], [Id])))
          -- ^ Lazy per-rewrite cache of zonked inert CDictCan Givens
          -- @(all_given_ids, direct_given_ids)@ for 'ClassAppTy' rewriting.
       }
-- RewriteEnv is mostly used in @GHC.Tc.Solver.Rewrite@, but it is defined
-- here so that it can also be passed to rewriting plugins.
-- See the 'tcPluginRewrite' field of 'TcPlugin'.


{-
************************************************************************
*                                                                      *
                The interface environments
              Used when dealing with IfaceDecls
*                                                                      *
************************************************************************
-}

data IfGblEnv
  = IfGblEnv {
        -- Some information about where this environment came from;
        -- useful for debugging.
        if_doc :: SDoc,

        -- The type environment for the module being compiled,
        -- in case the interface refers back to it via a reference that
        -- was originally a hi-boot file.
        -- We need the module name so we can test when it's appropriate
        -- to look in this env.
        -- See Note [Tying the knot] in GHC.IfaceToCore
        if_rec_types :: KnotVars (IfG TypeEnv),
                -- Allows a read effect, so it can be in a mutable
                -- variable; c.f. handling the external package type env

        if_has_dep_imports :: !(Maybe (TcRef Bool)),
                -- Records whether any loaded interface contains dependent constructs.

        if_has_logical_imports :: !(Maybe (TcRef Bool))
                -- Records whether any loaded interface contains logical-mode constructs.
    }

data IfLclEnv
  = IfLclEnv {
        -- The module for the current IfaceDecl
        -- So if we see   f = \x -> x
        -- it means M.f = \x -> x, where M is the if_mod
        -- NB: This is a semantic module, see
        -- Note [Identity versus semantic module]
        if_mod :: !Module,

        -- Whether or not the IfaceDecl came from a boot
        -- file or not; we'll use this to choose between
        -- NoUnfolding and BootUnfolding
        if_boot :: IsBootInterface,

        -- The field is used only for error reporting
        -- if (say) there's a Lint error in it
        if_loc :: SDoc,
                -- Where the interface came from:
                --      .hi file, or GHCi state, or ext core
                -- plus which bit is currently being examined

        if_nsubst :: Maybe NameShape,

        -- This field is used to make sure "implicit" declarations
        -- (anything that cannot be exported in mi_exports) get
        -- wired up correctly in typecheckIfacesForMerging.  Most
        -- of the time it's @Nothing@.  See Note [Resolving never-exported Names]
        -- in GHC.IfaceToCore.
        if_implicits_env :: Maybe TypeEnv,

        if_tv_env  :: FastStringEnv TyVar,     -- Nested tyvar bindings
        if_id_env  :: FastStringEnv Id,        -- Nested id binding
        if_track_logical :: !Bool,             -- Track finite logical values while decoding unfoldings
        if_logical_values :: VarEnv Bool       -- Finite values in the current lexical scope
    }

{-
************************************************************************
*                                                                      *
                Global typechecker environment
*                                                                      *
************************************************************************
-}

-- | 'FrontendResult' describes the result of running the frontend of a Haskell
-- module. Currently one always gets a 'FrontendTypecheck', since running the
-- frontend involves typechecking a program. hs-sig merges are not handled here.
--
-- This data type really should be in GHC.Driver.Env, but it needs
-- to have a TcGblEnv which is only defined here.
data FrontendResult
        = FrontendTypecheck TcGblEnv

-- Note [Identity versus semantic module]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- When typechecking an hsig file, it is convenient to keep track
-- of two different "this module" identifiers:
--
--      - The IDENTITY module is simply thisPackage + the module
--        name; i.e. it uniquely *identifies* the interface file
--        we're compiling.  For example, p[A=<A>]:A is an
--        identity module identifying the requirement named A
--        from library p.
--
--      - The SEMANTIC module, which is the actual module that
--        this signature is intended to represent (e.g. if
--        we have a identity module p[A=base:Data.IORef]:A,
--        then the semantic module is base:Data.IORef)
--
-- Which one should you use?
--
--      - In the desugarer and later phases of compilation,
--        identity and semantic modules coincide, since we never compile
--        signatures (we just generate blank object files for
--        hsig files.)
--
--        A corollary of this is that the following invariant holds at any point
--        past desugaring,
--
--            if I have a Module, this_mod, in hand representing the module
--            currently being compiled,
--            then moduleUnit this_mod == thisPackage dflags
--
--      - For any code involving Names, we want semantic modules.
--        See lookupIfaceTop in GHC.Iface.Env, mkIface and addFingerprints
--        in GHC.Iface.{Make,Recomp}, and tcLookupGlobal in GHC.Tc.Utils.Env
--
--      - When reading interfaces, we want the identity module to
--        identify the specific interface we want (such interfaces
--        should never be loaded into the EPS).  However, if a
--        hole module <A> is requested, we look for A.hi
--        in the home library we are compiling.  (See GHC.Iface.Load.)
--        Similarly, in GHC.Rename.Names we check for self-imports using
--        identity modules, to allow signatures to import their implementor.
--
--      - For recompilation avoidance, you want the identity module,
--        since that will actually say the specific interface you
--        want to track (and recompile if it changes)

-- | Rewrite dependencies from checked source applications and imported proofs.
data SourceRuleUses = SourceRuleUses
  { sourceRuleTypes :: NameEnv NameSet
  , sourceProofSignature :: Maybe Name
  , sourceProofDefinitions :: NameEnv [SourceProofRule]
  , sourceProofOccurrences :: [(Name, SrcSpan, [SourceProofRule])]
  , sourceProofClosedResults :: NameSet
  }

-- | No checked source applications or imported proof occurrences.
emptySourceRuleUses :: SourceRuleUses
emptySourceRuleUses = SourceRuleUses emptyNameEnv Nothing emptyNameEnv [] emptyNameSet

-- | The types and proofs of both. The signature and the closed results come from the
-- second argument.
plusSourceRuleUses :: SourceRuleUses -> SourceRuleUses -> SourceRuleUses
plusSourceRuleUses new old = old
    { sourceRuleTypes        = plusNameEnv_C plusRuleTypes (sourceRuleTypes new) (sourceRuleTypes old)
    , sourceProofDefinitions = plusNameEnv_C (++) (sourceProofDefinitions new) (sourceProofDefinitions old)
    , sourceProofOccurrences = sourceProofOccurrences new ++ sourceProofOccurrences old }

-- | No type means that any type is possible.
plusRuleTypes :: NameSet -> NameSet -> NameSet
plusRuleTypes a b | isEmptyNameSet a || isEmptyNameSet b = emptyNameSet
                  | otherwise                            = unionNameSet a b

-- | Accumulated source-equation, evaluated-term, and rewrite-rule dependencies
-- for the module being typechecked.
data SourceCheckState = SourceCheckState
  { scs_table_uses     :: !NameSet
    -- ^ Type Names record missing imported tables and tables used by retained
    -- calls. A local table Name records an actual use. Term Names record the
    -- DFun, selector and source target of a retained method application.
    -- See Note [Source table usage fingerprints] in GHC.Unit.Module.ModIface.
  , scs_evaluated_uses :: !NameSet
    -- ^ Definitions and constructors used in compile-time type evaluation.
  , scs_read_bodies    :: !NameSet
    -- ^ Imported functions whose bodies GHC read for another reason.
    -- See Note [Functions whose bodies GHC reads] in GHC.Tc.Gen.SourceTable.
  , scs_closed_eval_units :: !(Set UnitId)
    -- ^ External non-boot installed units whose compiled libraries were linked
    -- by closed compile-time evaluation in types.
    -- See Note [Installed proof dependencies] in GHC.Iface.Make.
  , scs_rule_uses      :: !SourceRuleUses
    -- ^ Known first type arguments to retained rule heads and proof occurrences.
  , scs_home_rule_deps :: !(Map Module Fingerprint)
    -- ^ Complete home interfaces inspected by accepted source proofs.
  , scs_optional_uses  :: ![(TcEvBinds, CoVar, [Id], [(Id, Maybe Name)], [Name])]
    -- ^ Deferred source dependencies: evidence, proof, term owners,
    -- rule heads with known type arguments, and table Names.
    -- See Note [Optional source dependencies] in GHC.Tc.Gen.SourceTable.
  , scs_closed_reach   :: ![(SrcSpan, NameSet)]
    -- ^ Each closed call in a type and the functions that its code reaches.
    -- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
  , scs_logical_rule_uses :: ![(SrcSpan, Name)]
    -- ^ Imported functions whose published bodies justified logical arguments
    -- under active rewrite rules.
    -- See Note [Published logical constructor functions] in GHC.Core.Termination.
  , scs_logical_bodies :: !(VarEnv CoreExpr)
    -- ^ Published Core bodies read for imported logical-result functions so
    -- Core Lint can recheck them independently.
    -- See Note [Published logical constructor functions] in GHC.Core.Termination.
  , scs_discarded :: !Bool
    -- ^ Nothing reads this state after the current type checker run, so
    -- the solver does not record source uses in it.
    -- See Note [Source uses in discarded solver runs] in GHC.Tc.Gen.SourceTable.
  , scs_unloaded_heads :: !(Maybe (Int, NameSet))
    -- ^ The last result of 'unloadedSourceRuleHeads', with the number of
    -- loaded external interfaces that it read.
    -- See Note [Caching unloaded rule heads] in GHC.Tc.Gen.SourceTable.
  , scs_type_heads :: !NameSet
    -- ^ Imported functions that a type of this module calls, as the user
    -- wrote them. See Note [Exporting function bodies] in
    -- GHC.Tc.Gen.SourceTable.
  , scs_closed_eval_cache :: !(Map (Int, Int) (CoreMap (Type, [SourceProofRule], [Name], [Name], [UnitId])))
    -- ^ Per-module memo table of successful ground closed-call evaluations,
    -- keyed by @(sizeNameEnv local_open_defs, length tcg_rules)@ and the call
    -- CoreExpr, storing @(result_ty, proof_deps, reached_names, local_bco_names, eval_units)@.
    -- See Note [ClosedEval ground-call memoization] in GHC.Tc.Gen.ClosedEval.
  , scs_asked_rules :: !Bool
    -- ^ Did a check ask which rules count? Then the result depends on the
    -- modules of 'dep_rule_mods', also if the check failed.
    -- See Note [Rules that count for a module] in GHC.Iface.RuleScope.
  , scs_visible_rules :: !(Maybe (Int, RuleEnv))
    -- ^ Cached result of 'visibleSourceMethodRules', keyed by the number of
    -- loaded external interfaces in 'eps_PIT'.
  , scs_type_eval_bodies :: !(Map Module (Maybe IfaceTypeEvalBodies))
    -- ^ Per-module cache of decoded @ghc.type-eval-bodies.v1@ interface fields.
  , scs_open_eval_ifaces :: !(Map Module (ModIface, NameEnv [(IfaceIdDetails, [IfaceInfoItem])]))
    -- ^ Per-module cache of complete interfaces and indexed 'IfaceId'
    -- declarations for 'GHC.Tc.Gen.OpenTypeEval'.
  , scs_open_eval_defs :: !(VarEnv CoreExpr)
    -- ^ Per-module cache of typechecked external open-type definitions for
    -- 'GHC.Tc.Gen.OpenTypeEval'.
  , scs_checked_source_uses :: !((Int, Int), NameEnv (Maybe Id, NameEnv Id))
    -- ^ Per-module cache of verified 'tcLookupSourceTableIdAt' results, keyed
    -- by @(sizeModuleEnv (eps_PIT eps), length (tcg_rules env))@ and
    -- @(idName actual, first)@. Cleared by 'installSourceTables'.
    -- See Note [Caching verified source table uses] in GHC.Tc.Gen.SourceTable.
  , scs_checked_family_uses :: !((Int, Int), NameEnv (Bool, NameSet))
    -- ^ Per-module cache of verified 'sourceTableFamilyUseAt' calls, keyed by
    -- @(sizeModuleEnv (eps_PIT eps), length (tcg_rules env))@ and
    -- @(tyConName table, first)@. Cleared by 'installSourceTables'.
    -- See Note [Caching verified source table uses] in GHC.Tc.Gen.SourceTable.
  }

-- | Initial empty 'SourceCheckState'.
emptySourceCheckState :: SourceCheckState
emptySourceCheckState = SourceCheckState
  { scs_table_uses     = emptyNameSet
  , scs_evaluated_uses = emptyNameSet
  , scs_read_bodies    = emptyNameSet
  , scs_closed_eval_units = S.empty
  , scs_rule_uses      = emptySourceRuleUses
  , scs_home_rule_deps = M.empty
  , scs_asked_rules    = False
  , scs_optional_uses  = []
  , scs_closed_reach   = []
  , scs_logical_rule_uses = []
  , scs_logical_bodies = emptyVarEnv
  , scs_discarded = False
  , scs_unloaded_heads = Nothing
  , scs_type_heads = emptyNameSet
  , scs_closed_eval_cache = M.empty
  , scs_visible_rules = Nothing
  , scs_type_eval_bodies = M.empty
  , scs_open_eval_ifaces = M.empty
  , scs_open_eval_defs = emptyVarEnv
  , scs_checked_source_uses = ((0, 0), emptyNameEnv)
  , scs_checked_family_uses = ((0, 0), emptyNameEnv)
  }

-- | How a local datatype acquired its coinductive mark.
data CoinductiveOrigin
  = CoinductivePragma
  | CodataDeclaration [OccName] -- ^ Observation order for a named constructor.

-- | Check for a codata declaration with observations and private storage.
isCodataDecl :: NameEnv (Name, SrcSpan, CoinductiveOrigin) -> Name -> Bool
isCodataDecl declarations name = case lookupNameEnv declarations name of
  Just (_, _, CodataDeclaration{}) -> True
  _ -> False

-- | 'TcGblEnv' describes the top-level of the module at the
-- point at which the typechecker is finished work.
-- It is this structure that is handed on to the desugarer
-- For state that needs to be updated during the typechecking
-- phase and returned at end, use a 'TcRef' (= 'IORef').
data TcGblEnv
  = TcGblEnv {
        tcg_mod     :: Module,         -- ^ Module being compiled
        tcg_semantic_mod :: Module,    -- ^ If a signature, the backing module
            -- See also Note [Identity versus semantic module]
        tcg_src     :: HscSource,
          -- ^ What kind of module (regular Haskell, hs-boot, hsig)

        tcg_rdr_env :: GlobalRdrEnv,   -- ^ Top level envt; used during renaming
        tcg_default         :: DefaultEnv,     -- ^ All class defaults in scope in the module
        tcg_default_exports :: DefaultEnv,     -- ^ All class defaults exported from the module

        tcg_fix_env :: FixityEnv,      -- ^ Just for things in this module

        tcg_type_env :: TypeEnv,
          -- ^ Global type env for the module we are compiling now.  All
          -- TyCons and Classes (for this module) end up in here right away,
          -- along with their derived constructors, selectors.
          --
          -- (Ids defined in this module start in the local envt, though they
          --  move to the global envt during zonking)
          --
          -- NB: for what "things in this module" means, see
          -- Note [The interactive package] in "GHC.Runtime.Context"

        tcg_knot_vars :: KnotVars (IORef TypeEnv),
                -- Used only to initialise the interface-file
                -- typechecker in initIfaceTcRn, so that it can see stuff
                -- bound in this module when dealing with hi-boot recursions
                -- Updated at intervals (e.g. after dealing with types and classes)

        tcg_known_key_maps :: TcRef (Maybe KnownKeyNameMaps),
          -- ^ Cache of the known entities that we looked up from 'GHC.Essentials'.

        tcg_inst_env     :: !InstEnv,
          -- ^ Instance envt for all /home-package/ modules;
          -- Includes the dfuns in tcg_insts
          -- NB. BangPattern is to fix a leak, see #15111
        tcg_fam_inst_env :: !FamInstEnv, -- ^ Ditto for family instances
          -- NB. BangPattern is to fix a leak, see #15111
        tcg_ann_env      :: AnnEnv,     -- ^ And for annotations
        tcg_complete_match_env :: CompleteMatches,
        -- ^ The complete matches for all /home-package/ modules;
        -- Includes the complete matches in tcg_complete_matches

                -- Now a bunch of things about this module that are simply
                -- accumulated, but never consulted until the end.
                -- Nevertheless, it's convenient to accumulate them along
                -- with the rest of the info from this module.
        tcg_exports :: [AvailInfo],     -- ^ What is exported
        tcg_withheld_bodies :: Maybe NameSet,
          -- ^ In a module with -XDependentTypes and an export list, the local
          -- functions that the export list exports without their bodies.
          -- 'Nothing' in other modules, which withhold no body.
          -- See Note [Exporting function bodies] in "GHC.Tc.Gen.SourceTable".
        tcg_imports :: ImportAvails,
          -- ^ Information about what was imported from where, including
          -- things bound in this module. Also store Safe Haskell info
          -- here about transitive trusted package requirements.
          --
          -- There are not many uses of this field, so you can grep for
          -- all them.
          --
          -- The ImportAvails records information about the following
          -- things:
          --
          --    1. All of the modules you directly imported (tcRnImports)
          --    2. The orphans (only!) of all imported modules in a GHCi
          --       session (runTcInteractive)
          --    3. The module that instantiated a signature
          --    4. Each of the signatures that merged in
          --
          -- It is used in the following ways:
          --    - imp_orphs is used to determine what orphan modules should be
          --      visible in the context (tcVisibleOrphanMods)
          --    - imp_finsts is used to determine what family instances should
          --      be visible (tcExtendLocalFamInstEnv)
          --    - To resolve the meaning of the export list of a module
          --      (tcRnExports)
          --    - imp_mods is used to compute usage info (mkIfaceTc, deSugar)
          --    - imp_trust_own_pkg is used for Safe Haskell in interfaces
          --      (mkIfaceTc, as well as in "GHC.Driver.Main")
          --    - To create the Dependencies field in interface (mkDependencies)


          -- This field tracks the user-written imports of a module, so they can be
          -- recorded in an interface file in order to reconstruct the top-level environment
          -- if necessary for GHCi.
        tcg_import_decls :: ![ImportUserSpec],

          -- These three fields track unused bindings and imports
          -- See Note [Tracking unused binding and imports]
        tcg_dus       :: DefUses,
        tcg_used_gres :: TcRef [GlobalRdrElt],
          -- ^ INVARIANT: all these GREs were imported; that is,
          -- they all have a non-empty gre_imp field.
        tcg_keep      :: TcRef NameSet,

        tcg_has_dep_imports :: !(TcRef Bool),
          -- ^ @True@ once an imported interface with dependent constructs is loaded.

        tcg_has_logical_imports :: !(TcRef Bool),
          -- ^ @True@ once an imported interface with logical-mode constructs is loaded.

        tcg_has_close_co :: !(TcRef Bool),
          -- ^ @True@ once @closeCo@ or @closeCo#@ is referenced while typechecking.

        tcg_source_check :: !(TcRef SourceCheckState),
          -- ^ Accumulated source-equation, evaluated-term, and rewrite-rule
          -- dependencies for this module.

        tcg_terminating :: !(TcRef NameSet),
          -- ^ The functions of this module with a TERMINATING pragma.
          -- See Note [The TERMINATING pragma] in GHC.Tc.Gen.SourceTable.

        tcg_total :: !(TcRef NameSet),
          -- ^ The functions of this module with a TOTAL pragma.
          -- See Note [The TOTAL and PARTIAL pragmas] in GHC.Tc.Gen.Totality.

        tcg_partial :: !(TcRef NameSet),
          -- ^ The functions of this module with a PARTIAL pragma.
          -- See Note [The TOTAL and PARTIAL pragmas] in GHC.Tc.Gen.Totality.

        tcg_programmatic :: !(TcRef NameSet),
          -- ^ The values and datatypes of this module with a PROGRAMMATIC pragma, and the values
          -- with the mode %P in their signature.

        tcg_logical :: !(TcRef NameSet),
          -- ^ The values of this module with the mode %L in their signature.
          -- See Note [The mode of a declaration] in GHC.Tc.Utils.Monad.

        tcg_funext_proofs :: !(TcRef [(Name, (Name, SrcSpan))]),
          -- ^ The source declaration, proof Id and span of each funext call.
          -- See Note [Function extensionality] in GHC.Tc.Gen.App.

        tcg_coinductive :: !(TcRef (NameEnv (Name, SrcSpan, CoinductiveOrigin))),
          -- ^ Local coinductive datatype declarations with their spans and origin.
          -- See Note [Coinductive datatypes and future SizedTypes] in GHC.Tc.Gen.Totality.

        tcg_coinductive_checked :: !(TcRef NameSet),
          -- ^ Local coinductive datatype declarations that have been checked.

        tcg_codata_result_spans :: !(NameEnv SrcSpan),
          -- ^ Written result spans for generated codata observations.
          -- See Note [Checking codata observation results] in GHC.Tc.Gen.Sig.

        tcg_module_trusted :: !(Maybe SrcSpan),
          -- ^ Location of a module-header @{-# TRUSTED #-}@ pragma, if present.
          -- See Note [The TRUSTED pragma] in GHC.Tc.Gen.Totality.

        tcg_trusted :: !(TcRef NameSet),
          -- ^ The functions of this module with a per-binding TRUSTED pragma.
          -- See Note [The TRUSTED pragma] in GHC.Tc.Gen.Totality.

        tcg_trusted_tcs :: !(TcRef NameSet),
          -- ^ The local datatypes of this module with a TRUSTED positivity
          -- assumption (declared via per-datatype @{-# TRUSTED T #-}@ or
          -- discovered as non-positive in a @{-# TRUSTED #-}@ module).
          -- See Note [The TRUSTED pragma] in GHC.Tc.Gen.Totality.

        tcg_local_open_demands :: Maybe (TcRef [(Name, SrcSpan)]),
          -- ^ Record only the local term heads admitted by the source group renamer.

        tcg_local_open_defs :: NameEnv (Id, CoreExpr),
          -- ^ Solved local producers. Scope this map to the rest of their group.

        tcg_local_open_owners :: NameEnv Id,
          -- ^ Source owners of demanded monomorphic binders inside checked Core.

        tcg_th_used :: TcRef Bool,
          -- ^ @True@ \<=> Template Haskell syntax used.
          --
          -- We need this so that we can generate a dependency on the
          -- Template Haskell package, because the desugarer is going
          -- to emit loads of references to TH symbols.  The reference
          -- is implicit rather than explicit, so we have to zap a
          -- mutable variable.

        tcg_th_needed_deps :: TcRef ([LinkableUsage], PkgsLoaded),
          -- ^ The set of runtime dependencies required by this module
          -- See Note [Object File Dependencies]

        tcg_dfun_n  :: TcRef OccSet,
          -- ^ Allows us to choose unique DFun names.

        tcg_zany_n :: TcRef Integer,
          -- ^ A source of unique identities for UnusedType instances
          -- See Note [The types Any and UnusedType] in GHC.Builtin.WiredIn.Types, wrinkle (Any6)

        tcg_merged :: [(Module, Fingerprint)],
          -- ^ The requirements we merged with; we always have to recompile
          -- if any of these changed.

        -- The next fields accumulate the payload of the module
        -- The binds, rules and foreign-decl fields are collected
        -- initially in un-zonked form and are finally zonked in tcRnSrcDecls

        tcg_rn_exports :: Maybe [(LIE GhcRn, Avails)],
                -- Nothing <=> no explicit export list
                -- Is always Nothing if we don't want to retain renamed
                -- exports.
                -- If present contains each renamed export list item
                -- together with its exported names.

        tcg_rn_imports :: [LImportDecl GhcRn],
                -- Keep the renamed imports regardless.  They are not
                -- voluminous and are needed if you want to report unused imports

        tcg_rn_decls :: Maybe (HsGroup GhcRn),
          -- ^ Renamed decls, maybe.  @Nothing@ \<=> Don't retain renamed
          -- decls.

        tcg_rn_local_lambdas
          :: Maybe (LocalSignatureKinds, LocalSignatureKinds -> HsDocContext
                    -> LHsSigWcType GhcPs -> RnM (Maybe (LHsSigWcType GhcRn, FreeNames))),
          -- ^ Scope and helper accumulator for local type lambdas.
          -- Set only while renaming value bindings in one declaration group.

        tcg_dependent_files :: TcRef [FilePath], -- ^ dependencies from addDependentFile
        tcg_dependent_dirs  :: TcRef [FilePath], -- ^ dependencies from addDependentDirectory

        tcg_th_topdecls :: TcRef [LHsDecl GhcPs],
        -- ^ Top-level declarations from addTopDecls

        tcg_th_foreign_files :: TcRef [(ForeignSrcLang, FilePath)],
        -- ^ Foreign files emitted from TH.

        tcg_th_topnames :: TcRef NameSet,
        -- ^ Exact names bound in top-level declarations in tcg_th_topdecls

        tcg_th_modfinalizers :: TcRef [(TcLclEnv, ThModFinalizers)],
        -- ^ Template Haskell module finalizers.
        --
        -- They can use particular local environments.

        tcg_th_coreplugins :: TcRef [String],
        -- ^ Core plugins added by Template Haskell code.

        tcg_th_state :: TcRef (Map TypeRep Dynamic),
        tcg_th_remote_state :: TcRef (Maybe (ForeignRef (IORef QState))),
        -- ^ Template Haskell state

        tcg_reuse :: !(Maybe ReuseState),
        -- ^ The state for -freuse-definitions. Without the flag there is none.

        tcg_synth_type_state :: !(TcRef SynthTypeState),
        -- ^ Per-module state for synthesized closed type families, synonyms,
        -- and retained function helpers. Template Haskell code cannot see it.
        -- See Note [Type checker state and Template Haskell state].

        tcg_th_docs   :: TcRef THDocs,
        -- ^ Docs added in Template Haskell via @putDoc@.

        tcg_ev_binds  :: Bag EvBind,        -- Top-level evidence bindings

        -- Things defined in this module, or (in GHCi)
        -- in the declarations for a single GHCi command.
        -- For the latter, see Note [The interactive package] in
        -- GHC.Runtime.Context
        tcg_tr_module :: Maybe Id,   -- Id for $trModule :: GHC.Unit.Module
                                             -- for which every module has a top-level defn
                                             -- except in GHCi in which case we have Nothing
        tcg_binds     :: LHsBinds GhcTc,     -- Value bindings in this module
        tcg_sigs      :: NameSet,            -- ...Top-level names that *lack* a signature
        tcg_imp_specs :: [LTcSpecPrag],      -- ...SPECIALISE prags for imported Ids
        tcg_warns     :: (Warnings GhcRn), -- ...Warnings and deprecations
        tcg_anns      :: [Annotation],       -- ...Annotations
        tcg_tcs       :: [TyCon],            -- ...TyCons and Classes
        tcg_ksigs     :: NameSet,            -- ...Top-level TyCon names that *lack* a signature
        tcg_insts     :: [ClsInst],          -- ...Instances
        tcg_fam_insts :: [FamInst],          -- ...Family instances
        tcg_rules     :: [LRuleDecl GhcTc],  -- ...Rules
        tcg_fords     :: [LForeignDecl GhcTc], -- ...Foreign import & exports
        tcg_patsyns   :: [PatSyn],            -- ...Pattern synonyms

        tcg_hdr_info   :: (Maybe (LHsDoc GhcRn), Maybe (XRec GhcRn HsModuleName)),
        -- ^ Maybe Haddock header docs and Maybe located module name

        tcg_self_boot :: SelfBootInfo,       -- ^ Whether this module has a
                                             -- corresponding hi-boot file

        tcg_main      :: Maybe Name,         -- ^ The Name of the main
                                             -- function, if this module is
                                             -- the main module.

        tcg_safe_infer :: TcRef Bool,
        -- ^ Has the typechecker inferred this module as -XSafe (Safe Haskell)?
        -- See Note [Safe Haskell Overlapping Instances Implementation],
        -- although this is used for more than just that failure case.

        tcg_safe_infer_reasons :: TcRef (Messages TcRnMessage),
        -- ^ Unreported reasons why tcg_safe_infer is False.
        -- INVARIANT: If this Messages is non-empty, then tcg_safe_infer is False.
        -- It may be that tcg_safe_infer is False but this is empty, if no reasons
        -- are supplied (#19714), or if those reasons have already been
        -- reported by GHC.Driver.Main.markUnsafeInfer

        tcg_plugins :: TcRef TcMPluginsState,
        -- ^ All 'TcM' plugins (solver/rewriter/defaulting/hole-fit).

        tcg_top_loc :: RealSrcSpan,
        -- ^ The RealSrcSpan this module came from

        tcg_complete_matches :: !CompleteMatches,
        -- ^ Complete matches defined in this module.

        tcg_cc_st   :: TcRef CostCentreState,
        -- ^ Tracking indices for cost centre annotations

        tcg_next_wrapper_num :: TcRef (ModuleEnv Int)
        -- ^ See Note [Generating fresh names for FFI wrappers]
    }

-- | Per-module state for synthesized closed type families, synonyms, and
-- retained function helpers, mirrored to 'tcg_type_env_var' so no global
-- 'IORef's are used.
data SynthTypeState = SynthTypeState
  { sts_tycons          :: !(NameEnv TyCon)
  , sts_source_funs     :: !(NameEnv (Id, LHsBind GhcTc, TyCon))
  , sts_simple_funs     :: !(Maybe (NameEnv (Maybe (LocatedN Name), LHsExpr GhcRn)))
  , sts_ordinals        :: !(OccEnv Int)
    -- ^ See Note [Names of synthesized families] in GHC.Tc.Gen.HsType.
  , sts_sig_cases       :: !(NameEnv [(Bool, [TyVar], Type, [([Name], LHsType GhcRn, LHsType GhcRn)], TyCon)])
  , sts_pending_checks  :: ![TcM ()]
  , sts_synth_fun_ids   :: ![Id]
  , sts_uninterp_owners :: !(NameEnv (Name, TyCon))
  }

emptySynthTypeState :: SynthTypeState
emptySynthTypeState =
  SynthTypeState emptyNameEnv emptyNameEnv Nothing emptyOccEnv emptyNameEnv [] [] emptyNameEnv

{- Note [Type checker state and Template Haskell state]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Template Haskell code reads and writes 'tcg_th_state' with getQ and putQ.
When a Q computation in 'recover' fails, it keeps its putQ effects (#27022).
'qRecover' uses 'tryTcDiscardingErrs', so this function must not restore
'tcg_th_state'.

The type checker keeps per-module dependent-type state in typed fields:
'tcg_synth_type_state' and 'tcg_source_check' on 'TcGblEnv', and the lexically
scoped 'tcl_read_only_final_zonk' and 'tcl_app_unpack_state' fields on
'TcLclEnv'. A speculative check that fails must not leave mutations in the
per-module refs, so 'tryTcDiscardingErrs' restores only 'tcg_synth_type_state'
and 'tcg_source_check'.
-}

-- NB: topModIdentity, not topModSemantic!
-- Definition sites of orphan identities will be identity modules, not semantic
-- modules.

tcVisibleOrphanMods :: TcGblEnv -> ModuleSet
tcVisibleOrphanMods tcg_env
    = mkModuleSet (tcg_mod tcg_env : imp_orphs (tcg_imports tcg_env))

instance ContainsModule TcGblEnv where
    extractModule env = tcg_semantic_mod env

data SelfBootInfo
  = NoSelfBoot    -- No corresponding hi-boot file
  | SelfBoot
       { sb_mds :: ModDetails }  -- There was a hi-boot file

bootExports :: SelfBootInfo -> NameSet
bootExports boot =
  case boot of
    NoSelfBoot -> emptyNameSet
    SelfBoot { sb_mds = mds} ->
      let exports = md_exports mds
      in availsToNameSet exports



{- Note [Tracking unused binding and imports]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We gather three sorts of usage information

 * tcg_dus :: DefUses (defs/uses)
      Records what is defined in this module and what is used.

      Records *defined* Names (local, top-level)
          and *used*    Names (local or imported)

      Used (a) to report "defined but not used"
               (see GHC.Rename.Names.reportUnusedNames)
           (b) to generate version-tracking usage info in interface
               files (see GHC.Iface.Make.mkUsedNames)
   This usage info is mainly gathered by the renamer's
   gathering of free-variables

 * tcg_used_gres :: TcRef [GlobalRdrElt]
      Records occurrences of imported entities.

      Used only to report unused import declarations

      Records each *occurrence* an *imported* (not locally-defined) entity.
      The occurrence is recorded by keeping a GlobalRdrElt for it.
      These is not the GRE that is in the GlobalRdrEnv; rather it
      is recorded *after* the filtering done by pickGREs.  So it reflect
      /how that occurrence is in scope/.   See Note [GRE filtering] in
      RdrName.

  * tcg_keep :: TcRef NameSet
      Records names of the type constructors, data constructors, and Ids that
      are used by the constraint solver.

      The typechecker may use find that some imported or
      locally-defined things are used, even though they
      do not appear to be mentioned in the source code:

      (a) The to/from functions for generic data types

      (b) Top-level variables appearing free in the RHS of an
          orphan rule

      (c) Top-level variables appearing free in a TH bracket
          See Note [Keeping things alive for Template Haskell]
          in GHC.Rename.Splice

      (d) The data constructor of a newtype that is used
          to solve a Coercible instance (e.g. #10347). Example
              module T10347 (N, mkN) where
                import Data.Coerce
                newtype N a = MkN Int
                mkN :: Int -> N a
                mkN = coerce

          Then we wish to record `MkN` as used, since it is (morally)
          used to perform the coercion in `mkN`. To do so, the
          Coercible solver updates tcg_keep's TcRef whenever it
          encounters a use of `coerce` that crosses newtype boundaries.

      (e) Record fields that are used to solve HasField constraints
          (see Note [Unused name reporting and HasField] in GHC.Tc.Instance.Class)

      The tcg_keep field is used in two distinct ways:

      * Desugar.addExportFlagsAndRules.  Where things like (a-c) are locally
        defined, we should give them an Exported flag, so that the
        simplifier does not discard them as dead code, and so that they are
        exposed in the interface file (but not to export to the user).

      * GHC.Rename.Names.reportUnusedNames.  Where newtype data constructors
        like (d) are imported, we don't want to report them as unused.
-}


{- Note [Given Insts]
   ~~~~~~~~~~~~~~~~~~
Because of GADTs, we have to pass inwards the Insts provided by type signatures
and existential contexts. Consider
        data T a where { T1 :: b -> b -> T [b] }
        f :: Eq a => T a -> Bool
        f (T1 x y) = [x]==[y]

The constructor T1 binds an existential variable 'b', and we need Eq [b].
Well, we have it, because Eq a refines to Eq [b], but we can only spot that if we
pass it inwards.

-}


-- fixes #12177
-- Builds up a list of bindings whose OccName has not been seen before
-- i.e., If    ys  = removeBindingShadowing xs
-- then
--  - ys is obtained from xs by deleting some elements
--  - ys has no duplicate OccNames
--  - The first duplicated OccName in xs is retained in ys
-- Overloaded so that it can be used for both GlobalRdrElt in typed-hole
-- substitutions and TcBinder when looking for relevant bindings.
removeBindingShadowing :: HasOccName a => [a] -> [a]
removeBindingShadowing bindings = reverse $ fst $ foldl
    (\(bindingAcc, seenNames) binding ->
    if occName binding `elemOccSet` seenNames -- if we've seen it
        then (bindingAcc, seenNames)              -- skip it
        else (binding:bindingAcc, extendOccSet seenNames (occName binding)))
    ([], emptyOccSet) bindings


-- | Get target platform
getPlatform :: TcRnIf a b Platform
getPlatform = targetPlatform <$> getDynFlags


---------------------------
-- Arrow-notation context
---------------------------

{- Note [Escaping the arrow scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In arrow notation, a variable bound by a proc (or enclosed let/kappa)
is not in scope to the left of an arrow tail (-<) or the head of (|..|).
For example

        proc x -> (e1 -< e2)

Here, x is not in scope in e1, but it is in scope in e2.  This can get
a bit complicated:

        let x = 3 in
        proc y -> (proc z -> e1) -< e2

Here, x and z are in scope in e1, but y is not.

We implement this by
recording the environment when passing a proc (using newArrowScope),
and returning to that (using escapeArrowScope) on the left of -< and the
head of (|..|).

All this can be dealt with by the *renamer*. But the type checker needs
to be involved too.  Example (arrowfail001)
  class Foo a where foo :: a -> ()
  data Bar = forall a. Foo a => Bar a
  get :: Bar -> ()
  get = proc x -> case x of Bar a -> foo -< a
Here the call of 'foo' gives rise to a (Foo a) constraint that should not
be captured by the pattern match on 'Bar'.  Rather it should join the
constraints from further out.  So we must capture the constraint bag
from further out in the ArrowCtxt that we push inwards.
-}

{-
************************************************************************
*                                                                      *
        Operations over ImportAvails
*                                                                      *
************************************************************************
-}


mkModDeps :: Set (UnitId, ModuleNameWithIsBoot)
          -> InstalledModuleEnv ModuleNameWithIsBoot
mkModDeps deps = S.foldl' add emptyInstalledModuleEnv deps
  where
    add env (uid, elt) = extendInstalledModuleEnv env (mkModule uid (gwib_mod elt)) elt

plusDirectModDeps :: InstalledModuleEnv (S.Set ImportLevel, ModuleNameWithIsBoot)
            -> InstalledModuleEnv (S.Set ImportLevel, ModuleNameWithIsBoot)
            -> InstalledModuleEnv (S.Set ImportLevel, ModuleNameWithIsBoot)
plusDirectModDeps = plusInstalledModuleEnv plus_mod_dep
  where
    plus_mod_dep (st1, r1@(GWIB { gwib_mod = m1, gwib_isBoot = boot1 }))
                 (st2, r2@(GWIB {gwib_mod = m2, gwib_isBoot = boot2}))
      | assertPpr (m1 == m2) ((ppr m1 <+> ppr m2) $$ (ppr (boot1 == IsBoot) <+> ppr (boot2 == IsBoot)))
        boot1 == IsBoot = (st1 `S.union` st2, r2)
      | otherwise = (st1 `S.union` st2, r1)
      -- If either side can "see" a non-hi-boot interface, use that
      -- Reusing existing tuples saves 10% of allocations on test
      -- perf/compiler/MultiLayerModules

plusModDeps :: InstalledModuleEnv ModuleNameWithIsBoot
            -> InstalledModuleEnv ModuleNameWithIsBoot
            -> InstalledModuleEnv ModuleNameWithIsBoot
plusModDeps = plusInstalledModuleEnv plus_mod_dep
  where
    plus_mod_dep r1@(GWIB { gwib_mod = m1, gwib_isBoot = boot1 })
                 r2@(GWIB {gwib_mod = m2, gwib_isBoot = boot2})
      | assertPpr (m1 == m2) ((ppr m1 <+> ppr m2) $$ (ppr (boot1 == IsBoot) <+> ppr (boot2 == IsBoot)))
        boot1 == IsBoot = r2
      | otherwise = r1
      -- If either side can "see" a non-hi-boot interface, use that
      -- Reusing existing tuples saves 10% of allocations on test
      -- perf/compiler/MultiLayerModules

emptyImportAvails :: ImportAvails
emptyImportAvails = ImportAvails { imp_mods          = M.empty,
                                   imp_direct_dep_mods = emptyInstalledModuleEnv,
                                   imp_dep_direct_pkgs = S.empty,
                                   imp_sig_mods      = [],
                                   imp_trust_pkgs    = S.empty,
                                   imp_trust_own_pkg = False,
                                   imp_boot_mods   = emptyInstalledModuleEnv,
                                   imp_orphs         = [],
                                   imp_rule_mods     = [],
                                   imp_finsts        = [] }

-- | Union two ImportAvails
--
-- This function is a key part of Import handling, basically
-- for each import we create a separate ImportAvails structure
-- and then union them all together with this function.
plusImportAvails ::  ImportAvails ->  ImportAvails ->  ImportAvails
plusImportAvails
  (ImportAvails { imp_mods = mods1,
                  imp_direct_dep_mods = ddmods1,
                  imp_dep_direct_pkgs = ddpkgs1,
                  imp_boot_mods = srs1,
                  imp_sig_mods = sig_mods1,
                  imp_trust_pkgs = tpkgs1, imp_trust_own_pkg = tself1,
                  imp_orphs = orphs1, imp_rule_mods = rules1, imp_finsts = finsts1 })
  (ImportAvails { imp_mods = mods2,
                  imp_direct_dep_mods = ddmods2,
                  imp_dep_direct_pkgs = ddpkgs2,
                  imp_boot_mods = srcs2,
                  imp_sig_mods = sig_mods2,
                  imp_trust_pkgs = tpkgs2, imp_trust_own_pkg = tself2,
                  imp_orphs = orphs2, imp_rule_mods = rules2, imp_finsts = finsts2 })
  = ImportAvails { imp_mods          = M.unionWith (++) mods1 mods2,
                   imp_direct_dep_mods = ddmods1 `plusDirectModDeps` ddmods2,
                   imp_dep_direct_pkgs      = ddpkgs1 `S.union` ddpkgs2,
                   imp_trust_pkgs    = tpkgs1 `S.union` tpkgs2,
                   imp_trust_own_pkg = tself1 || tself2,
                   imp_boot_mods   = srs1 `plusModDeps` srcs2,
                   imp_sig_mods      = unionListsOrd sig_mods1 sig_mods2,
                   imp_orphs         = unionListsOrd orphs1 orphs2,
                   imp_rule_mods     = unionListsOrd rules1 rules2,
                   imp_finsts        = unionListsOrd finsts1 finsts2 }


{-
Constraint Solver Plugins
-------------------------
-}

-- | The @solve@ function of a type-checking plugin takes in Given
-- and Wanted constraints, and should return a 'TcPluginSolveResult'
-- indicating which Wanted constraints it could solve, or whether any are
-- insoluble.
type TcPluginSolver = EvBindsVar
                   -> [Ct] -- ^ Givens
                   -> [Ct] -- ^ Wanteds
                   -> TcPluginM TcPluginSolveResult

-- | For rewriting type family applications, a type-checking plugin provides
-- a function of this type for each type family 'TyCon'.
--
-- The function is provided with the current set of Given constraints, together
-- with the arguments to the type family.
-- The type family application will always be fully saturated.
type TcPluginRewriter
  =  RewriteEnv -- ^ Rewriter environment
  -> [Ct]       -- ^ Givens
  -> [TcType]   -- ^ type family arguments
  -> TcPluginM TcPluginRewriteResult

-- | 'TcPluginM' is the monad in which type-checking plugins operate.
newtype TcPluginM a = TcPluginM { runTcPluginM :: TcM a }
  deriving newtype (Functor, Applicative, Monad, MonadFail)

-- | This function provides an escape for direct access to
-- the 'TcM` monad.  It should not be used lightly, and
-- the provided 'TcPluginM' API should be favoured instead.
unsafeTcPluginTcM :: TcM a -> TcPluginM a
unsafeTcPluginTcM = TcPluginM

data TcPlugin = forall s. TcPlugin
  { tcPluginInit :: TcPluginM s
    -- ^ Initialize plugin, once per module, when starting the type-checker.

  , tcPluginSolve :: s -> TcPluginSolver
    -- ^ Solve some constraints.
    --
    -- This function will be invoked at two points in the constraint solving
    -- process: once to simplify Given constraints, and once to solve
    -- Wanted constraints. In the first case (and only in the first case),
    -- no Wanted constraints will be passed to the plugin.
    --
    -- The plugin can either return a contradiction,
    -- or specify that it has solved some constraints (with evidence),
    -- and possibly emit additional constraints. These returned constraints
    -- must be Givens in the first case, and Wanteds in the second.
    --
    -- Use @ \\ _ _ _ _ -> pure $ TcPluginOk [] [] @ if your plugin
    -- does not provide this functionality.

  , tcPluginRewrite :: s -> UniqFM TyCon TcPluginRewriter
    -- ^ Rewrite saturated type family applications.
    --
    -- The plugin is expected to supply a mapping from type family names to
    -- rewriting functions. For each type family 'TyCon', the plugin should
    -- provide a function which takes in the given constraints and arguments
    -- of a saturated type family application, and return a possible rewriting.
    -- See 'TcPluginRewriter' for the expected shape of such a function.
    --
    -- Use @ \\ _ -> emptyUFM @ if your plugin does not provide this functionality.

  , tcPluginPostTc :: s -> TcPluginM ()
    -- ^ Action to run at the end of typechecking a module, e.g. to intercept
    -- the final 'TcGblEnv'/'TcLclEnv' at the end of typechecking, possibly
    -- modifying mutable fields.
    --
    -- Should not terminate the plugin, as the plugin may continue to be invoked
    -- when desugaring the module (as the pattern-match checker may invoke the
    -- constraint solver).

  , tcPluginShutdown :: s -> IO ()
    -- ^ Clean up after the plugin, when GHC is done processing the given
    -- module (e.g. after desugaring).
  }

-- | The plugin found a contradiction.
-- The returned constraints are removed from the inert set,
-- and recorded as insoluble.
--
-- The returned list of constraints should never be empty.
pattern TcPluginContradiction :: [Ct] -> TcPluginSolveResult
pattern TcPluginContradiction insols
  = TcPluginSolveResult
  { tcPluginInsolubleCts = insols
  , tcPluginSolvedCts    = []
  , tcPluginNewCts       = [] }

-- | The plugin has not found any contradictions,
--
-- The first field is for constraints that were solved.
-- The second field contains new work, that should be processed by
-- the constraint solver.
pattern TcPluginOk :: [(EvTerm, Ct)] -> [Ct] -> TcPluginSolveResult
pattern TcPluginOk solved new
  = TcPluginSolveResult
  { tcPluginInsolubleCts = []
  , tcPluginSolvedCts    = solved
  , tcPluginNewCts       = new }

-- | Result of running a solver plugin.
data TcPluginSolveResult
  = TcPluginSolveResult
  { -- | Insoluble constraints found by the plugin.
    --
    -- These constraints will be added to the inert set,
    -- and reported as insoluble to the user.
    tcPluginInsolubleCts :: [Ct]
    -- | Solved constraints, together with their evidence.
    --
    -- These are removed from the inert set, and the
    -- evidence for them is recorded.
  , tcPluginSolvedCts :: [(EvTerm, Ct)]
    -- | New constraints that the plugin wishes to emit.
    --
    -- These will be added to the work list.
  , tcPluginNewCts :: [Ct]
  }

data TcPluginRewriteResult
  =
  -- | The plugin does not rewrite the type family application.
    TcPluginNoRewrite

  -- | The plugin rewrites the type family application
  -- providing a rewriting together with evidence: a 'Reduction',
  -- which contains the rewritten type together with a 'Coercion'
  -- whose right-hand-side type is the rewritten type.
  --
  -- The plugin can also emit additional Wanted constraints.
  | TcPluginRewriteTo
    { tcPluginReduction    :: !Reduction
    , tcRewriterNewWanteds :: [Ct]
    }

-- | A collection of candidate default types for sets of type variables.
data DefaultingProposal
  = DefaultingProposal
    { deProposals :: [[(TcTyVar, Type)]]
      -- ^ The type variable assignments to try.
    , deProposalCts :: [Ct]
      -- ^ The constraints against which defaults are checked.
    }

instance Outputable DefaultingProposal where
  ppr p = text "DefaultingProposal"
          <+> ppr (deProposals p)
          <+> ppr (deProposalCts p)

type FillDefaulting
  = WantedConstraints
      -- Zonked constraints containing the unfilled metavariables that
      -- can be defaulted. See wrinkle (DP1) of Note [Defaulting plugins]
      -- in GHC.Tc.Solver
  -> TcPluginM [DefaultingProposal]

-- | A plugin for controlling defaulting.
data DefaultingPlugin = forall s. DefaultingPlugin
  { dePluginInit :: TcPluginM s
    -- ^ Initialize plugin, when beginning to typecheck a module.
  , dePluginRun :: s -> FillDefaulting
    -- ^ Type defaulting action.
  , dePluginPostTc :: s -> TcPluginM ()
    -- ^ Action to run at the end of typechecking a module.
  , dePluginShutdown :: s -> IO ()
    -- ^ Clean up after the plugin, once done processing a module.
  }

-- | Module and scope of a stuck open type application.
-- See Note [Type-evaluation plugins] in GHC.Tc.Gen.OpenTypeEval.
data TypeEvalCtx = TypeEvalCtx
  { tec_hsc_env         :: !HscEnv
    -- ^ Session containing the current module.
  , tec_result_kind     :: !Kind
    -- ^ Kind of the application passed to the step.
  , tec_in_scope        :: !VarSet
    -- ^ Local variables available to the evidence checker.
  , tec_fuel            :: !IntWithInf
    -- ^ Remaining step budget for the current rewrite path.
  , tec_lookup_totality :: Name -> IO (Maybe TotalityInfo)
    -- ^ Read the recorded verdict of a visible term identifier.
  }

-- | Outcome of a single 'typeEvalPluginStep' invocation.
data TypeEvalResult
  = TypeEvalNoRewrite
    -- ^ The plugin does not rewrite this stuck type application.
  | TypeEvalRewriteTo !Coercion !Type
    -- ^ Rewrite @lhs@ to @rhs@ with nominal evidence @co :: lhs ~# rhs@.
    -- GHC validates the role, endpoints, kind equality, scope, and fuel budget
    -- before accepting the rewrite.

-- | A started type-evaluation plugin step function.
type TypeEvalStep = TypeEvalCtx -> Type -> IO TypeEvalResult

-- | Supply nominal evidence when the rewriter cannot reduce a saturated
-- type-family application.
-- See Note [Type-evaluation plugins] in GHC.Tc.Gen.OpenTypeEval.
data TypeEvalPlugin = forall s. TypeEvalPlugin
  { typeEvalPluginInit :: HscEnv -> IO s
    -- ^ Initialize plugin state once per module when starting typechecking.
  , typeEvalPluginStep :: s -> TypeEvalStep
    -- ^ Attempt one fallback reduction step on a stuck open type application.
  , typeEvalPluginStop :: s -> IO ()
    -- ^ Release plugin state when GHC shuts down the module's plugins.
  }

-- | One binding in a strongly connected component passed to a
-- totality-checking plugin.
-- See Note [Totality-checking plugins] in GHC.Tc.Gen.Totality.
data TotalityBinding = TotalityBinding
  { tbId          :: !Id
    -- ^ Top-level binder for this member of the SCC.
  , tbExpr        :: !CoreExpr
    -- ^ Desugared Core right-hand side for this binding.
  , tbSpan        :: !SrcSpan
    -- ^ Source location of the binding.
  , tbUserBinding :: !Bool
    -- ^ 'True' for user-written top-level bindings; 'False' for compiler-generated evidence bindings.
  }

-- | Read-only context passed to a totality-checking plugin for one SCC.
-- See Note [Totality-checking plugins] in GHC.Tc.Gen.Totality.
data TotalityCheckCtx = TotalityCheckCtx
  { tcc_hsc_env        :: !HscEnv
    -- ^ Session containing the current module.
  , tcc_tcg_env        :: !TcGblEnv
    -- ^ Typechecked module environment.
  , tcc_lookup_verdict :: Name -> Maybe TotalityVerdict
    -- ^ Look up the recorded verdict of a previously classified local binding
    -- or an imported binding.
  , tcc_builtin_reason :: !(ReasonKind, SDoc)
    -- ^ Structured reason kind and formatted message explaining why GHC's
    -- built-in totality checker classified this SCC as unknown.
  }

-- | Outcome of a single 'totalityPluginCheck' invocation.
-- See Note [Totality-checking plugins] in GHC.Tc.Gen.Totality.
data TotalityPluginResult
  = TotalityPluginTotal !String
    -- ^ The plugin proved this SCC total under a non-empty provenance label.
  | TotalityPluginNotTotal !String !SDoc
    -- ^ The plugin refuted totality as definitely partial with a provenance
    -- label and diagnostic explanation. Stops later plugins.
  | TotalityPluginUnknown
    -- ^ The plugin could not decide; defer to the next plugin or keep GHC's
    -- unknown verdict.

-- | Fallback hook for certifying or refuting strongly connected components
-- that GHC's built-in totality checker classifies as unknown.
-- See Note [Totality-checking plugins] in GHC.Tc.Gen.Totality.
data TotalityCheckPlugin = forall s. TotalityCheckPlugin
  { totalityPluginInit  :: HscEnv -> IO s
    -- ^ Allocate per-module plugin state once before totality checking starts.
  , totalityPluginCheck :: s -> TotalityCheckCtx -> [TotalityBinding] -> IO TotalityPluginResult
    -- ^ Inspect one unverified SCC and return total, not total, or unknown.
  , totalityPluginStop  :: s -> IO ()
    -- ^ Release plugin state after totality checking finishes.
  }

{- *********************************************************************
*                                                                      *
                        Role annotations
*                                                                      *
********************************************************************* -}

type RoleAnnotEnv = NameEnv (LRoleAnnotDecl GhcRn)

mkRoleAnnotEnv :: [LRoleAnnotDecl GhcRn] -> RoleAnnotEnv
mkRoleAnnotEnv role_annot_decls
 = mkNameEnv [ (name, ra_decl)
             | ra_decl <- role_annot_decls
             , let name = roleAnnotDeclName (unLoc ra_decl)
             , not (isUnboundName name) ]
       -- Some of the role annots will be unbound;
       -- we don't wish to include these

emptyRoleAnnotEnv :: RoleAnnotEnv
emptyRoleAnnotEnv = emptyNameEnv

lookupRoleAnnot :: RoleAnnotEnv -> Name -> Maybe (LRoleAnnotDecl GhcRn)
lookupRoleAnnot = lookupNameEnv

getRoleAnnots :: [Name] -> RoleAnnotEnv -> [LRoleAnnotDecl GhcRn]
getRoleAnnots bndrs role_env
  = mapMaybe (lookupRoleAnnot role_env) bndrs

{- *********************************************************************
*                                                                      *
                  Linting a TcGblEnv
*                                                                      *
********************************************************************* -}

-- | Check the 'TcGblEnv' for consistency. Currently, only checks
-- axioms, but should check other aspects, too.
lintGblEnv :: Logger -> DynFlags -> TcGblEnv -> TcM ()
lintGblEnv logger dflags tcg_env =
  -- TODO empty list means no extra in scope from GHCi, is this correct?
  liftIO $ lintAxioms logger (initLintConfig dflags []) (text "TcGblEnv axioms") axioms
  where
    axioms = typeEnvCoAxioms (tcg_type_env tcg_env)

-- | This is a mirror of Template Haskell's DocLoc, but the TH names are
-- resolved to GHC names.
data DocLoc = DeclDoc Name
            | ArgDoc Name Int
            | InstDoc Name
            | ModuleDoc
  deriving (Eq, Ord)

-- | The current collection of docs that Template Haskell has built up via
-- putDoc.
type THDocs = Map DocLoc (HsDoc GhcRn)

{- *********************************************************************
*                                                                      *
                          TcM plugins
*                                                                      *
********************************************************************* -}

-- | "run" actions for already-started 'TcM' plugins (meaning that we have
-- initialised them and not yet stopped them).
--
-- Includes typechecker plugins, defaulting plugins, and hole fit plugins.
data TcMPluginsRun = TcMPluginsRun
  { tcmp_solvers    :: [TcPluginSolver]
    -- ^ Running constraint solver plugins.
  , tcmp_rewriters  :: UniqFM TyCon [TcPluginRewriter]
    -- ^ Running type-family rewriting plugins.
  , tcmp_defaulters :: [FillDefaulting]
    -- ^ Running defaulting plugins.
  , tcmp_hole_fits  :: [HoleFitPlugin]
    -- ^ Running hole-fit plugins.
  , tcmp_type_eval  :: [TypeEvalStep]
    -- ^ Running open type-evaluation plugins.
  }

emptyTcMPluginsRun :: TcMPluginsRun
emptyTcMPluginsRun = TcMPluginsRun
  { tcmp_solvers    = []
  , tcmp_rewriters  = emptyUFM
  , tcmp_defaulters = []
  , tcmp_hole_fits  = []
  , tcmp_type_eval  = []
  }

-- | The "post-tc" actions for 'TcM' plugins.
--
-- Includes typechecker, defaulting and hole-fit plugins.
data TcMPluginsPostTc =
  TcMPluginsPostTc
  { tcpt_tc_plugins         :: [TcPluginM ()]
  , tcpt_defaulting_plugins :: [TcPluginM ()]
  , tcpt_hole_fit_plugins   :: [TcM ()]
  }

emptyTcMPluginsPostTc :: TcMPluginsPostTc
emptyTcMPluginsPostTc = TcMPluginsPostTc
  { tcpt_tc_plugins         = []
  , tcpt_defaulting_plugins = []
  , tcpt_hole_fit_plugins   = []
  }

-- | The "shutdown" actions for 'TcM' plugins.
--
-- Includes typechecker, defaulting and type-evaluation plugins.
data TcMPluginsShutdown =
  TcMPluginsShutdown
  { tcps_tc_plugins         :: [IO ()]
  , tcps_defaulting_plugins :: [IO ()]
  , tcps_type_eval_plugins  :: [IO ()]
  }

emptyTcMPluginsShutdown :: TcMPluginsShutdown
emptyTcMPluginsShutdown = TcMPluginsShutdown
  { tcps_tc_plugins         = []
  , tcps_defaulting_plugins = []
  , tcps_type_eval_plugins  = []
  }

-- | Plugins that run in the typechecker.
--
-- May be uninitialised or already stopped.
data TcMPluginsState
  -- | The 'TcM' plugins have not been started.
  = TcMPluginsUninitialised
  -- | The 'TcM' plugins have been initialised and not yet stopped,
  -- or there were no 'TcM' plugins to start with.
  --
  -- We may be in the middle of typechecker, or have finished typechecking
  -- and be in the middle of desugaring.
  | TcMPluginsRunning !RunningTcMPlugins
  -- | There were 'TcM' plugins that were running, but they have been stopped.
  | TcMPluginsStopped

-- | A (possibly empty) collection of 'TcM' plugin @run@, @post-tc@ and
-- @shutdown@ actions.
data RunningTcMPlugins =
  RunningTcMPlugins
    { rtcmp_run      :: TcMPluginsRun
    , rtcmp_post_tc  :: TcMPluginsPostTc
    , rtcmp_shutdown :: TcMPluginsShutdown
    }

emptyRunningTcMPlugins :: RunningTcMPlugins
emptyRunningTcMPlugins =
  RunningTcMPlugins
    emptyTcMPluginsRun
    emptyTcMPluginsPostTc
    emptyTcMPluginsShutdown

tcMPluginsRunActions :: RunningTcMPlugins -> TcMPluginsRun
tcMPluginsRunActions = rtcmp_run
tcMPluginsPostTcActions :: RunningTcMPlugins -> TcMPluginsPostTc
tcMPluginsPostTcActions = rtcmp_post_tc
tcMPluginsShutdownActions :: RunningTcMPlugins -> TcMPluginsShutdown
tcMPluginsShutdownActions = rtcmp_shutdown

-- | Retrieve the 'TcM' plugins from a 'TcMPluginsState'.
--
-- Assumes the plugins (if any) have been already started and not yet stopped.
runningTcMPlugins
   :: HasDebugCallStack
   => TcMPluginsState -> RunningTcMPlugins
runningTcMPlugins = \case
  TcMPluginsUninitialised ->
    pprPanic "TcM plugins have not been started" $
      vcat [ text "If you are a GHC API user, make sure to use an appropriate 'TcMPluginHandling'"
           , text "to ensure that TcM plugins (if any) are initialised before typechecking."
           ]
  TcMPluginsStopped ->
    pprPanic "TcM plugins already stopped" $
      vcat [ text "If you are a GHC API user and want to proceed to desugaring after typechecking,"
           , text "make sure you are not using the 'StartAndStopTcMPlugins' 'TcMPluginHandling',"
           , text "as that stops TcM plugins after typechecking."
           ]
  TcMPluginsRunning plugins -> plugins
