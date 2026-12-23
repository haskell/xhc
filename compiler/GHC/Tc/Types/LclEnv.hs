module GHC.Tc.Types.LclEnv (
    TcLclEnv(..)
  , TcLclCtxt(..)
  , modifyLclCtxt

  , getLclEnvArrowCtxt
  , getLclEnvThBndrs
  , getLclEnvTypeEnv
  , getLclEnvBinderStack
  , getLclEnvPolySigIds
  , getLclEnvSigIds
  , getLclEnvErrCtxt
  , getLclEnvLoc
  , getLclEnvRdrEnv
  , getLclEnvTcLevel
  , getLclEnvTermDepth
  , getLclEnvIdDepths
  , getLclEnvDotLetRhss
  , getLclEnvThLevel
  , setLclEnvTcLevel
  , setLclEnvLoc
  , setLclEnvRdrEnv
  , setLclEnvBinderStack
  , setLclEnvPolySigIds
  , setLclEnvSigIds
  , setLclEnvErrCtxt
  , setLclEnvThLevel
  , setLclEnvTypeEnv
  , modifyLclEnvTcLevel

  , setLclEnvHsCtxt
  , setLclCtxtHsCtxt
  , lclEnvInGeneratedCode

  , addLclEnvErrCtxt

  , ErrCtxtStack
  , ArrowCtxt(..)
  , ThBindEnv
  , TcTypeEnv
  , OpeningKey
  , OpenedPkg(..)
  , AppUnpackEnv(..)
  , AppUnpackState(..)
) where

import GHC.Prelude

import GHC.Tc.Utils.TcType ( TcLevel, TcType, TcTyVar, TermScopeDepth )
import GHC.Tc.Errors.Types ( TcRnMessage )

import GHC.Core.UsageEnv ( UsageEnv )

import GHC.Hs.Expr ( LHsExpr )
import GHC.Hs.Extension ( GhcTc )

import GHC.Types.Name ( Name )
import GHC.Types.Name.Reader ( LocalRdrEnv )
import GHC.Types.Name.Env ( NameEnv )
import Language.Haskell.Syntax.Basic ( FieldLabelString )
import GHC.Types.SrcLoc ( RealSrcSpan )
import GHC.Types.Basic ( TopLevelFlag, TypeOrKind )
import GHC.Types.Var ( EvVar, Id )
import GHC.Types.Var.Env ( VarEnv )
import GHC.Types.Var.Set ( DTyCoVarSet, VarSet )

import GHC.Types.Error ( Messages )

import GHC.Tc.Types.BasicTypes
import GHC.Tc.Types.TH
import GHC.Tc.Types.TcRef
import GHC.Tc.Types.ErrCtxt
import GHC.Tc.Types.Constraint ( WantedConstraints )

import qualified Data.Map.Strict as Map

{-
************************************************************************
*                                                                      *
                The local typechecker environment
*                                                                      *
************************************************************************

Note [The Global-Env/Local-Env story]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
During type checking, we keep in the tcg_type_env
        * All types and classes
        * All Ids derived from types and classes (constructors, selectors)

At the end of type checking, we zonk the local bindings,
and as we do so we add to the tcg_type_env
        * Locally defined top-level Ids

Why?  Because they are now Ids not TcIds.  This final GlobalEnv is
        a) fed back (via the knot) to typechecking the
           unfoldings of interface signatures
        b) used in the ModDetails of this module
-}

data TcLclEnv           -- Changes as we move inside an expression
                        -- Discarded after typecheck/rename; not passed on to desugarer
  = TcLclEnv {
        -- The part that we sometimes restore using `restoreLclEnv`.
        tcl_lcl_ctxt    :: !TcLclCtxt,

        -- These are exactly the parts of TcLclEnv which are not set by `restoreLclEnv`.

        tcl_usage :: TcRef UsageEnv, -- Required multiplicity of bindings is accumulated here.
        tcl_lie  :: TcRef WantedConstraints,    -- Place to accumulate type constraints
        -- Omitted arrows default at their source level. Telescope indices can generalize.
        tcl_kind_arrow_defaults :: Maybe (TcRef [(TcTyVar, TypeOrKind)], TcRef [TcTyVar]),
        tcl_errs :: TcRef (Messages TcRnMessage),     -- Place to accumulate diagnostics
        -- See Note [Read-only final zonking during constraint solving] in GHC.Tc.Zonk.Type.
        tcl_read_only_final_zonk :: !Bool,
        -- See Note [Implicit existential arguments] in GHC.Tc.Gen.App.
        tcl_app_unpack_state :: !(Maybe AppUnpackState)
    }

-- | Lexical key for sharing an unrestricted existential opening across one
-- application spine: either a local package variable @(v, Nothing)@ or a
-- monomorphic unary producer call @(f, Just v)@.
-- See Note [Implicit existential arguments] in GHC.Tc.Gen.App.
type OpeningKey = (Name, Maybe Name)

-- | One opened implicit existential binder or qualified pair recorded for an
-- application spine.
data OpenedPkg
  = OpenedExists
      { oe_witness  :: TcTyVar
      , oe_payload  :: Id
      , oe_pkg_expr :: LHsExpr GhcTc
      }
  | OpenedQualPair
      { oq_ev_var    :: EvVar
      , oq_payload   :: Id
      , oq_schema    :: TcType
      , oq_pair_expr :: LHsExpr GhcTc
      }

-- | Mutable accumulator of packages opened within the active application scope.
data AppUnpackEnv = AppUnpackEnv
  { aue_rev_pkgs        :: [OpenedPkg]
  , aue_keys            :: Map.Map (OpeningKey, Bool) (TcType, Id)
  , aue_pkg_wanted      :: WantedConstraints
  , aue_constrained_tvs :: DTyCoVarSet
  }

-- | Application-scoped state for @L+1@ implicit existential unpacking.
data AppUnpackState = AppUnpackState
  { aus_app_lvl           :: TcLevel
  , aus_can_share         :: Bool
  , aus_under_many        :: Bool
  , aus_in_constrained_ql :: Bool
  , aus_env_ref           :: TcRef AppUnpackEnv
  }


data TcLclCtxt
  = TcLclCtxt {
        tcl_loc         :: RealSrcSpan,     -- Source span
        tcl_in_gen_code :: Bool,            -- Are we type checking a generated expression?
        tcl_err_ctxt    :: ErrCtxtStack,
        tcl_tclvl       :: TcLevel,
        tcl_term_depth  :: !TermScopeDepth,
        tcl_id_depths   :: !(VarEnv TermScopeDepth),
        tcl_funext_host :: !(Maybe Name), -- Signed logical source declaration.
        tcl_logical     :: !Bool, -- In the signature or the body of a logical declaration.
                                  -- See Note [The mode of a declaration] in GHC.Tc.Utils.Monad.
        tcl_lexical_givens :: LexicalGivens, -- Evidence parameters and written premises.
                                            -- See Note [Lexical Givens]
                                            -- in GHC.Tc.Utils.Monad.
        tcl_source_let_views :: VarEnv TcType, -- Candidates for argument selection.
        tcl_dot_let_rhss :: !(NameEnv (Name, [FieldLabelString])),
                                            -- Local unsigned dot-projection let bindings.
                                            -- See Note [Let-bound receivers of a dependent projection]
                                            -- in GHC.Tc.Gen.App.
        tcl_motive_scrutinees :: VarSet,    -- Scrutinees whose names a dependent-case
                                            -- motive rebinds. See Note [Kind-dependent
                                            -- variables of a dependent case]
                                            -- in GHC.Tc.Gen.Match.
        tcl_bndrs       :: TcBinderStack,   -- Used for reporting relevant bindings,
                                            -- and for tidying type
        tcl_poly_sig_ids :: !(NameEnv TcId),
                                            -- Maps a 'tcPolyCheck' monomorphic RHS
                                            -- binder 'Name' to its polymorphic
                                            -- signature 'TcId' for hole fits.
                                            -- See Note [Polymorphic recursion in valid hole fits]
                                            -- in GHC.Tc.Errors.Hole.
        tcl_sig_ids     :: ![(Int, TcId)],  -- Local complete-signature 'TcId's
                                            -- paired with @length tcl_bndrs@ at
                                            -- entry for hole fits.
                                            -- See Note [Polymorphic recursion in valid hole fits]
                                            -- in GHC.Tc.Errors.Hole.

        tcl_rdr :: LocalRdrEnv,         -- Local name envt
                -- Maintained during renaming, of course, but also during
                -- type checking, solely so that when renaming a Template-Haskell
                -- splice we have the right environment for the renamer.
                --
                --   Does *not* include global name envt; may shadow it
                --   Includes both ordinary variables and type variables;
                --   they are kept distinct because tyvar have a different
                --   occurrence constructor (Name.TvOcc)
                -- We still need the unsullied global name env so that
                --   we can look up record field names


        tcl_th_ctxt    :: ThLevel,         -- Template Haskell context
        tcl_th_retained_indices :: [Name], -- See Note [Retained indices in meta hooks]
                                           -- in GHC.Tc.Gen.Splice.
        tcl_th_bndrs   :: ThBindEnv,       -- and binder info
            -- The ThBindEnv records the TH binding level of in-scope Names
            -- defined in this module (not imported)
            -- We can't put this info in the TypeEnv because it's needed
            -- (and extended) in the renamer, for untyped splices

        tcl_arrow_ctxt :: ArrowCtxt,       -- Arrow-notation context

        tcl_env  :: TcTypeEnv    -- The local type environment:
                    -- Ids and TyVars defined in this module
                    -- They move to the TcGbl env during zonkTopDecls
    }

getLclEnvThLevel :: TcLclEnv -> ThLevel
getLclEnvThLevel = tcl_th_ctxt . tcl_lcl_ctxt

setLclEnvThLevel :: ThLevel -> TcLclEnv -> TcLclEnv
setLclEnvThLevel l = modifyLclCtxt (\env -> env { tcl_th_ctxt = l })

getLclEnvThBndrs :: TcLclEnv -> ThBindEnv
getLclEnvThBndrs = tcl_th_bndrs . tcl_lcl_ctxt

getLclEnvDotLetRhss :: TcLclEnv -> NameEnv (Name, [FieldLabelString])
getLclEnvDotLetRhss = tcl_dot_let_rhss . tcl_lcl_ctxt

getLclEnvArrowCtxt :: TcLclEnv -> ArrowCtxt
getLclEnvArrowCtxt = tcl_arrow_ctxt . tcl_lcl_ctxt

getLclEnvTypeEnv :: TcLclEnv -> TcTypeEnv
getLclEnvTypeEnv = tcl_env . tcl_lcl_ctxt

setLclEnvTypeEnv :: TcTypeEnv -> TcLclEnv -> TcLclEnv
setLclEnvTypeEnv ty_env = modifyLclCtxt (\env -> env { tcl_env = ty_env})

setLclEnvTcLevel :: TcLevel -> TcLclEnv -> TcLclEnv
setLclEnvTcLevel lvl = modifyLclCtxt (\env -> env {tcl_tclvl = lvl })

modifyLclEnvTcLevel :: (TcLevel -> TcLevel) -> TcLclEnv -> TcLclEnv
modifyLclEnvTcLevel f = modifyLclCtxt (\env -> env { tcl_tclvl = f (tcl_tclvl env)})

getLclEnvTcLevel :: TcLclEnv -> TcLevel
getLclEnvTcLevel = tcl_tclvl . tcl_lcl_ctxt

getLclEnvTermDepth :: TcLclEnv -> TermScopeDepth
getLclEnvTermDepth = tcl_term_depth . tcl_lcl_ctxt

getLclEnvIdDepths :: TcLclEnv -> VarEnv TermScopeDepth
getLclEnvIdDepths = tcl_id_depths . tcl_lcl_ctxt

setLclEnvLoc :: RealSrcSpan -> TcLclEnv -> TcLclEnv
setLclEnvLoc loc = modifyLclCtxt (\lenv -> lenv { tcl_loc = loc })

getLclEnvLoc :: TcLclEnv -> RealSrcSpan
getLclEnvLoc = tcl_loc . tcl_lcl_ctxt

getLclEnvErrCtxt :: TcLclEnv -> ErrCtxtStack
getLclEnvErrCtxt = tcl_err_ctxt . tcl_lcl_ctxt

setLclEnvErrCtxt :: ErrCtxtStack -> TcLclEnv -> TcLclEnv
setLclEnvErrCtxt ctxt = modifyLclCtxt (\env -> env { tcl_err_ctxt = ctxt })

addLclEnvErrCtxt :: HsCtxt -> TcLclEnv -> TcLclEnv
addLclEnvErrCtxt ec = setLclEnvHsCtxt ec

setLclEnvHsCtxt :: HsCtxt -> TcLclEnv -> TcLclEnv
setLclEnvHsCtxt ec = modifyLclCtxt (setLclCtxtHsCtxt ec)

setLclCtxtHsCtxt :: HsCtxt -> TcLclCtxt -> TcLclCtxt
setLclCtxtHsCtxt ec lclCtxt
  -- Never stack 2 do statement error messages on top of each other
  -- See Part 3 A of Note [Expanding HsDo with XXExprGhcRn] in `GHC.Tc.Gen.Do`
  | StmtErrCtxt{} : ecs <- tcl_err_ctxt lclCtxt
  , StmtErrCtxt{} <- ec
  = lclCtxt { tcl_err_ctxt =  ec : ecs }
  | otherwise
  = lclCtxt { tcl_err_ctxt = ec : tcl_err_ctxt lclCtxt }

lclEnvInGeneratedCode :: TcLclEnv -> Bool
lclEnvInGeneratedCode =  tcl_in_gen_code . tcl_lcl_ctxt

getLclEnvBinderStack :: TcLclEnv -> TcBinderStack
getLclEnvBinderStack = tcl_bndrs . tcl_lcl_ctxt

setLclEnvBinderStack :: TcBinderStack -> TcLclEnv -> TcLclEnv
setLclEnvBinderStack stack = modifyLclCtxt (\env -> env { tcl_bndrs = stack })

getLclEnvPolySigIds :: TcLclEnv -> NameEnv TcId
getLclEnvPolySigIds = tcl_poly_sig_ids . tcl_lcl_ctxt

setLclEnvPolySigIds :: NameEnv TcId -> TcLclEnv -> TcLclEnv
setLclEnvPolySigIds sigs = modifyLclCtxt (\env -> env { tcl_poly_sig_ids = sigs })

getLclEnvSigIds :: TcLclEnv -> [(Int, TcId)]
getLclEnvSigIds = tcl_sig_ids . tcl_lcl_ctxt

setLclEnvSigIds :: [(Int, TcId)] -> TcLclEnv -> TcLclEnv
setLclEnvSigIds sigs = modifyLclCtxt (\env -> env { tcl_sig_ids = sigs })

getLclEnvRdrEnv :: TcLclEnv -> LocalRdrEnv
getLclEnvRdrEnv = tcl_rdr . tcl_lcl_ctxt

setLclEnvRdrEnv :: LocalRdrEnv -> TcLclEnv -> TcLclEnv
setLclEnvRdrEnv rdr_env = modifyLclCtxt (\env -> env { tcl_rdr = rdr_env })

modifyLclCtxt :: (TcLclCtxt -> TcLclCtxt) -> TcLclEnv -> TcLclEnv
modifyLclCtxt upd env =
  let !res = upd (tcl_lcl_ctxt env)
  in env { tcl_lcl_ctxt = res }



type TcTypeEnv = NameEnv TcTyThing

type ThBindEnv = NameEnv (TopLevelFlag, ThLevelIndex)
   -- Domain = all Ids bound in this module (ie not imported)
   -- The TopLevelFlag tells if the binding is syntactically top level.
   -- We need to know this, because the cross-stage persistence story allows
   -- cross-stage at arbitrary types if the Id is bound at top level.
   --
   -- Nota bene: a ThLevel of 'outerLevel' is *not* the same as being
   -- bound at top level!  See Note [Template Haskell levels] in GHC.Tc.Gen.Splice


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
Restore the lexical native Givens as well, so generated evidence applications
cannot capture dictionaries introduced inside the proc.
-}

data ArrowCtxt   -- Note [Escaping the arrow scope]
  = NoArrowCtxt
  | ArrowCtxt LocalRdrEnv (TcRef WantedConstraints) LexicalGivens (VarEnv TcType)
              TermScopeDepth (VarEnv TermScopeDepth)
