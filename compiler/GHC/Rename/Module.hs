{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE MultiWayIf          #-}
{-# LANGUAGE RecursiveDo         #-}
{-# LANGUAGE TypeFamilies        #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns   #-}


{-
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

Main pass of renamer
-}

module GHC.Rename.Module (
        rnSrcDecls, SourceTableUse(..), localFamInstHeads, splitLocalSourceTables,
        earlyDataFamilyDependencies, addTcgDUs, findSplice, rnWarningTxt, rnLWarningTxt
    ) where

import GHC.Prelude hiding ( head )

import {-# SOURCE #-} GHC.Rename.Expr( rnLExpr )
import {-# SOURCE #-} GHC.Rename.Splice ( rnSpliceDecl, rnTopSpliceDecls )

import GHC.Hs
import qualified GHC.Hs.Decls as HsDecls
import GHC.Hs.Decls.Overlap ( OverlapMode(..) )
import GHC.Core.TyCo.Rep ( Type )
import GHC.Types.Var ( DepFunTyFlag(DepFunVisible) )

import GHC.Rename.HsType
import GHC.Rename.Bind
import GHC.Rename.Codata (expandCodata, recordCodataLayouts)
import GHC.Rename.Doc
import GHC.Rename.Env
import GHC.Rename.Utils ( mapFvRn, mapMaybeFvRn
                        , bindLocalNames
                        , checkDupRdrNames, bindLocalNamesFV
                        , warnUnusedTypePatterns, warnPunBindingsAgainst
                        , noNestedForallsContextsErr
                        , addNoNestedForallsContextsErr, checkInferredVars
                        , makeRnValBinds )
import GHC.Rename.Unbound ( notInScopeErr, WhereLooking(WL_Global) )
import GHC.Rename.Names

import GHC.Tc.Errors.Types
import GHC.Tc.TyCl.Build ( newImplicitBinder )
import GHC.Tc.Utils.Env ( isBrackLevel )
import GHC.Tc.Utils.Monad
import GHC.Tc.Types.Origin ( TypedThing(..) )

import GHC.Unit
import GHC.Unit.Module.Warnings
import GHC.Builtin( mkUnboundName )
import GHC.Builtin.KnownKeys
import GHC.Builtin.Modules ( gHC_INTERNAL_TYPENATS )
import GHC.Iface.Env ( lookupOrig )

import GHC.Types.FieldLabel
import GHC.Types.Name.Reader
import GHC.Types.ForeignCall
import GHC.Types.Name
import GHC.Types.Name.Set
import GHC.Types.Name.Env
import GHC.Types.Basic  ( TyConFlavour(..), TypeOrKind(..), NewOrData(..), RuleName, VisArity )
import GHC.Types.GREInfo ( ConLikeInfo(..), ConInfo, mkConInfo, conInfoFields )
import GHC.Types.Hint ( SigLike(..) )
import GHC.Types.SourceText ( SourceText )
import GHC.Types.Unique.Set
import GHC.Types.SrcLoc as SrcLoc

import GHC.Driver.DynFlags
import GHC.Driver.Env ( HscEnv(..), hsc_home_unit )

import GHC.Utils.Misc   ( lengthExceeds )
import GHC.Utils.Panic
import GHC.Utils.Outputable

import GHC.Data.FastString
import GHC.Data.List.SetOps ( findDupsEq, removeDupsOn, equivClasses )
import GHC.Data.Graph.Directed ( SCC, flattenSCC, Node(..)
                               , stronglyConnCompFromEdgedVerticesUniq )
import GHC.Data.OrdList
import qualified GHC.LanguageExtensions as LangExt

import Control.Monad
import Data.Bifunctor ( first )
import Data.Foldable ( toList, for_ )
import qualified Data.IntMap.Lazy as IntMap
import Data.List ( nub, partition )
import Data.List.NonEmpty ( NonEmpty(..), head, nonEmpty )
import Data.Data ( Data, cast, gmapQ, gmapQr, gmapT, typeOf, typeRepTyCon )
import Data.Proxy ( Proxy(..) )
import Data.Typeable ( typeRep )
import qualified Data.Typeable as Typeable ( TyCon )
import Data.Maybe ( isJust, isNothing, fromMaybe, listToMaybe, mapMaybe, maybeToList )
import qualified Data.Set as Set ( difference, fromList, null, toList )

{- | @rnSourceDecl@ "renames" declarations.
It simultaneously performs dependency analysis and precedence parsing.
It also does the following error checks:

* Checks that tyvars are used properly. This includes checking
  for undefined tyvars, and tyvars in contexts that are ambiguous.
  (Some of this checking has now been moved to module @TcMonoType@,
  since we don't have functional dependency information at this point.)

* Checks that all variable occurrences are defined.

* Checks the @(..)@ etc constraints in the export list.

Brings the binders of the group into scope in the appropriate places;
does NOT assume that anything is in scope already
-}
rnSrcDecls :: HsGroup GhcPs -> RnM (TcGblEnv, HsGroup GhcRn)
-- Rename a top-level HsGroup; used for normal source files *and* hs-boot files
rnSrcDecls group = do
  (expanded, layouts, obs_results) <- expandCodata group
  (env, renamed) <- rnSrcDeclsExpanded obs_results expanded
  recordCodataLayouts env renamed layouts
  pure (env, renamed)

rnSrcDeclsExpanded :: [(RdrName, SrcSpan)] -> HsGroup GhcPs -> RnM (TcGblEnv, HsGroup GhcRn)
rnSrcDeclsExpanded obs_results group@(HsGroup { hs_valds   = val_decls,
                            hs_splcds  = splice_decls,
                            hs_tyclds  = tycl_decls,
                            hs_derivds = deriv_decls,
                            hs_fixds   = fix_decls,
                            hs_warnds  = warn_decls,
                            hs_annds   = ann_decls,
                            hs_fords   = foreign_decls,
                            hs_defds   = default_decls,
                            hs_ruleds  = rule_decls,
                            hs_docs    = docs })
 = do {
   -- (A) Process the top-level fixity declarations, creating a mapping from
   --     FastStrings to FixItems. Also checks for duplicates.
   --     See Note [Top-level fixity signatures in an HsGroup] in GHC.Hs.Decls
   local_fix_env <- makeMiniFixityEnv $ hsGroupTopLevelFixitySigs group ;

   -- See Note [Pun binding warnings] in GHC.Rename.Utils.
   warn_puns <- woptM Opt_WarnPunBindings ;
   earlier_pun_scope <- if warn_puns
     then do { level <- getThLevel
             ; interactive <- getIsGHCi
             ; if interactive || isBrackLevel level
               then pure Nothing
               else Just <$> getGlobalRdrEnv }
     else pure Nothing ;

   -- (B) Bring top level binders (and their fixities) into scope,
   --     *except* for the value bindings, which get done in step (D)
   --     with collectHsIdBinders. However *do* include
   --
   --        * Class ops, data constructors, and record fields,
   --          because they do not have value declarations.
   --
   --        * For hs-boot files, include the value signatures
   --          Again, they have no value declarations
   --
   (tc_envs, tc_bndrs) <- getLocalNonValBinders local_fix_env group ;

   restoreEnvs tc_envs $ do {

   failIfErrsM ; -- No point in continuing if (say) we have duplicate declarations

   -- (D1) Bring pattern synonyms into scope.
   --      Need to do this before (D2) because rnTopBindsLHS
   --      looks up those pattern synonyms (#9889)

   dup_fields_ok <- xopt_DuplicateRecordFields <$> getDynFlags ;
   has_sel <- xopt_FieldSelectors <$> getDynFlags ;
   extendPatSynEnv dup_fields_ok has_sel val_decls local_fix_env $ \pat_syn_bndrs -> do {

   -- (D2) Rename the left-hand sides of the value bindings.
   --     This depends on everything from (B) being in scope.
   --     It uses the fixity env from (A) to bind fixities for view patterns.

   -- We need to throw an error on such value bindings when in a boot file.
   is_boot <- tcIsHsBootOrSig ;
   (binds', sigs') <- if is_boot
    then rnTopBindsLHSBoot local_fix_env val_decls
    else rnTopBindsLHS     local_fix_env val_decls ;

   -- Bind the LHSes (and their fixities) in the global rdr environment
   let { id_bndrs = collectHsIdBinders' CollNoDictBinders binds' } ;
                    -- Excludes pattern-synonym binders
                    -- They are already in scope
   traceRn "rnSrcDecls" (ppr id_bndrs) ;
   (gbl_env, lcl_env) <- extendGlobalRdrEnvRn (map (mkLocalVanillaGRE NoParent) id_bndrs) local_fix_env ;
   warnPunBindingsAgainst earlier_pun_scope
     (nonDetEltsUniqSet (tc_bndrs `unionNameSet` mkNameSet (pat_syn_bndrs ++ id_bndrs))) ;
   -- See Note [Ordering local source tables].
   dependent <- xoptM LangExt.DependentTypes ;
   tables <- if dependent then localSourceTableBinders tycl_decls binds' sigs' else pure [] ;
   let { table_names = map snd tables
       ; rdr_env = foldl' extendGlobalRdrEnv (tcg_rdr_env gbl_env)
                     (map (mkLocalVanillaGRE NoParent) table_names) } ;
   obs_result_spans <- restoreEnvs (gbl_env, lcl_env) $
     forM obs_results $ \(obs, sp) -> do {
       obs' <- lookupLocatedTopBndrRnN WL_TermVariable (L (noAnnSrcSpan sp) obs) ;
       pure (unLoc obs', sp) } ;
   let { renamed_env = gbl_env { tcg_rdr_env = rdr_env
                               , tcg_codata_result_spans = extendNameEnvList
                                   (tcg_codata_result_spans gbl_env) obs_result_spans } } ;
   restoreEnvs (renamed_env, lcl_env) $ do {

   -- (E) Rename type and class decls
   --     (note that value LHSes need to be in scope for default methods)
   traceRn "Start rnTyClDecls" (ppr tycl_decls) ;
   (rn_tycl_decls, src_fvs1) <- rnTyClDecls tycl_decls ;

   -- (F) Rename Value declarations right-hand sides
   traceRn "Start rnmono" empty ;
   let { val_bndr_set = mkNameSet id_bndrs `unionNameSet` mkNameSet pat_syn_bndrs } ;
   let { new_lhs = makeRnValBinds noExtField binds' sigs' } ;
   (rn_val_decls@(XValBindsLR (HsVBG rn_binds rn_sigs)), bind_dus) <- if is_boot
     -- The signatures bind the boot names. There are no value bindings.
     then rnTopBindsBoot tc_bndrs new_lhs
     else rnValBindsRHS (TopSigCtxt val_bndr_set) new_lhs ;
   traceRn "finish rnmono" (ppr rn_val_decls) ;

   -- (G) Rename Fixity and deprecations

   -- Rename fixity declarations and error if we try to
   -- fix something from another module (duplicates were checked in (A))
   let { all_bndrs = tc_bndrs `unionNameSet` val_bndr_set } ;
   traceRn "rnSrcDecls fixity" $
     vcat [ text "all_bndrs:" <+> ppr all_bndrs ] ;
   rn_fix_decls <- mapM (mapM (rnSrcFixityDecl (TopSigCtxt all_bndrs)))
                        fix_decls ;

   -- Rename deprec decls;
   -- check for duplicates and ensure that deprecated things are defined locally
   -- at the moment, we don't keep these around past renaming
   rn_decl_warns <- rnSrcWarnDecls all_bndrs warn_decls ;

   -- (H) Rename Everything else

   (rn_rule_decls,    src_fvs2) <- setXOptM LangExt.ScopedTypeVariables $
                                   rnList rnHsRuleDecls rule_decls ;
                           -- Inside RULES, scoped type variables are on
   (rn_foreign_decls, src_fvs3) <- rnList rnHsForeignDecl foreign_decls ;
   (rn_ann_decls,     src_fvs4) <- rnList rnAnnDecl       ann_decls ;
   (rn_default_decls, src_fvs5) <- rnList rnDefaultDecl   default_decls ;
   (rn_deriv_decls,   src_fvs6) <- rnList rnSrcDerivDecl  deriv_decls ;
   (rn_splice_decls,  src_fvs7) <- rnList rnSpliceDecl    splice_decls ;
   rn_docs <- traverse rnLDocDecl docs ;

   -- Update the TcGblEnv with renamed COMPLETE pragmas from the current
   -- module, for pattern irrefutability checking in do notation.
   last_tcg_env0 <- getGblEnv ;
   let { last_tcg_env =
            last_tcg_env0
              { tcg_complete_matches = tcg_complete_matches last_tcg_env0 ++ localCompletePragmas rn_sigs
              , tcg_complete_match_env = tcg_complete_match_env last_tcg_env0 ++ localCompletePragmas rn_sigs }
       } ;
   -- (I) Compute the results and return
   let {rn_group = HsGroup { hs_ext     = noExtField,
                             hs_valds   = rn_val_decls,
                             hs_splcds  = rn_splice_decls,
                             hs_tyclds  = rn_tycl_decls,
                             hs_derivds = rn_deriv_decls,
                             hs_fixds   = rn_fix_decls,
                             hs_warnds  = [], -- warns are returned in the tcg_env
                                             -- (see below) not in the HsGroup
                             hs_fords  = rn_foreign_decls,
                             hs_annds  = rn_ann_decls,
                             hs_defds  = rn_default_decls,
                             hs_ruleds = rn_rule_decls,
                             hs_docs   = rn_docs } ;

        tcf_bndrs = hsTyClForeignBinders rn_tycl_decls rn_foreign_decls ;
        other_def  = (Just (mkNameSet tcf_bndrs), emptyNameSet) ;
        other_fvs  = plusFNs [src_fvs1, src_fvs2, src_fvs3, src_fvs4,
                              src_fvs5, src_fvs6, src_fvs7] ;
                -- It is tiresome to gather the binders from type and class decls

        table_fvs = mkNameEnv [ (b, fvs) | (_, bs) <- rn_binds
                            , L _ FunBind{fun_id = L _ b, fun_ext = fvs} <- bs ] ;
        table_dus = mkDUs [ (unitFN table, extendNameSet (fromMaybe emptyNameSet (lookupNameEnv table_fvs term)) term)
                          | (term, table) <- tables ] ;
        src_dus = unitOL other_def `plusDU` table_dus `plusDU` bind_dus `plusDU` usesOnly other_fvs ;
                -- Instance decls may have occurrences of things bound in bind_dus
                -- so we must put other_fvs last

        final_tcg_env = let tcg_env' = (last_tcg_env `addTcgDUs` src_dus)
                        in -- we return the deprecs in the env, not in the HsGroup above
                        tcg_env' { tcg_warns = insertWarnDecls (tcg_warns tcg_env') rn_decl_warns
                                 , tcg_rdr_env = delListFromOccEnv (tcg_rdr_env tcg_env')
                                                   (map nameOccName table_names) };
       } ;
   traceRn "finish rnSrc" (ppr rn_group) ;
   traceRn "finish Dus" (ppr src_dus ) ;
   return (final_tcg_env, rn_group)
                    }}}}

{- Note [Ordering local source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A value signature and a type declaration in one HsGroup may both use a
source table. For example:

  type Switched = flipBit 'False
  flipBit :: Bool -> Bool
  flipBit False = True
  flipBit True  = False

The renamer introduces a private type name while it renames this group.
This name records a dependency. Remove its GRE before processing exports.
For unused-binding warnings, a use of the private name counts as a use of
the term and its local constructors. Put this edge before the value groups.
A value signature in any of them can depend on the private name.
Use of the private name in a type schedules an early check of the term. The early group
contains its ordinary binding, signature, and any independent data
declarations that its signature needs. All three may follow the use in the
source file. The typechecker checks the term once and creates equations
from checked matches before checking the rest of the group.

A retained operand can use the value without mentioning the table in a type.
For example, atBit (flipBit False) can have the expected type Mark True.
Check independent candidates referenced by other bindings after checking the
group's type declarations and instances, before checking the other values.
At this point an ordinary use can have implicit dependencies on instances.
For example, an imported constructor can require a dictionary. Check the source
rows after solving the group's constraints. If a candidate has no equations,
its ordinary term uses still work. Only a retained use needs the certificate.

A requested candidate can call another requested candidate, as in

  add :: Nat -> Nat -> Nat
  f2 :: Nat -> Nat -> Type
  f2 x y = Fin (Succ (add x y))

The Type-valued RHS of f2 reads add x y as a type, so the table of add must
exist before GHC checks f2. So put into the early group only candidates
that need no other requested candidate. tcSourceValueBinds installs their
tables and then splits the rest of the group again. Each round checks at
least one binding, so the rounds end. All rounds use the simple-function
table of the whole group, so a later round still finds an earlier function
that has no source table. Before this rule, a term use of f2
gave GHC-68947 for add, and an unrelated @-use of f2 removed the error.

The early group cannot depend on the rest of the group. An H98 datatype
with no parameters may refer to itself in a field, as in data Nat = Z | S Nat.
Require each field type to be a single type constructor. A parameterized
datatype may use an ordinary lifted parameter or the datatype applied to
all its parameters in declaration order. For Tree k a, a recursive field
has type Tree k a. These fields have no outside dependencies. A dependency on
another type in this group appears in group_ext. A private source-table
name does not, so exclude it explicitly. The early group gets only the
instances of Note [Instances in early source-table batches]. Keep the other
explicit instances in the regular pass. The early group derives the ready
deriving clauses of its datatypes and saves the other clauses as DerivInfo
for that pass. Deriving can use other instances from the same declaration
group. See Note [Deriving for early source tables] in GHC.Tc.Module. A SPECIALISE pragma can mention arbitrary local types and
values. Keep such bindings in the regular pass.

An independent retained package can also be checked in the early group.
Require a single nullary datatype declaration and a constructor with
one retained binder and at least one ordinary payload field. The result
is the declared datatype. Restrict fields to simple type applications and
references to the retained binder. Reject source table names in this
form. The SCC has no other type declarations or standalone signatures
to schedule. The ordinary checker still checks the constructor and the
source equation.

A worker signature can name a saturated type synonym. GHC.Tc.Module checks
the written applications against the synonym arity. A same-group synonym
can refer to a bare type constructor or one of its own parameters. Follow
the renamed group's dependencies and check the synonym before the worker.
Each prerequisite must be a ready type or another eligible synonym. A
previous group can supply an already checked family-free synonym.

A table such as listCount :: [Bool] -> Nat can refer to itself. Move its
singleton SCC with its original recursion flag. For a list domain the
element type supplies the declaration dependency. In
sourceLength :: forall a. [a] -> Nat, the signature binds a, so only Nat
can add a dependency. Compare the renamed element Name with the binder.
Only schedule a lifted type binder with no further kind dependencies.

A unary list result can use the same element parameter, as in
rev :: [a] -> [a]. Use the domain dependency check for that result.
The row scan recognizes bracket list literals. The typed source checker
still decides whether they desugar directly to constructors and checks
each helper call. See Note [Certifying source equations from Core] in GHC.Tc.Gen.SourceTable.

For nodes :: forall a k. Tree k a -> Size, record Tree separately from
the worker's bound parameters. The order of the forall does not control
the order of the datatype's arguments. Tree can come from an ordinary
import, an earlier declaration group, or the isolated H98 datatype group
described above. Check the written arity against the local declaration
before moving its whole type group, including role annotations. The typed
checker verifies the saturated datatype, constructor fields and kinds.

For a mapper, match the same datatype on both sides. Replacing the
callback's input with its output leaves every other datatype argument in
place. Use the renamed variables in this comparison. The typed check
verifies the same shape before reading the function body.

For a binary function, include both domains in the declaration dependencies.
The source row passes the carried variable unchanged. For example, in
`plus (S n) m = S (plus n m)` the first operand decreases. In
`pow m (S n) = times m (pow m n)` the second operand decreases. Only
fields of the scrutinized pattern can supply the decreasing argument.
A list worker with one element type can also push the head onto the
accumulator while recursing on the tail.
See Note [Certifying source equations from Core] in GHC.Tc.Gen.SourceTable. Check the
recursive operands before constructing an axiom. Return all requested
names so the caller can report an uncertified table at the source binding.

A call to another signed source function introduces a dependency between
the equations. For example, times (S n) m = plus m (times n m) needs plus
before the equations for times. Walk the existing binding SCCs in dependency
order. Admit a singleton only when its other local value dependencies are
already available. Then walk back from the requested functions to collect
their prerequisites. Keep the original SCCs for typechecking. The typed
producer checks the callee's identity and the decrease of each self call.

A constructor result can follow a local let. For example, the result of
@build l r = let out = index l r in Both out (inner out)@ has the same
constructor head as the direct expression. Look through eligible let
bindings when finding that head so both forms get an early table name.
This only schedules the binding. The Core checker checks the bindings
and the constructor fields before it emits an equation. In particular,
it follows a lifted, non-recursive let at each use of the bound variable.

Exclude bindings that contain an expression hole. A binding with a hole
cannot certify a source table, and leaving it in its value binding group
keeps peer signatures in scope at the hole.

A signature with a constraint or a foreach gets no private name, with one
exception: a visible foreach with plain binders on the spine of the
signature, as in

  pick :: foreach (s :: Sort) -> Repl -> Tm s

A plain binder has no braces, no multiplicity, and a written kind whose
head (after expanding local type synonyms) is a type constructor other
than Type, TYPE, Constraint, *, ★, CONSTRAINT, LiftedType, or
UnliftedType. Both 'localSourceTableBinders' and the 'TableInType' branch of
'splitLocalSourceTables' apply this check. The 'TableInTerm' branch excludes
visible-foreach signatures because 'tcSourceValueBindsWithInsts' certifies only
ordinary 'sourceTablesFor' bindings; splitting visible-foreach bindings there
adds sequential typechecking rounds that produce no tables. The typechecker
builds the table of such a function with a required binder.
See Note [Visible foreach owners of indexed tables] in
GHC.Tc.Gen.SourceClosure. An invisible foreach, another binder, and a
foreach inside an argument type keep the rule: the function gets no
private name, and a call in a type stays opaque. A binder of kind Type
scrutinizes a type with a type case, and no table exists for that. When
the typechecker cannot build the table of an eligible function, a call in
a type also stays opaque, as for any other candidate.
-}

-- | Kind-constructor names excluded from the early foreach source-table gate.
-- Functions whose visible foreach binder ranges over types or constraints
-- rather than a data kind cannot receive an early source table.
-- See Note [Ordering local source tables].
isExcludedForEachKindOcc :: OccName -> Bool
isExcludedForEachKindOcc occ =
  occNameString occ `elem`
    ["Type", "TYPE", "Constraint", "*", "\x2605", "CONSTRAINT", "LiftedType", "UnliftedType"]

epAnnTyCon, epTokenTyCon, epUniTokenTyCon, epaLocTyCon, srcSpanTyCon,
  realSrcSpanTyCon, fastStringTyCon, rdrNameTyCon, occNameTyCon, typeTyCon,
  uniqSetTyCon, uniqFmTyCon, epAnnCommentsTyCon, sourceTextTyCon, charTyCon,
  intTyCon, boolTyCon, noExtFieldTyCon, nameTyCon :: Typeable.TyCon
epAnnTyCon         = typeRepTyCon (typeRep (Proxy :: Proxy EpAnn))
epTokenTyCon       = typeRepTyCon (typeRep (Proxy :: Proxy EpToken))
epUniTokenTyCon    = typeRepTyCon (typeRep (Proxy :: Proxy EpUniToken))
epaLocTyCon        = typeRepTyCon (typeRep (Proxy :: Proxy EpaLocation'))
srcSpanTyCon       = typeRepTyCon (typeRep (Proxy :: Proxy SrcSpan))
realSrcSpanTyCon   = typeRepTyCon (typeRep (Proxy :: Proxy RealSrcSpan))
fastStringTyCon    = typeRepTyCon (typeRep (Proxy :: Proxy FastString))
rdrNameTyCon       = typeRepTyCon (typeRep (Proxy :: Proxy RdrName))
occNameTyCon       = typeRepTyCon (typeRep (Proxy :: Proxy OccName))
typeTyCon          = typeRepTyCon (typeRep (Proxy :: Proxy Type))
uniqSetTyCon       = typeRepTyCon (typeRep (Proxy :: Proxy NameSet))
uniqFmTyCon        = typeRepTyCon (typeRep (Proxy :: Proxy (NameEnv ())))
epAnnCommentsTyCon = typeRepTyCon (typeRep (Proxy :: Proxy EpAnnComments))
sourceTextTyCon    = typeRepTyCon (typeRep (Proxy :: Proxy SourceText))
charTyCon          = typeRepTyCon (typeRep (Proxy :: Proxy Char))
intTyCon           = typeRepTyCon (typeRep (Proxy :: Proxy Int))
boolTyCon          = typeRepTyCon (typeRep (Proxy :: Proxy Bool))
noExtFieldTyCon    = typeRepTyCon (typeRep (Proxy :: Proxy NoExtField))
nameTyCon          = typeRepTyCon (typeRep (Proxy :: Proxy Name))

isSkippableAstTyCon :: Typeable.TyCon -> Bool
isSkippableAstTyCon tc =
  tc == epAnnTyCon
  || tc == epTokenTyCon
  || tc == epUniTokenTyCon
  || tc == epaLocTyCon
  || tc == srcSpanTyCon
  || tc == realSrcSpanTyCon
  || tc == fastStringTyCon
  || tc == rdrNameTyCon
  || tc == occNameTyCon
  || tc == typeTyCon
  || tc == uniqSetTyCon
  || tc == uniqFmTyCon
  || tc == epAnnCommentsTyCon
  || tc == sourceTextTyCon
  || tc == charTyCon
  || tc == intTyCon
  || tc == boolTyCon
  || tc == noExtFieldTyCon

-- | Test whether a generic AST node is an annotation, source-location, or
-- non-AST leaf that cannot contain nested expressions, types, or 'Name's.
isSkippableAstLeaf :: Data a => a -> Bool
isSkippableAstLeaf node = isSkippableAstTyCon (typeRepTyCon (typeOf node))

-- | Test whether a generic AST node can be skipped by boolean AST queries
-- that never inspect 'Name' values.
isSkippableQueryLeaf :: Data a => a -> Bool
isSkippableQueryLeaf node =
  let tc = typeRepTyCon (typeOf node)
  in tc == nameTyCon || isSkippableAstTyCon tc

-- | Collect all renamed 'Name's in an AST subtree without descending into
-- annotations, source locations, or inside 'Name' values.
astNamesIn :: Data a => a -> [Name]
astNamesIn root = go root []
  where
    go :: Data d => d -> [Name] -> [Name]
    go node
      | Just (nm :: Name) <- cast node = (nm :)
      | isSkippableAstLeaf node        = id
      | otherwise                      = gmapQr (.) id go node

-- | Allocate private names for signed function bindings and retained record witnesses.
-- Core certification checks constructor coverage and size-change termination after typechecking.
localSourceTableBinders :: [TyClGroup GhcPs] -> [LHsBindLR GhcRn GhcPs] -> [LSig GhcPs] -> RnM [(Name, Name)]
localSourceTableBinders tycl_decls binds sigs = do
  rdr_env <- getGlobalRdrEnv
  let cand_funs =
        [ (n, rows)
        | L _ FunBind{fun_id = L _ n, fun_matches = MG{mg_alts = L _ rows}} <- binds
        , isExternalName n
        , nameOccName n `elemOccSet` eligible_signed
        , not (null rows)
        , all eligible_row rows
        , not (has_ps_splice_or_hole rows) ]
      base_occs = mkOccSet
        [ nameOccName n
        | (n, rows) <- cand_funs
        , nameOccName n `elemOccSet` large_or_ho_signed
          || any row_has_pat_scrutiny rows
          || all row_builds_con rows
          || closure_wrapper_shape rows
          || any row_has_case_or_emb rows ]
      -- Admit zero-case wrappers that apply another local source-table binder.
      close_wrappers known =
        let next = mkOccSet
              [ nameOccName n
              | (n, rows) <- cand_funs
              , not (nameOccName n `elemOccSet` known)
              , all (row_calls_known known n) rows ]
        in if isEmptyOccSet next then known else close_wrappers (known `unionOccSets` next)
      fun_occs = close_wrappers base_occs
      fun_names = [ n | (n, _) <- cand_funs, nameOccName n `elemOccSet` fun_occs ]
      rec_witness_names =
        [ greName gre
        | tg <- tycl_decls
        , L _ DataDecl{tcdLName = L _ tc_rdr,
                       tcdDataDefn = HsDataDefn{dd_cons = DataTypeCons False con_decls@(_ : _)}}
            <- group_tyclds tg
        , Just first_rdr <- [shared_rec_witness con_decls]
        , tc_gre : _ <- [lookupGRE rdr_env (LookupRdrName tc_rdr (RelevantGREsFOS WantNormal))]
        , gre <- lookupGRE rdr_env (LookupRdrName (unLoc first_rdr) (RelevantGREsFOS WantBoth))
        , greParent gre == ParentIs (greName tc_gre)
        , isExternalName (greName gre) ]
  mapM (\n -> (n,) <$> lookupOrig (nameModule n) (mkSourceTableOcc (nameOccName n)))
       (fun_names ++ rec_witness_names)
  where
    shared_rec_witness cons = do
      fields@((first0, _) : others) <- traverse (rec_witness_field . unLoc) cons
      guard (any snd fields && all (\(r, _) -> rdrNameOcc (unLoc r) == rdrNameOcc (unLoc first0)) others)
      pure first0

    rec_witness_field con_decl = do
      (first_rdr, first_spec, rest) <- rec_con_fields con_decl
      let witness_tv = mkRdrUnqual (setOccNameSpace tvName (rdrNameOcc (unLoc first_rdr)))
          retained = any (rec_uses_witness witness_tv) rest
      guard (plain_rec_spec first_spec && (null rest || retained)
             && all (payload_rec_spec . cdrf_spec . unLoc) rest)
      pure (first_rdr, retained)

    rec_con_fields ConDeclH98{con_telescope = [], con_modifiers = [],
                              con_args = RecCon _ (L _ (L _ (HsConDeclRecField _ [L _ (FieldOcc _ first_rdr)] first_spec) : rest))}
      = Just (first_rdr, first_spec, rest)
    rec_con_fields ConDeclGADT{con_g_args = RecConGADT _ (L _ (L _ (HsConDeclRecField _ [L _ (FieldOcc _ first_rdr)] first_spec) : rest))}
      = Just (first_rdr, first_spec, rest)
    rec_con_fields _ = Nothing

    plain_rec_spec CDF{cdf_bang = NoSrcStrict, cdf_unpack = NoSrcUnpack,
                       cdf_multiplicity = HsModifiedFunArr _ [] (HsStandardArr _)} = True
    plain_rec_spec _ = False

    payload_rec_spec CDF{cdf_multiplicity = HsModifiedFunArr _ [] (HsStandardArr _)} = True
    payload_rec_spec _ = False

    rec_uses_witness witness_tv (L _ (HsConDeclRecField _ [_] fld)) =
      ty_uses_scalar_witness witness_tv (cdf_type fld)
    rec_uses_witness _ _ = False

    ty_uses_scalar_witness :: RdrName -> LHsType GhcPs -> Bool
    ty_uses_scalar_witness w ty = case unLoc (ignoreParens ty) of
      HsTyVar _ NotPromoted (L _ rdr) -> rdr == w
      HsAppTy _ f a -> (head_ok f && ty_uses_scalar_witness w f) || ty_uses_scalar_witness w a
      HsAppKindTy _ f k -> (head_ok f && ty_uses_scalar_witness w f) || ty_uses_scalar_witness w k
      t -> gmapQr (||) False any_sub_ty t
      where
        head_ok h = case unLoc (ignoreParens h) of
          HsTyVar _ NotPromoted (L _ rdr) -> rdr /= w
          _ -> True
        any_sub_ty :: Data d => d -> Bool
        any_sub_ty d
          | isSkippableQueryLeaf d = False
          | Just lty <- cast d     = ty_uses_scalar_witness w lty
          | otherwise              = gmapQr (||) False any_sub_ty d

    local_ps_syn_list =
      [ (rdrNameOcc syn, (params, rhs))
      | tg <- tycl_decls
      , L _ SynDecl{tcdLName = L _ syn, tcdTyVars = HsQTvs{hsq_explicit = tvbs}, tcdRhs = rhs}
          <- group_tyclds tg
      , Just params <- [traverse hsLTyVarName tvbs] ]
      where
        hsLTyVarName b = unLoc <$> hsLTyVarLocName b
    local_ps_syns = mkOccEnv local_ps_syn_list

    expand_ps_syn :: Int -> LHsType GhcPs -> LHsType GhcPs
    expand_ps_syn 0 ty = ty
    expand_ps_syn fuel ty
      | null local_ps_syn_list = ty
      | (L _ (HsTyVar _ NotPromoted (L _ syn_rdr)), args) <- split_ty_apps ty
      , Just (params, rhs) <- lookupOccEnv local_ps_syns (rdrNameOcc syn_rdr)
      , length params == length args
      = expand_ps_syn (fuel - 1) (subst_ps_ty (zip params args) rhs)
      | otherwise = ty

    subst_ps_ty :: [(RdrName, LHsType GhcPs)] -> LHsType GhcPs -> LHsType GhcPs
    subst_ps_ty [] node = node
    subst_ps_ty env (L loc (HsTyVar ann NotPromoted (L vloc rdr)))
      | Just replacement <- lookup rdr env = replacement
      | otherwise = L loc (HsTyVar ann NotPromoted (L vloc rdr))
    subst_ps_ty env (L loc t) = L loc (gmapT (gmap_ps env) t)
      where
        gmap_ps :: Data d => [(RdrName, LHsType GhcPs)] -> d -> d
        gmap_ps s d = case cast d of
          Just lty -> fromMaybe d (cast (subst_ps_ty s lty))
          Nothing  -> gmapT (gmap_ps s) d

    split_ty_apps = go []
      where
        go args t = case unLoc (ignoreParens t) of
          HsAppTy _ f a -> go (a : args) f
          HsAppKindTy _ f _ -> go args f
          _ -> (ignoreParens t, args)

    eligible_signed = mkOccSet
      [ rdrNameOcc n
      | L _ (TypeSig _ [] ns wc) <- sigs
      , let body = sig_body (unLoc (hswc_body wc))
      , eligible_ps_sig False body
      , not (has_ps_splice wc)
      , L _ n <- ns ]

    eligible_ps_sig :: Bool -> LHsType GhcPs -> Bool
    eligible_ps_sig seen_arr ty =
      let expanded = expand_ps_syn 4 ty
      in case unLoc (ignoreParens expanded) of
           HsForAllTy{hst_tele = tele, hst_body = body} ->
             not (has_ps_qual_or_foreach tele) && eligible_ps_sig seen_arr body
           -- A visible foreach on the spine.
           -- See Note [Ordering local source tables].
           HsForEachTy{hst_xforeach = x, hst_bndrs = bndrs, hst_body = body}
             | DepFunVisible <- hsForEachVisibility x
             , all plain_ps_foreach_bndr bndrs ->
                 not (has_ps_qual_or_foreach bndrs) && eligible_ps_sig True body
           HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) arg cod ->
             not (has_ps_qual_or_foreach arg) && eligible_ps_sig True cod
           other -> not (has_ps_qual_or_foreach other) &&
                    case other of { HsFunTy{} -> False; _ -> seen_arr }

    -- A plain binder has a data kind, as in (s :: Sort).
    plain_ps_foreach_bndr :: LHsTyVarBndr () GhcPs -> Bool
    plain_ps_foreach_bndr (L _ b) = case splitForEachBndrModifiers b of
      ([], HsBndrKind _ kind) ->
        not (isInferredForEachBndr b) &&
        data_kind_head (fst (split_ty_apps (expand_ps_syn 4 kind)))
      _ -> False

    data_kind_head :: LHsType GhcPs -> Bool
    data_kind_head (L _ (HsTyVar _ NotPromoted (L _ rdr))) =
      isTcOcc occ && not (isExcludedForEachKindOcc occ)
      where occ = rdrNameOcc rdr
    data_kind_head _ = False

    has_ps_qual_or_foreach :: Data a => a -> Bool
    has_ps_qual_or_foreach node
      | isSkippableQueryLeaf node = False
      | Just ty <- (cast node :: Maybe (HsType GhcPs))
      = case ty of
          HsQualTy{}    -> True
          HsForEachTy{} -> True
          _             -> gmapQr (||) False has_ps_qual_or_foreach node
      | otherwise = gmapQr (||) False has_ps_qual_or_foreach node

    has_ps_splice :: Data a => a -> Bool
    has_ps_splice node
      | isSkippableQueryLeaf node = False
      | isJust (cast node :: Maybe (HsTypedSplice GhcPs))
        || isJust (cast node :: Maybe (HsUntypedSplice GhcPs)) = True
      | otherwise = gmapQr (||) False has_ps_splice node

    has_ps_splice_or_hole :: Data a => a -> Bool
    has_ps_splice_or_hole node
      | isSkippableQueryLeaf node = False
      | isJust (cast node :: Maybe (HsTypedSplice GhcPs))
        || isJust (cast node :: Maybe (HsUntypedSplice GhcPs)) = True
      | Just expr <- (cast node :: Maybe (HsExpr GhcPs))
      = case expr of
          HsHole{}          -> True
          HsTypedSplice{}   -> True
          HsUntypedSplice{} -> True
          _                 -> gmapQr (||) False has_ps_splice_or_hole node
      | otherwise = gmapQr (||) False has_ps_splice_or_hole node

    eligible_row :: LMatch GhcPs (LHsExpr GhcPs) -> Bool
    eligible_row (L _ Match{m_pats = L _ pats, m_grhss = GRHSs _ (L _ (GRHS _ [] _) :| []) (L _ local_binds)}) =
      all eligible_pat pats && eligible_local_binds local_binds
    eligible_row _ = False

    eligible_local_binds :: HsLocalBinds GhcPs -> Bool
    eligible_local_binds EmptyLocalBinds{} = True
    eligible_local_binds (HsValBinds _ (ValBinds _ entries)) =
      all (\case L _ FunBind{fun_matches = MG{mg_alts = L _ alts}} -> not (null alts) && all eligible_row alts
                 _ -> False) (val_binds entries)
    eligible_local_binds _ = False

    eligible_pat :: LPat GhcPs -> Bool
    eligible_pat (L _ p) = case p of
      VarPat{} -> True
      WildPat{} -> True
      LitPat{} -> True
      ParPat _ inner -> eligible_pat inner
      SigPat _ inner _ -> eligible_pat inner
      AsPat _ _ inner -> eligible_pat inner
      -- See Note [Redundant bang patterns on constructor patterns] in
      -- GHC.Tc.Gen.SourceTable.
      BangPat _ inner | ps_strict_con_pat inner -> eligible_pat inner
      TuplePat _ fs Boxed -> length fs /= 1 && all eligible_pat fs
      ListPat _ fs -> all eligible_pat fs
      ConPat{pat_args = args} -> all eligible_pat (hsConPatArgs args)
      _ -> False

    ps_strict_con_pat :: LPat GhcPs -> Bool
    ps_strict_con_pat (L _ p) = case p of
      ParPat _ inner   -> ps_strict_con_pat inner
      SigPat _ inner _ -> ps_strict_con_pat inner
      AsPat _ _ inner  -> ps_strict_con_pat inner
      BangPat _ inner  -> ps_strict_con_pat inner
      LitPat{}         -> True
      ListPat{}        -> True
      ConPat{}         -> True
      _                -> False

    large_or_ho_signed = mkOccSet
      [ rdrNameOcc n
      | L _ (TypeSig _ [] ns wc) <- sigs
      , let body = sig_body (unLoc (hswc_body wc))
      , sig_is_large_or_ho False False body
      , not (has_ps_splice wc)
      , L _ n <- ns ]

    sig_is_large_or_ho :: Bool -> Bool -> LHsType GhcPs -> Bool
    sig_is_large_or_ho seen_arr seen_ho ty =
      let expanded = expand_ps_syn 4 ty
      in case unLoc (ignoreParens expanded) of
           HsForAllTy{hst_body = b} -> sig_is_large_or_ho seen_arr seen_ho b
           HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) dom cod ->
             let dom_exp = unLoc (ignoreParens (expand_ps_syn 4 dom))
                 dom_ho  = case dom_exp of
                   HsFunTy{}    -> True
                   HsForAllTy{} -> True
                   _            -> False
             in sig_is_large_or_ho True (seen_ho || dom_ho) cod
           HsStarTy{} -> seen_arr
           HsTyVar _ NotPromoted (L _ rdr) ->
             seen_ho || (seen_arr && occNameString (rdrNameOcc rdr) == "Type")
           _ -> seen_ho

    local_binds_scrutiny :: HsLocalBinds GhcPs -> Bool
    local_binds_scrutiny (HsValBinds _ (ValBinds _ entries)) =
      any (\case L _ FunBind{fun_matches = MG{mg_alts = L _ alts}} -> any row_has_pat_scrutiny alts
                 _ -> False) (val_binds entries)
    local_binds_scrutiny _ = False

    row_has_pat_scrutiny :: LMatch GhcPs (LHsExpr GhcPs) -> Bool
    row_has_pat_scrutiny (L _ Match{m_pats = L _ pats, m_grhss = GRHSs _ _ (L _ local_binds)}) =
      any pat_has_scrutiny pats || local_binds_scrutiny local_binds
      where
        pat_has_scrutiny (L _ p) = case p of
          LitPat{} -> True
          TuplePat _ fs Boxed -> length fs /= 1
          ListPat{} -> True
          ConPat{} -> True
          ParPat _ inner -> pat_has_scrutiny inner
          SigPat _ inner _ -> pat_has_scrutiny inner
          AsPat _ _ inner -> pat_has_scrutiny inner
          BangPat _ inner -> pat_has_scrutiny inner
          _ -> False

    row_has_case_or_emb :: Data a => a -> Bool
    row_has_case_or_emb node
      | isSkippableQueryLeaf node = False
      | Just expr <- (cast node :: Maybe (HsExpr GhcPs))
      = case expr of
          HsCase{}                                 -> True
          HsLam _ LamCase _                        -> True
          HsLam _ LamCases _                       -> True
          HsLam _ _ MG{mg_alts = L _ alts}
            | any row_has_pat_scrutiny alts        -> True
          HsLet _ (L _ locals) _
            | eligible_local_binds locals
            , local_binds_scrutiny locals          -> True
          HsEmbTy{}                                -> True
          _                                        -> gmapQr (||) False row_has_case_or_emb node
      | otherwise = gmapQr (||) False row_has_case_or_emb node

    row_builds_con :: LMatch GhcPs (LHsExpr GhcPs) -> Bool
    row_builds_con (L _ Match{m_grhss = GRHSs _ (L _ (GRHS _ [] rhs) :| []) (L _ EmptyLocalBinds{})}) =
      expr_builds_con rhs
      where
        expr_builds_con e = case unLoc (stripParensLHsExpr e) of
          HsVar _ (L _ rdr) -> isRdrDataCon rdr
          ExplicitTuple _ _ Boxed -> True
          ExplicitList{} -> True
          HsApp _ f _ -> expr_builds_con f
          HsAppType _ f _ -> expr_builds_con f
          HsLet _ (L _ locals) body | eligible_local_binds locals -> expr_builds_con body
          OpApp _ _ (L _ (HsVar _ (L _ rdr))) _ -> isRdrDataCon rdr
          _ -> False
    row_builds_con _ = False

    row_calls_known :: OccSet -> Name -> LMatch GhcPs (LHsExpr GhcPs) -> Bool
    row_calls_known known bndr (L _ Match{m_pats = L _ pats, m_grhss = GRHSs _ (L _ (GRHS _ [] rhs) :| []) (L _ EmptyLocalBinds{})}) =
      expr_calls_known False rhs
      where
        pat_occs = mkOccSet (concatMap collect_pat_vars pats)
        collect_pat_vars (L _ p) = case p of
          VarPat _ (L _ rdr) -> [rdrNameOcc rdr]
          ParPat _ inner -> collect_pat_vars inner
          SigPat _ inner _ -> collect_pat_vars inner
          AsPat _ (L _ rdr) inner -> rdrNameOcc rdr : collect_pat_vars inner
          BangPat _ inner -> collect_pat_vars inner
          TuplePat _ fs _ -> concatMap collect_pat_vars fs
          ListPat _ fs -> concatMap collect_pat_vars fs
          ConPat{pat_args = args} -> concatMap collect_pat_vars (hsConPatArgs args)
          _ -> []
        is_known_callee rdr =
          not (isRdrDataCon rdr)
          && let occ = rdrNameOcc rdr
             in occ /= nameOccName bndr
                && occ `elemOccSet` known
                && not (occ `elemOccSet` pat_occs)
                && case rdr of
                     Unqual _     -> True
                     Qual mod_n _ -> mod_n == moduleName (nameModule bndr)
                     Orig m _     -> m == nameModule bndr
                     Exact _      -> maybe False (\nm -> nameModule_maybe nm == nameModule_maybe bndr)
                                                 (rdrNameExactName_maybe rdr)
        expr_calls_known seen_app e = case unLoc (stripParensLHsExpr e) of
          HsVar _ (L _ rdr) -> seen_app && is_known_callee rdr
          HsApp _ f _ -> expr_calls_known True f
          HsAppType _ f _ -> expr_calls_known True f
          OpApp _ _ op _ -> expr_calls_known True op
          _ -> False
    row_calls_known _ _ _ = False

    closure_wrapper_shape :: [LMatch GhcPs (LHsExpr GhcPs)] -> Bool
    closure_wrapper_shape [L _ Match{m_pats = L _ pats@(_:_:_), m_grhss = GRHSs _ (L _ (GRHS _ [] rhs) :| []) (L _ EmptyLocalBinds{})}]
      | Just pvars <- traverse plain_var_pat pats
      , length (nub pvars) == length pvars
      , (trav, [cb_e, body_e]) <- collect_ps_apps rhs
      , Just trav_rdr <- plain_var_expr trav, not (isRdrDataCon trav_rdr)
      , Just bvar <- plain_var_expr body_e, bvar `elem` pvars
      , (cb_hd, cb_args@(_:_)) <- collect_ps_apps cb_e
      , Just cb_rdr <- plain_var_expr cb_hd, not (isRdrDataCon cb_rdr)
      , Just c_vars <- traverse plain_var_expr cb_args
      , let caps = [v | v <- pvars, v /= bvar]
      = length (nub c_vars) == length c_vars && all (`elem` caps) c_vars
      where
        plain_var_pat (L _ (VarPat _ (L _ v))) = Just v
        plain_var_pat (L _ (ParPat _ p))       = plain_var_pat p
        plain_var_pat _                        = Nothing
        plain_var_expr e = case unLoc (stripParensLHsExpr e) of
          HsVar _ (L _ v) -> Just v
          HsAppType _ f _ -> plain_var_expr f
          _               -> Nothing
        collect_ps_apps = go []
          where
            go as e = case unLoc (stripParensLHsExpr e) of
              HsApp _ f a -> go (a : as) f
              _           -> (e, as)
    closure_wrapper_shape _ = False

-- | Context in which local source-table candidates are scheduled.
-- 'TableInType' carries a predicate validating external 'TyCon' names and
-- a set of external names whose definitions transitively mention a family
-- with a local instance in the current declaration group. It also carries
-- the names whose early data family instances were checked in earlier batches,
-- and whether the solver can stage value functions over those families.
-- See Note [Ordering local source tables].
data SourceTableUse
  = TableInType (Name -> Bool) (NameEnv NameSet) NameSet Bool
  | TableInTerm

-- | Collect the family heads of all standalone and associated type or data
-- family instances in a list of renamed 'TyClGroup's.
-- See Note [Instances in early source-table batches].
localFamInstHeads :: [TyClGroup GhcRn] -> NameSet
localFamInstHeads = mkNameSet . map fst . localFamInstSpecs

-- | Collect each local type or data family instance head paired with the
-- non-empty set of local datatype constructors required in its visible LHS
-- patterns, or 'Nothing' if the instance can fire without any local datatype.
-- See Note [Instances in early source-table batches].
localFamInstSpecs :: [TyClGroup GhcRn] -> [(Name, Maybe NameSet)]
localFamInstSpecs tycls =
  [ (fam, if isEmptyNameSet guards then Nothing else Just guards)
  | tg <- tycls
  , L _ inst <- group_instds tg
  , (fam, pats) <- inst_fam_eqns inst
  , let guards = unionNameSets [ pat_local_guards (8 :: Int) p
                               | HsValArg _ p <- pats ] ]
  where
    local_data_names = mkNameSet
      [ nm
      | tg <- tycls
      , L _ d@DataDecl{tcdDataDefn = HsDataDefn{dd_cons = cons}} <- group_tyclds tg
      , let con_list = case cons of
              NewTypeCon c     -> [c]
              DataTypeCons _ cs -> cs
      , nm <- tcdName d : [ unLoc cn | L _ c <- con_list, cn <- getConNames c ] ]

    local_syn_rhss = mkNameEnv
      [ (syn, (length tvbs, rhs))
      | tg <- tycls
      , [L _ SynDecl{tcdLName = L _ syn, tcdTyVars = HsQTvs{hsq_explicit = tvbs}, tcdRhs = rhs}]
          <- [group_tyclds tg] ]

    inst_fam_eqns :: InstDecl GhcRn -> [(Name, [HsArg GhcRn (LHsType GhcRn) (LHsType GhcRn)])]
    inst_fam_eqns TyFamInstD{tfid_inst = TyFamInstDecl{tfid_eqn = FamEqn{feqn_tycon = L _ fam, feqn_pats = pats}}} =
      [(fam, pats)]
    inst_fam_eqns DataFamInstD{dfid_inst = DataFamInstDecl{dfid_eqn = FamEqn{feqn_tycon = L _ fam, feqn_pats = pats}}} =
      [(fam, pats)]
    inst_fam_eqns ClsInstD{cid_inst = ClsInstDecl{cid_ext = (_, HsNestedGroup{ ng_tyfam_insts = tfis
                                                                             , ng_datafam_insts = dfis })}} =
      [ (fam, pats) | L _ TyFamInstDecl{tfid_eqn = FamEqn{feqn_tycon = L _ fam, feqn_pats = pats}} <- tfis ] ++
      [ (fam, pats) | L _ DataFamInstDecl{dfid_eqn = FamEqn{feqn_tycon = L _ fam, feqn_pats = pats}} <- dfis ]

    syn_app_head (L _ (HsParTy _ t))       = syn_app_head t
    syn_app_head (L _ (HsKindSig _ t _))   = syn_app_head t
    syn_app_head (L _ (HsAppKindTy _ f _)) = syn_app_head f
    syn_app_head (L _ (HsAppTy _ f _))     = let (h, k) = syn_app_head f in (h, k + 1)
    syn_app_head t                         = (t, 0 :: Int)

    pat_local_guards fuel ty
      | fuel > 0
      , (L _ (HsTyVar _ NotPromoted (L _ (WithUserRdr _ syn))), arity) <- syn_app_head ty
      , Just (syn_arity, rhs) <- lookupNameEnv local_syn_rhss syn
      , syn_arity == arity
      = pat_local_guards (fuel - 1) rhs
    pat_local_guards fuel (L _ ty) = case ty of
      HsParTy _ t       -> pat_local_guards fuel t
      HsKindSig _ t _   -> pat_local_guards fuel t
      HsAppKindTy _ f _ -> pat_local_guards fuel f
      HsAppTy _ f a     -> pat_local_guards fuel f `unionNameSet` pat_local_guards fuel a
      HsOpTy _ l op r   -> pat_local_guards fuel l `unionNameSet` pat_local_guards fuel op `unionNameSet` pat_local_guards fuel r
      HsTyVar _ _ (L _ (WithUserRdr _ nm))
        | nm `elemNameSet` local_data_names -> unitNameSet nm
        | otherwise                         -> emptyNameSet
      HsExplicitListTy _ _ ts  -> unionNameSets (map (pat_local_guards fuel) ts)
      HsExplicitTupleTy _ _ ts -> unionNameSets (map (pat_local_guards fuel) ts)
      HsTupleTy _ _ ts         -> unionNameSets (map (pat_local_guards fuel) ts)
      HsListTy _ t             -> pat_local_guards fuel t
      HsSumTy _ ts             -> unionNameSets (map (pat_local_guards fuel) ts)
      _                        -> emptyNameSet

{- Note [Instances in early source-table batches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The TableInType split of splitLocalSourceTables makes an early group B0. GHC
checks B0 before the rest group B1. B0 contains source-table candidates,
their signatures and the type declarations that they need. A candidate can
use a class instance of the same declaration group:

  instance Functor (Vec n) where ...
  vtail :: Vec (S n) x -> Vec n x
  vtail (_ :> xs) = xs
  diagonal :: Vec n (Vec n x) -> Vec n x
  diagonal V0                = V0
  diagonal ((x :> _) :> xss) = x :> diagonal (vtail <$> xss)

If main or an instance method calls diagonal, diagonal goes into B0. Its
body needs Functor (Vec n), so B0 must contain the head of that instance.

* earlyBatchInstance puts a class instance into B0 when each name in its
  head, context and modifiers is a binder of a B0 type declaration or a name
  from outside the declaration group. A local class, a B1 type, a value or a
  pending source table keeps the instance in B1. An instance with associated
  family instances also stays in B1. Each B0 instance gets its own TyClGroup.
  Its group_ext lists the B0 binders that its head uses.

* B0 checks the instance heads, so the values of B0 see the dfuns. B0 does
  not check the methods, because a method can use a value or a type of B1.
  tcTopSrcTablesCont gives the methods to the continuation of the last
  batch. The continuation checks them with withDeferredMethods after the
  values of the last batch. Without a split, GHC checks them at this point
  too.

* B0 does not see the instances of B1, as an earlier module does not see
  the instances of a later module. So B0 can select its instance for a
  constraint where the whole group reports overlapping instances. Without
  overlap modes, each use of the B1 instance at such a type also reports
  overlapping instances, so the program cannot use two instances at one
  type. An OVERLAPPABLE, OVERLAPPING or OVERLAPS mode removes this
  guarantee: B1 can then use its more specific instance at a type where B0
  used the general one. So holdBackOverlappingInstances returns the B0 instances of a class
  to B1 when the class has an instance in B1 and some instance of the class
  has one of these modes. The instance can be local or imported. The
  OverlappingInstances extension counts as such a mode. A derived instance
  that GHC makes in a later batch counts as an instance in B1. An INCOHERENT
  instance does not count: the whole group also ignores it when it does not
  match, and selects it without a check of the other instances when it
  matches.

* GHC synthesizes a FromNatural equation for some Num instances, unless the
  declaration group already has a FromNatural equation for the type. See
  Note [Automatic FromNatural synthesis for certified Num instances] in
  GHC.Tc.TyCl.Instance. B0 does not see the equations of B1. So a Num
  instance stays in B1 when the declaration group has a FromNatural
  equation.

* Type family instances and associated instances stay in B1. A B0
  declaration, source-table candidate, or class instance cannot see those local
  equations. When a local family instance requires one or more local datatype
  constructors in its visible LHS patterns, that equation cannot fire unless
  the transitive references of a B0 item include both the family head (directly
  or through an imported synonym, class, closed family, constructor, or value)
  and all required local constructors. An imported algebraic datatype name
  exposes only its kind, not its constructor types, unless a constructor is
  referenced. When a local family instance has no local datatype constructor on
  its LHS, any item that mentions the family head stays in B1.

* A standalone data family instance can go into B0. It must have
  constructors, and no context, CTYPE pragma or splice. A large
  elimination over the instance needs its constructors before the uses
  of its table:

    data family DF a
    data instance DF Bool = DT | DU Bool
    g :: DF Bool -> Type
    g DT = Int
    g (DU _) = Bool
    pg :: g DT :~: Int

  Such an instance does not block the items that mention its family head.
  An item of B0 that mentions the head takes every such instance of the
  head into B0 (head_insts), together with the declaration of a local
  data family. So no item of B0 sees only some of the local instances of a
  head. Keep all instances of the head in B1 if an instance is ineligible
  or a class instance or deriving declaration depends on the head.
  Follow the dependencies of local type declarations and imported names
  to find those references. An early data instance stays at the position
  of its group, so a later B0 type can use its promoted constructors.
  The source-table certificate of B0 can then match its constructors
  (Note [Data family instance domains in tables] in GHC.Tc.Gen.SourceTable).

  A value function over DF Bool can need a B1 dictionary for a type
  unrelated to DF. For example, a standalone deriving declaration can
  supply Show T to a call to show in the function body. Move such a function
  only when its closure takes every remaining instance into B0 and no local
  defaults remain. Move the owners of attached stock Eq and Show into B0
  too when they are ordinary monomorphic enumeration datatypes. These
  instances need no additional field or superclass instances.

  A later batch can also move explicit standalone stock Eq and Show for
  those datatypes. The owner must still be in the remaining group, and
  the declaration must have no context or overlap annotation. This case
  requires an earlier batch to have checked the value's family instances
  and no other instances to remain. The ordinary deriving pass installs
  the dictionaries before checking the value. The source-table checker
  still checks the value's actual Core for dictionary uses.
  This case uses the ordinary solver and excludes deferred deriving from
  previous batches. Functions with a syntactic Type result retain their
  existing staging rule. B0 class
  instances keep the rule for all local family instances
  ('triggers_any_local_fam'). Keep the family heads and instance binders
  from completed batches, and the names of types that moved with them.

* B0 derives the attached deriving clauses of its types when the clauses
  are ready. See Note [Deriving for early source tables] in GHC.Tc.Module.

The split occurs only with DependentTypes. Other modules keep the stock order
of instance checking.

Tests: NativeTableLocalInstance, NativeTableLocalInstanceVec,
NativeTableLocalInstanceType, NativeTableLocalInstanceOverlap,
NativeTableLocalInstanceIncoherent, NativeTableLocalInstanceFail,
NativeTableLocalInstanceNoDT, DataFamLargeElimLocal, DataFamLargeElimHead,
DataFamLargeElimConflict and DataFamLargeElimLocalFail.
-}

-- | Return the dependencies of a class instance whose head an early
-- source-table batch can check, or 'Nothing' if the instance stays in the
-- rest group. The arguments are the binders of the whole group, the pending
-- source tables of the group, and the binders of the early type groups.
-- See Note [Instances in early source-table batches].
earlyBatchInstance :: NameSet -> (Name -> Bool) -> NameSet -> LInstDecl GhcRn -> Maybe NameSet
earlyBatchInstance group_bndrs pending early_bndrs
  (L _ ClsInstD{cid_inst = ClsInstDecl{ cid_poly_ty = head_ty, cid_modifiers = mods
                                      , cid_ext = (_, HsNestedGroup{ ng_tyfam_insts = []
                                                                   , ng_datafam_insts = [] }) }})
  | all ready names = Just (mkNameSet (filter (`elemNameSet` early_bndrs) names))
  where
    names = astNamesIn (head_ty, mods)
    ready n = n `elemNameSet` early_bndrs || not (n `elemNameSet` group_bndrs || pending n)
earlyBatchInstance _ _ _ _ = Nothing

-- | Is this an instance of the class Num?
-- See Note [Instances in early source-table batches].
isNumInstance :: LInstDecl GhcRn -> Bool
isNumInstance (L _ ClsInstD{cid_inst = ClsInstDecl{cid_poly_ty = head_ty}})
  | Just cls <- getLHsInstDeclClass_maybe head_ty = unLocWithUserRdr cls `hasKey` numClassKey
isNumInstance _ = False

-- | Does this instance declaration give a FromNatural equation, standalone or
-- associated? See Note [Instances in early source-table batches].
isFromNaturalInstance :: LInstDecl GhcRn -> Bool
isFromNaturalInstance (L _ inst) = any from_natural (equations inst)
  where
    equations TyFamInstD{tfid_inst = TyFamInstDecl{tfid_eqn = eqn}} = [eqn]
    equations ClsInstD{cid_inst = ClsInstDecl{cid_ext = (_, HsNestedGroup{ng_tyfam_insts = eqns})}} =
      [ eqn | L _ TyFamInstDecl{tfid_eqn = eqn} <- eqns ]
    equations _ = []
    from_natural FamEqn{feqn_tycon = L _ family} =
      nameOccName family == mkTcOcc "FromNatural"
      && nameModule_maybe family == Just gHC_INTERNAL_TYPENATS

-- | Schedule independent local source functions ahead of dependent consumers
-- using renamed 'FreeNames' and 'TyClGroup' dependencies.
-- See Note [Ordering local source tables].
splitLocalSourceTables :: SourceTableUse -> DefUses -> HsGroup GhcRn
                       -> Maybe ([(Name, Name)], HsGroup GhcRn, HsGroup GhcRn)
splitLocalSourceTables use dus group@HsGroup{hs_valds = vals@(XValBindsLR (HsVBG binds sigs)),
                                         hs_tyclds = tycls}
  | n : _ <- bound_names
  , let tables = case use of { TableInType{} -> allUses dus; TableInTerm -> duDefs dus }
        used = mkOccEnv [ (nameOccName f, f) | f <- nameSetElemsStable tables
                         , nameModule_maybe f == nameModule_maybe n ]
        wanted = [ (b, f) | b <- bound_names
                          , Just f <- [lookupOccEnv used (mkSourceTableOcc (nameOccName b))]
                          , requested b f ]
        wanted_set = mkNameSet (map fst wanted)
        specialised = mkNameSet [ b | L _ s <- sigs, b <- spec_name s ]
        declared = mkOccSet [ nameOccName f | f <- nameSetElemsStable (duDefs dus)
                                            , nameModule_maybe f == nameModule_maybe n ]
        extract_fun_scc fbs = do
          guard (not (null fbs))
          peers <- traverse (\case L _ fb@FunBind{fun_id = L _ b, fun_ext = fvs} -> Just (b, fb, fvs)
                                   _ -> Nothing) fbs
          let scc_peers = mkNameSet [b | (b, _, _) <- peers]
          entries <- forM peers $ \(b, fb, fvs) -> do
            guard (mkSourceTableOcc (nameOccName b) `elemOccSet` declared)
            guard (not (b `elemNameSet` specialised))
            (sig_wc, sig_nms) <- lookup_single_sig b
            let term_deps = (fvs `intersectNameSet` local_values) `minusNameSet` scc_peers
                tbl_deps  = rhs_tbl_vals fvs `minusNameSet` scc_peers
                values    = term_deps `unionNameSet` tbl_deps
            (needed_tycons, closed_refs) <- candidate_types scc_peers b sig_wc sig_nms
                              ((fvs `minusNameSet` local_values) `minusNameSet` rhs_tbl_names fvs)
            guard (not (has_rn_splice_or_hole fb))
            pure (b, scc_peers, needed_tycons, values, term_deps, tbl_deps, closed_refs)
          let combined_vals = unionNameSets [vs | (_, _, _, vs, _, _, _) <- entries]
              combined_t    = unionNameSets [ts | (_, _, _, _, ts, _, _) <- entries]
              combined_ty   = unionNameSets [tys | (_, _, _, _, _, tys, _) <- entries]
              combined_knds = unionNameSets [ks | (_, _, ks, _, _, _, _) <- entries]
              combined_refs = unionNameSets [rs | (_, _, _, _, _, _, rs) <- entries]
          guard (all (\(b, _, _, _, _, _, _) -> not (blocks_owner b combined_refs)) entries)
          pure [(b, scc_peers, combined_knds, combined_vals, combined_t, combined_ty, combined_refs)
               | (b, _, _, _, _, _, _) <- entries]
        extract_patsyn_scc [L _ psb@(PatSynBind _ PSB{psb_id = L _ b, psb_ext = ext, psb_args = args})] = do
          guard (not (is_rec_pat_syn args))
          guard (not (b `elemNameSet` specialised))
          guard (not (has_rn_splice_or_hole psb))
          sig_nms <- lookup_patsyn_sig b
          let fvs       = psb_fvs ext
              scc_peers = unitNameSet b
              term_deps = (fvs `intersectNameSet` local_values) `delFromNameSet` b
              tbl_deps  = rhs_tbl_vals fvs `delFromNameSet` b
              values    = term_deps `unionNameSet` tbl_deps
          (needed_tycons, closed_refs) <- candidate_types_raw scc_peers b sig_nms
                            ((fvs `minusNameSet` local_values) `minusNameSet` rhs_tbl_names fvs)
          guard (not (blocks_owner b closed_refs))
          pure [(b, scc_peers, needed_tycons, values, term_deps, tbl_deps, closed_refs)]
          where
            is_rec_pat_syn RecCon{} = True
            is_rec_pat_syn _        = False
        extract_patsyn_scc _ = Nothing
        candidates = concat [ cands | (_, fbs) <- binds
                                    , Just cands <- [case extract_fun_scc fbs of
                                                       Just c  -> Just c
                                                       Nothing -> extract_patsyn_scc fbs] ]
        candidate_set = mkNameSet [ b | (b, _, _, _, _, _, _) <- candidates ]
        schedule (done, done_refs) (b, _, _, deps, _, _, own_refs)
          | isEmptyNameSet (deps `minusNameSet` done)
          , let trans_refs = unionNameSets (own_refs : mapMaybe (lookupNameEnv done_refs) (nameSetElemsStable deps))
          , not (blocks_owner b trans_refs)
          = (extendNameSet done b, extendNameEnv done_refs b trans_refs)
          | otherwise = (done, done_refs)
        close_ready acc@(done, _) =
          let acc'@(done', _) = foldl' schedule acc candidates
          in if isEmptyNameSet (done' `minusNameSet` done) then done else close_ready acc'
        ready = close_ready (emptyNameSet, emptyNameEnv)
        schedule_wave (done, done_refs) (b, _, _, _, t_deps, ty_deps, own_refs)
          | isEmptyNameSet ty_deps
          , isEmptyNameSet (t_deps `minusNameSet` done)
          , let trans_refs = unionNameSets (own_refs : mapMaybe (lookupNameEnv done_refs) (nameSetElemsStable t_deps))
          , not (blocks_owner b trans_refs)
          = (extendNameSet done b, extendNameEnv done_refs b trans_refs)
          | otherwise = (done, done_refs)
        close_wave acc@(done, _) =
          let acc'@(done', _) = foldl' schedule_wave acc candidates
          in if isEmptyNameSet (done' `minusNameSet` done) then done else close_wave acc'
        wave_ready = close_wave (emptyNameSet, emptyNameEnv)
        non_cand_sigs = [ s | s@(L _ sig) <- sigs, all (not . (`elemNameSet` candidate_set)) (sig_names sig) ]
        non_cand_binds = [ bs | (_, bs) <- binds
                              , not (any (\case L _ FunBind{fun_id = L _ b} -> b `elemNameSet` candidate_set
                                                L _ (PatSynBind _ PSB{psb_id = L _ b}) -> b `elemNameSet` candidate_set
                                                _ -> False) bs) ]
        external_term_uses = unionNameSets
          [ uses | (defs, uses) <- fromOL dus
          , not (maybe False (nameSetAny (\d -> is_source_table_nm d || d `elemNameSet` candidate_set)) defs) ]
        t2t_seeds = case use of
          TableInType{} -> mkNameSet
            [ nm | nm <- nameSetElemsStable
                           (mkNameSet (type_names_in (tycls, non_cand_sigs, non_cand_binds))
                            `unionNameSet` external_term_uses)
                 , nm `elemNameSet` candidate_set
                 , mkSourceTableOcc (nameOccName nm) `elemOccSet` declared
                 , nm `elemNameSet` ready ]
          TableInTerm -> emptyNameSet
  , not (null wanted) || not (isEmptyNameSet t2t_seeds)
  = let include (b, peers, _, deps, _, _, _) rest
          | b `elemNameSet` rest, b `elemNameSet` ready = unionNameSets [peers, deps, rest]
          | otherwise = rest
        close_needed acc =
          let acc' = foldr include acc candidates
          in if isEmptyNameSet (acc' `minusNameSet` acc) then acc else close_needed acc'
        needed = close_needed (wanted_set `unionNameSet` t2t_seeds)
        cand_deps = mkNameEnv [ (b, deps) | (b, _, _, deps, _, _, _) <- candidates ]
        -- See Note [Ordering local source tables].
        needs_no_peer b = maybe True (not . (`intersectsNameSet` needed)) (lookupNameEnv cand_deps b)
        eligible_wave b = case use of
          TableInType{} -> b `elemNameSet` wave_ready
          TableInTerm   -> b `elemNameSet` ready && needs_no_peer b
        early = [ (b, kinds) | (b, _, kinds, _, _, _, _) <- candidates
                             , eligible_wave b, b `elemNameSet` needed ]
        early_names = mkNameSet (map fst early)
        early_types = unionNameSets (map snd early)
        (first_binds, rest_binds) = partition early_bind binds
        early_bind (_, fbs) =
          not (null fbs) && all (\case L _ FunBind{fun_id = L _ b} -> b `elemNameSet` early_names
                                       L _ (PatSynBind _ PSB{psb_id = L _ b}) -> b `elemNameSet` early_names
                                       _ -> False) fbs
        split_sig sig@(L loc (TypeSig ext mods owners tau)) (f_acc, r_acc) =
          case partition ((`elemNameSet` early_names) . unLoc) owners of
            ([], _) -> (f_acc, sig : r_acc)
            (_, []) -> (sig : f_acc, r_acc)
            (before, after) ->
              (L loc (TypeSig ext mods before tau) : f_acc,
               L loc (TypeSig ext mods after tau) : r_acc)
        split_sig sig@(L loc (PatSynSig ext owners tau)) (f_acc, r_acc) =
          case partition ((`elemNameSet` early_names) . unLoc) owners of
            ([], _) -> (f_acc, sig : r_acc)
            (_, []) -> (sig : f_acc, r_acc)
            (before, after) ->
              (L loc (PatSynSig ext before tau) : f_acc,
               L loc (PatSynSig ext after tau) : r_acc)
        split_sig sig@(L _ decl) (f_acc, r_acc)
          | any (`elemNameSet` early_names) (sig_names decl) = (sig : f_acc, r_acc)
          | otherwise = (f_acc, sig : r_acc)
        (first_sigs, rest_sigs) = foldr split_sig ([], []) sigs
        early_ty tg = any ((`elemNameSet` early_types) . tcdName . unLoc) (group_tyclds tg)
        early_type_groups = [tg { group_instds = [] } | tg <- tycls, early_ty tg]
        -- An early data instance stays at the position of its group, so a
        -- later B0 type can use its constructors.
        -- See Note [Instances in early source-table batches].
        early_data_inst inst =
          isJust (data_inst_head inst)
          && nameSetAny (`elemNameSet` early_types) (data_inst_binders inst)
        early_type_groups_with_insts = concat
          [ case (early_ty tg, filter early_data_inst (group_instds tg)) of
              (True, dis)  -> [tg { group_instds = dis }]
              (False, [])  -> []
              (False, dis) -> [ TyClGroup { group_ext = unionNameSets (map data_inst_refs dis)
                                                        `intersectNameSet` local_binders
                                          , group_tyclds = [], group_kisigs = [], group_roles = []
                                          , group_instds = dis } ]
          | tg <- tycls ]
        -- See Note [Instances in early source-table batches].
        early_inst inst
          | has_from_natural, isNumInstance inst = Nothing
          | otherwise = do
              deps <- earlyBatchInstance
                        local_binders
                        is_pending_local_table
                        (mkNameSet (hsTyClForeignBinders early_type_groups [])) inst
              let inst_refs = case inst of
                    L _ ClsInstD{cid_inst = ClsInstDecl{cid_poly_ty = head_ty, cid_modifiers = mods}} ->
                      mkNameSet (names_in (head_ty, mods))
                    _ -> emptyNameSet
                  inst_tg_idxs = [ idx | nm <- nameSetElemsStable inst_refs
                                       , Just idx <- [lookupNameEnv binder_to_tg nm] ]
              (_, _, tg_refs) <- close_movable_tgs inst_tg_idxs
              guard (not (triggers_any_local_fam (expand_ext (inst_refs `unionNameSet` tg_refs))))
              pure deps
        has_from_natural = any isFromNaturalInstance [ inst | tg <- tycls, inst <- group_instds tg ]
        early_instance_groups =
          [ TyClGroup { group_ext = deps, group_tyclds = [], group_kisigs = []
                      , group_roles = [], group_instds = [inst] }
          | tg <- tycls, inst <- group_instds tg, Just deps <- [early_inst inst] ]
        (first_tys, rest_tys) = case use of
          TableInTerm -> partition early_ty tycls
          TableInType{} -> (early_type_groups_with_insts ++ early_instance_groups, mapMaybe rest_ty tycls)
        late_instds tg = filter (\i -> isNothing (early_inst i) && not (early_data_inst i)) (group_instds tg)
        rest_ty tg
          | not (early_ty tg) = if null (group_tyclds tg) && null (late_instds tg)
                                  then Nothing
                                  else Just tg { group_instds = late_instds tg }
          | null (late_instds tg) = Nothing
          | otherwise = Just tg { group_tyclds = [], group_kisigs = [], group_roles = []
                                , group_instds = late_instds tg }
        stage_standalone (b, _, _, _, _, _, refs) =
          b `elemNameSet` early_names && not (type_result b)
          && intersectsNameSet moved_family_deps refs && complete_instance_scope refs
        (first_derivs, rest_derivs)
          | not (null (hs_derivds group)), any stage_standalone candidates = (hs_derivds group, [])
          | otherwise = ([], hs_derivds group)
        first_grp = emptyRnGroup { hs_valds = XValBindsLR (HsVBG first_binds first_sigs)
                                 , hs_tyclds = first_tys, hs_derivds = first_derivs }
        rest_grp  = group { hs_valds = XValBindsLR (HsVBG rest_binds rest_sigs)
                          , hs_tyclds = rest_tys, hs_derivds = rest_derivs }
    in case use of
         TableInTerm | null first_binds -> Nothing
         _ -> Just (wanted, first_grp, rest_grp)
  where
    bound_names = [ b | (_, bs) <- binds, L _ FunBind{fun_id = L _ b} <- bs, isExternalName b ]
    used_names = allUses dus
    requested b f = case use of
      TableInType{} -> True
      TableInTerm -> b `elemNameSet` term_uses && not (f `elemNameSet` used_names)

    term_uses = unionNameSets
      [ maybe uses (uses `minusNameSet`) defs | (defs, uses) <- fromOL dus
      , not (maybe False (nameSetAny (isJust . sourceTableTermOcc . nameOccName)) defs) ]

    local_values     = mkNameSet (collectHsValBinders CollNoDictBinders vals)
    local_val_occs   = mkOccSet [ nameOccName v | v <- nameSetElemsStable local_values ]
    local_val_by_occ = mkOccEnv [ (nameOccName v, v) | v <- nameSetElemsStable local_values ]
    local_binders    = mkNameSet (hsGroupBinders group)

    rhs_tbl_names :: NameSet -> NameSet
    rhs_tbl_names fvs = mkNameSet
      [ nm
      | nm <- nameSetElemsStable fvs
      , is_pending_local_table nm ]

    rhs_tbl_vals :: NameSet -> NameSet
    rhs_tbl_vals fvs = mkNameSet
      [ v
      | nm <- nameSetElemsStable fvs
      , is_pending_local_table nm
      , Just term_occ <- [sourceTableTermOcc (nameOccName nm)]
      , Just v <- [lookupOccEnv local_val_by_occ term_occ] ]

    local_syn_rhss :: NameEnv (Int, LHsType GhcRn)
    local_syn_rhss = mkNameEnv
      [ (syn, (length tvbs, rhs))
      | tg <- tycls
      , [L _ SynDecl{tcdLName = L _ syn, tcdTyVars = HsQTvs{hsq_explicit = tvbs}, tcdRhs = rhs}] <- [group_tyclds tg] ]

    sig_env :: NameEnv [LHsSigWcType GhcRn]
    sig_env = foldl' add_sig emptyNameEnv sigs
      where
        add_sig env (L _ (TypeSig _ [] ns wc)) =
          foldl' (\e (L _ nm) -> extendNameEnv_C (++) e nm [wc]) env ns
        add_sig env _ = env

    patsyn_sig_env :: NameEnv [LHsSigType GhcRn]
    patsyn_sig_env = foldl' add_sig emptyNameEnv sigs
      where
        add_sig env (L _ (PatSynSig _ ns ty)) =
          foldl' (\e (L _ nm) -> extendNameEnv_C (++) e nm [ty]) env ns
        add_sig env _ = env

    lookup_patsyn_sig :: Name -> Maybe [Name]
    lookup_patsyn_sig target =
      case lookupNameEnv patsyn_sig_env target of
        Nothing -> Just []
        Just [sig_ty@(L _ HsSig{sig_body = body})]
          | hsTypeHasNoAnonWildcards body
          , Just sig_nms <- sig_check_and_names (HsWC [] sig_ty)
          -> Just sig_nms
        _ -> Nothing

    lookup_single_sig :: Name -> Maybe (LHsSigWcType GhcRn, [Name])
    lookup_single_sig target =
      case lookupNameEnv sig_env target of
        Just [wc]
          | null (hswc_ext wc)
          , let L _ HsSig{sig_body = body} = hswc_body wc
          , has_std_arrow (4 :: Int) body
          , hsTypeHasNoAnonWildcards body
          , Just sig_nms <- sig_check_and_names wc
          -> Just (wc, sig_nms)
        _ -> Nothing

    -- Check a renamed signature for splices and qualified types while
    -- collecting its 'Name's in a single direct AST walk.
    sig_check_and_names :: LHsSigWcType GhcRn -> Maybe [Name]
    sig_check_and_names (HsWC wcs (L _ HsSig{sig_bndrs = outer, sig_body = body})) = do
      outer_dl <- go_outer outer
      body_dl  <- go_ty body
      pure (wcs ++ outer_dl (body_dl []))
      where
        go_outer HsOuterImplicit{hso_ximplicit = nms} = Just (nms ++)
        go_outer HsOuterExplicit{hso_bndrs = tvbs}    = go_bndrs tvbs
        go_outer other
          | has_rn_splice_or_qual other = Nothing
          | otherwise                   = Just (names_in other ++)

        go_bndrs :: Data flag => [LHsTyVarBndr flag GhcRn] -> Maybe ([Name] -> [Name])
        go_bndrs = foldr (\b acc -> (.) <$> go_bndr b <*> acc) (Just id)

        go_bndr :: Data flag => LHsTyVarBndr flag GhcRn -> Maybe ([Name] -> [Name])
        go_bndr (L _ (HsTvb _ _ bvar bkind)) = do
          let var_dl = case bvar of
                HsBndrVar _ (L _ nm) -> (nm :)
                _                    -> id
          kind_dl <- case bkind of
            HsBndrNoKind _ -> Just id
            HsBndrKind _ k -> go_ty k
          pure (var_dl . kind_dl)

        go_ty :: LHsType GhcRn -> Maybe ([Name] -> [Name])
        go_ty (L _ ty) = case ty of
          HsTyVar _ _ (L _ (WithUserRdr _ nm)) -> Just (nm :)
          HsAppTy _ f a                        -> (.) <$> go_ty f <*> go_ty a
          HsAppKindTy _ f k                    -> (.) <$> go_ty f <*> go_ty k
          HsParTy _ t                          -> go_ty t
          HsFunTy _ (HsModifiedFunArr _ [] _) a b -> (.) <$> go_ty a <*> go_ty b
          HsOpTy _ l op r                      -> (\dl dop dr -> dl . dop . dr) <$> go_ty l <*> go_ty op <*> go_ty r
          HsKindSig _ t k                      -> (.) <$> go_ty t <*> go_ty k
          HsForEachTy _ bndrs b                -> (.) <$> go_bndrs bndrs <*> go_ty b
          HsForAllTy _ HsForAllInvis{hsf_invis_bndrs = bs} b -> (.) <$> go_bndrs bs <*> go_ty b
          HsForAllTy _ HsForAllVis{hsf_vis_bndrs = bs} b     -> (.) <$> go_bndrs bs <*> go_ty b
          HsListTy _ t                         -> go_ty t
          HsTupleTy _ _ ts                     -> foldr (\t acc -> (.) <$> go_ty t <*> acc) (Just id) ts
          HsStarTy{}                           -> Just id
          HsWildCardTy{}                       -> Just id
          HsQualTy{}                           -> Nothing
          HsSpliceTy{}                         -> Nothing
          other
            | has_rn_splice_or_qual other -> Nothing
            | otherwise                   -> Just (names_in other ++)

    has_std_arrow fuel (L _ (HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) _ cod)) = rn_foreach_body_ok fuel cod
    has_std_arrow fuel (L _ (HsParTy _ t)) = has_std_arrow fuel t
    has_std_arrow fuel (L _ HsForAllTy{hst_body = b}) = has_std_arrow fuel b
    -- See Note [Ordering local source tables].
    has_std_arrow fuel (L _ HsForEachTy{hst_xforeach = x, hst_bndrs = bndrs, hst_body = b})
      | TableInType{} <- use
      , DepFunVisible <- hsForEachVisibility x
      , all (plain_rn_foreach_bndr fuel) bndrs
      = rn_foreach_body_ok fuel b
    has_std_arrow fuel ty
      | fuel > 0
      , (L _ (HsTyVar _ NotPromoted (L _ (WithUserRdr _ syn))), n_args) <- syn_head 0 ty
      , Just (arity, rhs) <- lookupNameEnv local_syn_rhss syn
      , arity == n_args
      = has_std_arrow (fuel - 1) rhs
    has_std_arrow _ _ = False

    rn_foreach_body_ok :: Int -> LHsType GhcRn -> Bool
    rn_foreach_body_ok fuel (L _ (HsParTy _ t)) = rn_foreach_body_ok fuel t
    rn_foreach_body_ok fuel (L _ HsForAllTy{hst_body = b}) = rn_foreach_body_ok fuel b
    rn_foreach_body_ok fuel (L _ HsForEachTy{hst_xforeach = x, hst_bndrs = bndrs, hst_body = b}) =
      case (use, hsForEachVisibility x) of
        (TableInType{}, DepFunVisible) -> all (plain_rn_foreach_bndr fuel) bndrs && rn_foreach_body_ok fuel b
        _                              -> False
    rn_foreach_body_ok fuel (L _ (HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) _ cod)) =
      rn_foreach_body_ok fuel cod
    rn_foreach_body_ok _ (L _ HsFunTy{}) = False
    rn_foreach_body_ok fuel ty
      | fuel > 0
      , (L _ (HsTyVar _ NotPromoted (L _ (WithUserRdr _ syn))), n_args) <- syn_head 0 ty
      , Just (arity, rhs) <- lookupNameEnv local_syn_rhss syn
      , arity == n_args
      = rn_foreach_body_ok (fuel - 1) rhs
    rn_foreach_body_ok _ _ = True

    plain_rn_foreach_bndr :: Int -> LHsTyVarBndr () GhcRn -> Bool
    plain_rn_foreach_bndr fuel (L _ b) = case splitForEachBndrModifiers b of
      ([], HsBndrKind _ kind) ->
        not (isInferredForEachBndr b) && rn_data_kind_head fuel kind
      _ -> False

    rn_data_kind_head :: Int -> LHsType GhcRn -> Bool
    rn_data_kind_head fuel ty = case syn_head 0 ty of
      (L _ (HsTyVar _ NotPromoted (L _ (WithUserRdr _ nm))), n_args)
        | fuel > 0
        , Just (arity, rhs) <- lookupNameEnv local_syn_rhss nm
        , arity == n_args
        -> rn_data_kind_head (fuel - 1) rhs
        | otherwise
        -> let occ = nameOccName nm
           in isTcOcc occ && not (isExcludedForEachKindOcc occ)
      _ -> False

    syn_head :: Int -> LHsType GhcRn -> (LHsType GhcRn, Int)
    syn_head k (L _ (HsParTy _ t)) = syn_head k t
    syn_head k (L _ (HsAppTy _ f _)) = syn_head (k + 1) f
    syn_head k (L _ (HsAppKindTy _ f _)) = syn_head k f
    syn_head k t = (t, k)

    -- The class instances of B0 keep the rule for every local instance.
    all_fam_specs :: [(Name, Maybe NameSet)]
    all_fam_specs = localFamInstSpecs tycls

    -- Check eligibility only for a head reached by the scheduler.
    -- See Note [Instances in early source-table batches].
    movable_insts :: NameEnv (Maybe Int)
    movable_insts = mkNameEnv
      [ (fam, select idx fam insts) | (idx, fam, insts) <- data_insts ]
      where
        select idx fam insts
          | not (fam `elemNameSet` late_heads)
          , not (fam `elemNameSet` instance_class_refs)
          , all eligible insts = Just idx
          | otherwise = Nothing

        late_heads = localFamInstHeads
          [ tg { group_instds = filter (isNothing . data_inst_head) (group_instds tg) }
          | tg <- tycls ]

        eligible (inst@(L _ DataFamInstD{dfid_inst = DataFamInstDecl{dfid_eqn = FamEqn{
                      feqn_rhs = HsDataDefn{dd_ctxt = Nothing, dd_cType = Nothing, dd_derivs = []}}}}), bndrs, refs)
          = not (isEmptyNameSet bndrs)
            && not (has_rn_splice_or_qual inst)
            && not (nameSetAny is_pending_local_table refs)
        eligible _ = False

    data_inst_head :: LInstDecl GhcRn -> Maybe Name
    data_inst_head (L _ DataFamInstD{dfid_inst = DataFamInstDecl{dfid_eqn = FamEqn{
                    feqn_tycon = L _ fam}}}) = Just fam
    data_inst_head _ = Nothing

    movable_inst_group :: Name -> Maybe Int
    movable_inst_group fam = join (lookupNameEnv movable_insts fam)

    -- See Note [Instances in early source-table batches].
    instance_class_refs :: NameSet
    instance_class_refs = expand_ext (close emptyNameSet roots)
      where
        roots = names_in (hs_derivds group) ++
          concat [ names_in inst | tg <- tycls, inst <- group_instds tg
                                  , needs_class_instance inst ] ++
          concat [ names_in d | tg <- tycls,
                                d@(L _ DataDecl{tcdDataDefn = HsDataDefn{dd_derivs = _ : _}})
                                  <- group_tyclds tg ]
        needs_class_instance (L _ ClsInstD{}) = True
        needs_class_instance (L _ DataFamInstD{dfid_inst = DataFamInstDecl{dfid_eqn = FamEqn{
                              feqn_rhs = HsDataDefn{dd_derivs = _ : _}}}}) = True
        needs_class_instance _ = False

        refs_of = mkNameEnv $
          [ (b, refs)
          | tg <- tycls
          , let refs = nameSetElemsStable (group_ext tg) ++ names_in (group_tyclds tg, group_kisigs tg)
          , b <- hsTyClForeignBinders [tg { group_instds = [] }] [] ] ++
          [ (b, nameSetElemsStable refs)
          | (_, _, insts) <- data_insts
          , (_, bndrs, refs) <- insts
          , b <- nameSetElemsStable bndrs ]
        close seen [] = seen
        close seen (n : ns)
          | n `elemNameSet` seen = close seen ns
          | otherwise = close (extendNameSet seen n) (fromMaybe [] (lookupNameEnv refs_of n) ++ ns)

    data_inst_binders :: LInstDecl GhcRn -> NameSet
    data_inst_binders inst = mkNameSet (hsTyClForeignBinders
      [TyClGroup { group_ext = emptyNameSet, group_tyclds = [], group_kisigs = []
                 , group_roles = [], group_instds = [inst] }] [])

    data_inst_refs :: LInstDecl GhcRn -> NameSet
    data_inst_refs inst = mkNameSet (names_in inst) `minusNameSet` data_inst_binders inst

    -- Give all standalone instances of one family a single dependency
    -- node. Keep refs lazy so an unused instance needs no AST walk.
    data_insts :: [(Int, Name, [(LInstDecl GhcRn, NameSet, NameSet)])]
    data_insts
      | TableInType{} <- use
      = [ (idx, fam, insts)
        | (idx, fam) <- zip [length tycls ..] (nameSetElemsStable (mkNameSet (map fst instances)))
        , Just insts <- [lookupNameEnv by_head fam] ]
      | otherwise = []
      where
        by_head = extendNameEnvList_C (++) emptyNameEnv instances
        instances =
          [ (fam, [(inst, bndrs, mkNameSet (names_in inst) `minusNameSet` bndrs)])
          | tg <- tycls, inst <- group_instds tg, Just fam <- [data_inst_head inst]
          , let bndrs = data_inst_binders inst ]

    -- The early data instances whose family heads the names mention.
    head_insts :: NameSet -> [Int]
    head_insts = mapMaybe movable_inst_group . nameSetElemsStable . expand_ext

    ext_fam_map :: NameEnv NameSet
    ext_fam_map = case use of
      TableInType _ ext_map _ _ -> ext_map
      TableInTerm           -> emptyNameEnv

    -- Unfiltered RHS free variables per local binder from the renamer's DefUses.
    -- FunBind's fun_ext drops imported names (GHC.Rename.Bind.rnBind), so we
    -- recover imported constructors, pattern synonyms, and values from dus.
    rhs_uses_by_bndr :: NameEnv NameSet
    rhs_uses_by_bndr
      | isEmptyNameEnv ext_fam_map = emptyNameEnv
      | otherwise = foldl' add_du emptyNameEnv (fromOL dus)
      where
        add_du acc (Just defs, uses) =
          foldl' (\m d -> alterNameEnv (Just . maybe uses (`unionNameSet` uses)) m d)
                 acc (nameSetElemsStable defs)
        add_du acc (Nothing, _) = acc

    expand_ext :: NameSet -> NameSet
    expand_ext nms
      | isEmptyNameEnv ext_fam_map = nms
      | otherwise = foldr add_ext nms (nameSetElemsStable nms)
      where
        add_ext nm acc = maybe acc (`unionNameSet` acc) (lookupNameEnv ext_fam_map nm)

    triggers_local_fam :: NameSet -> Bool
    triggers_local_fam = triggers_in (isNothing . movable_inst_group)

    triggers_any_local_fam :: NameSet -> Bool
    triggers_any_local_fam refs =
      triggers_in (const True) refs || intersectsNameSet moved_family_deps refs

    moved_family_deps = case use of
      TableInType _ _ deps _ -> deps
      TableInTerm         -> emptyNameSet

    -- Each of these heads must be pulled into B0 by the owner's dependency
    -- closure. A class instance or type family equation stays in B1.
    -- See Note [Instances in early source-table batches].
    complete_instance_heads :: Maybe [Name]
    complete_instance_heads
      | TableInType _ _ _ True <- use
      , null (hs_defds group)
      , isJust early_deriving_types
      = traverse data_inst_head (concatMap group_instds tycls)
      | otherwise = Nothing

    early_deriving_types = do
      let decls = map unLoc (concatMap group_tyclds tycls)
      attached <- traverse stock_enum
        [ d | d@DataDecl{tcdDataDefn = HsDataDefn{dd_derivs = _ : _}} <- decls ]
      standalone <- traverse standalone_stock_enum (hs_derivds group)
      let enums = mkNameSet (mapMaybe stock_enum decls)
      guard (all (`elemNameSet` enums) standalone)
      indices <- traverse (lookupNameEnv binder_to_tg) (attached ++ standalone)
      (tcs, _, refs) <- close_movable_tgs indices
      pure (tcs, refs)
      where
        stock_enum DataDecl{tcdLName = L _ owner, tcdModifiers = [],
                            tcdTyVars = HsQTvs{hsq_explicit = []},
                            tcdDataDefn = HsDataDefn{dd_ctxt = Nothing,
                              dd_cons = DataTypeCons False cons@(_ : _), dd_derivs = derivs}}
          | all nullary cons, all stock_clause derivs = Just owner
        stock_enum _ = Nothing

        nullary (L _ ConDeclH98{con_ext = Nothing, con_telescope = [], con_modifiers = [],
                                 con_args = PrefixCon _ []}) = True
        nullary _ = False

        stock_clause (L _ HsDerivingClause{deriv_clause_strategy = strategy,
                                           deriv_clause_tys = L _ sigs}) =
          maybe True (stock_strategy . unLoc) strategy
          && all stock_class (case sigs of { DctSingle _ t -> [t]; DctMulti _ ts -> ts })

        stock_strategy StockStrategy{} = True
        stock_strategy _ = False

        standalone_stock_enum (L _ DerivDecl
          { deriv_strategy = Just (L _ StockStrategy{}), deriv_overlap_mode = Nothing
          , deriv_type = HsWC [] (L _ HsSig{sig_bndrs = HsOuterImplicit{hso_ximplicit = []},
                                             sig_body = body}) })
          | HsAppTy _ cls arg <- unLoc (ignoreParens body)
          , stock_head cls
          , HsTyVar _ NotPromoted (L _ (WithUserRdr _ owner)) <- unLoc (ignoreParens arg)
          = Just owner
        standalone_stock_enum _ = Nothing

        stock_class = stock_head . getLHsInstDeclHead

        stock_head ty = case unLoc (ignoreParens ty) of
          HsTyVar _ NotPromoted (L _ (WithUserRdr _ name)) ->
            name `hasKey` eqClassKey || name `hasKey` showClassKey
          _ -> False

    blocks_owner :: Name -> NameSet -> Bool
    blocks_owner owner refs =
      triggers_local_fam refs ||
      (triggers_any_local_fam refs && not (type_result owner || complete_instance_scope refs))

    complete_instance_scope refs = case complete_instance_heads of
      Just heads ->
        all (\fam -> fam `elemNameSet` refs && isJust (movable_inst_group fam)) heads
        && (null (hs_derivds group) || (null heads && intersectsNameSet moved_family_deps refs))
      Nothing -> False

    type_result owner = case lookupNameEnv sig_env owner of
      Just [sig] -> go False (sig_body (unLoc (dropWildCards sig)))
      _          -> False
      where
        go seen (L _ ty) = case ty of
          HsParTy _ body -> go seen body
          HsForAllTy{hst_body = body} -> go seen body
          HsFunTy _ (HsModifiedFunArr _ [] HsStandardArr{}) _ body -> go True body
          HsStarTy{} -> seen
          HsTyVar _ NotPromoted (L _ (WithUserRdr _ name)) ->
            seen && name `hasKey` liftedTypeKindTyConKey
          _ -> False

    triggers_in :: (Name -> Bool) -> NameSet -> Bool
    triggers_in blocked refs = any triggered all_fam_specs
      where
        triggered (fam, req_lcls) = fam `elemNameSet` refs
          && maybe True (nameSetAll (`elemNameSet` refs)) req_lcls
          && blocked fam

    -- Identify movable DataDecl / SynDecl TyClGroups and their transitive local closures.
    local_tycon_names = mkNameSet [tcdName (unLoc d) | tg <- tycls, d <- group_tyclds tg]
    non_movable_binders = mkNameSet
      (collectHsValBinders CollNoDictBinders vals ++
       [ b | tg <- tycls, L _ d <- group_tyclds tg, not (is_data_or_syn d)
           , b <- hsTyClForeignBinders [TyClGroup emptyNameSet [noLocA d] [] [] []] [] ])
      where
        is_data_or_syn DataDecl{tcdModifiers = [], tcdDataDefn = HsDataDefn{dd_ctxt = Nothing}} = True
        is_data_or_syn SynDecl{} = True
        is_data_or_syn FamDecl{tcdFam = FamilyDecl{fdInfo = DataFamily{}, fdLName = L _ fam}} =
          fam `elemNameEnv` movable_insts
        is_data_or_syn _ = False

    tg_info_list =
      [ (idx, tc_nms, all_bndrs, all_refs, direct_ok && ext_ok)
      | (idx, tg) <- zip [0 :: Int ..] tycls
      , let decls = group_tyclds tg
            kisigs = group_kisigs tg
      , not (null decls)
      , let tc_nms    = mkNameSet (map (tcdName . unLoc) decls)
            all_bndrs = mkNameSet (hsTyClForeignBinders [tg { group_instds = [] }] [])
            ast_nms   = mkNameSet (names_in (decls, kisigs))
            decl_fvs  = unionNameSets (group_ext tg : [fvs | L _ DataDecl{tcdDExt = DataDeclRn{tcdFVs = fvs}} <- decls])
            all_refs  = ast_nms `unionNameSet` decl_fvs
            direct_ok = all (eligible_decl . unLoc) decls
                        && not (nameSetAny is_pending_local_table all_refs)
                        && isEmptyNameSet ((all_refs `minusNameSet` all_bndrs) `intersectNameSet` non_movable_binders)
                        && not (triggers_local_fam (expand_ext all_refs))
                        && not (has_rn_splice_or_qual (decls, kisigs))
            ext_ok = ext_tycons_ok all_refs ]
      ++
      [ (idx, bndrs, bndrs, refs, ok)
      | (idx, fam, insts) <- data_insts
      , let bndrs = unionNameSets [ bs | (_, bs, _) <- insts ]
            refs = unionNameSets [ rs | (_, _, rs) <- insts ]
            ok = isJust (movable_inst_group fam)
                 && isEmptyNameSet (refs `intersectNameSet` non_movable_binders)
                 && not (triggers_local_fam (expand_ext refs))
                 && ext_tycons_ok refs ]
      where
        ext_tycons_ok refs = case use of
          TableInTerm -> True
          TableInType ok_ext _ deps _ ->
            all (\nm -> nm `elemNameSet` deps || ok_ext nm)
              [ nm | nm <- nameSetElemsStable refs
                            , isTyConName nm
                            , not (nm `elemNameSet` local_tycon_names) ]
        eligible_decl DataDecl{tcdModifiers = [], tcdDataDefn = HsDataDefn{dd_ctxt = Nothing}} = True
        eligible_decl SynDecl{} = True
        eligible_decl FamDecl{tcdFam = FamilyDecl{fdInfo = DataFamily{}, fdLName = L _ fam}} =
          isJust (movable_inst_group fam)
        eligible_decl _ = False

    binder_to_tg :: NameEnv Int
    binder_to_tg = mkNameEnv
      [ (b, idx)
      | (idx, _, bndrs, _, _) <- tg_info_list
      , b <- nameSetElemsStable bndrs ]

    tg_by_idx :: IntMap.IntMap (NameSet, NameSet, NameSet, [Int], Bool)
    tg_by_idx = IntMap.fromList
      [ (idx, (tc_nms, bndrs, refs, filter (/= idx) deps, ok))
      | (idx, tc_nms, bndrs, refs, ok) <- tg_info_list
      , let deps = mapMaybe (lookupNameEnv binder_to_tg) (nameSetElemsStable refs) ++ head_insts refs ]

    close_movable_tgs :: [Int] -> Maybe (NameSet, NameSet, NameSet)
    close_movable_tgs roots = go [] roots
      where
        go seen [] = do
          infos <- traverse (`IntMap.lookup` tg_by_idx) seen
          pure ( unionNameSets [tcs  | (tcs, _, _, _, _)  <- infos]
               , unionNameSets [bs   | (_, bs, _, _, _)   <- infos]
               , unionNameSets [refs | (_, _, refs, _, _) <- infos] )
        go seen (i : rest)
          | i `elem` seen = go seen rest
          | otherwise = do
              (_, _, _, deps, ok) <- IntMap.lookup i tg_by_idx
              guard ok
              go (i : seen) (deps ++ rest)

    candidate_types :: NameSet -> Name -> LHsSigWcType GhcRn -> [Name] -> NameSet -> Maybe (NameSet, NameSet)
    candidate_types scc_peers owner sig_wc sig_nms non_val_fvs = do
      case use of
        TableInTerm -> do
          let L _ HsSig{sig_bndrs = outer} = dropWildCards sig_wc
          case outer of
            HsOuterImplicit{} -> pure ()
            HsOuterExplicit{hso_matchability = Nothing} -> pure ()
            _ -> Nothing
        TableInType{} -> pure ()
      candidate_types_raw scc_peers owner sig_nms non_val_fvs

    candidate_types_raw :: NameSet -> Name -> [Name] -> NameSet -> Maybe (NameSet, NameSet)
    candidate_types_raw scc_peers owner sig_nms non_val_fvs =
      let peer_tbls = mkOccSet [mkSourceTableOcc (nameOccName p) | p <- nameSetElemsStable scc_peers]
          bad_rhs_tbl nm = is_pending_local_table nm && not (nameOccName nm `elemOccSet` peer_tbls)
          all_refs = mkNameSet sig_nms `unionNameSet` non_val_fvs
      in case use of
        TableInTerm -> do
          guard (not (any (`elemNameSet` local_values) sig_nms))
          guard (not (any is_source_table_nm sig_nms))
          guard (not (nameSetAny bad_rhs_tbl non_val_fvs))
          let root_idxs = [ idx | nm <- nameSetElemsStable all_refs
                                , Just idx <- [lookupNameEnv binder_to_tg nm] ]
          (needed_tcs, allowed_bndrs, tg_refs) <- close_movable_tgs root_idxs
          guard (nameSetAll (`elemNameSet` allowed_bndrs) (all_refs `intersectNameSet` local_binders))
          let body_uses = fromMaybe emptyNameSet (lookupNameEnv rhs_uses_by_bndr owner)
              closed_refs = expand_ext (unionNameSets [all_refs, tg_refs, body_uses])
          guard (not (triggers_local_fam closed_refs))
          pure (needed_tcs, closed_refs)
        TableInType ok_ext _ deps _ -> do
          guard (not (any is_source_table_nm sig_nms))
          guard (not (nameSetAny bad_rhs_tbl non_val_fvs))
          let ext_sig_tcs = [ nm | nm <- sig_nms
                                 , isTyConName nm
                                 , not (nm `elemNameSet` local_tycon_names) ]
              ext_local_vals = [ nm | nm <- nameSetElemsStable non_val_fvs
                                    , isVarName nm
                                    , nameModule_maybe nm == nameModule_maybe owner ]
          guard (all (\nm -> nm `elemNameSet` deps || ok_ext nm) ext_sig_tcs)
          guard (all ok_ext ext_local_vals)
          let body_uses = fromMaybe emptyNameSet (lookupNameEnv rhs_uses_by_bndr owner)
              root_idxs = [ idx | nm <- nameSetElemsStable all_refs
                                , Just idx <- [lookupNameEnv binder_to_tg nm] ]
                          ++ head_insts (all_refs `unionNameSet` body_uses)
          (needed_tcs, allowed_bndrs, tg_refs) <- close_movable_tgs root_idxs
          guard (nameSetAll (`elemNameSet` allowed_bndrs) (all_refs `intersectNameSet` local_binders))
          let closed_refs = expand_ext (unionNameSets [all_refs, tg_refs, body_uses])
          guard (not (blocks_owner owner closed_refs))
          if triggers_any_local_fam closed_refs && not (type_result owner)
            then do
              (deriving_tcs, deriving_refs) <- early_deriving_types
              pure (needed_tcs `unionNameSet` deriving_tcs, closed_refs `unionNameSet` expand_ext deriving_refs)
            else pure (needed_tcs, closed_refs)

    is_source_table_nm :: Name -> Bool
    is_source_table_nm nm = isJust (sourceTableTermOcc (nameOccName nm))

    is_pending_local_table :: Name -> Bool
    is_pending_local_table nm
      | n0 : _ <- bound_names
      , nameModule_maybe nm == nameModule_maybe n0
      , Just term_occ <- sourceTableTermOcc (nameOccName nm)
      = term_occ `elemOccSet` local_val_occs
      | otherwise = False

    type_names_in :: Data a => a -> [Name]
    type_names_in root = go root []
      where
        go :: Data d => d -> [Name] -> [Name]
        go node
          | isSkippableQueryLeaf node = id
          | Just (ty :: LHsType GhcRn) <- cast node = go_names ty
          | otherwise = gmapQr (.) id go node
        go_names :: Data d => d -> [Name] -> [Name]
        go_names node
          | Just (nm :: Name) <- cast node = (nm :)
          | isSkippableAstLeaf node        = id
          | otherwise                      = gmapQr (.) id go_names node

    names_in :: Data a => a -> [Name]
    names_in = astNamesIn

    has_rn_splice_or_hole :: Data a => a -> Bool
    has_rn_splice_or_hole node
      | isSkippableQueryLeaf node = False
      | isJust (cast node :: Maybe (HsTypedSplice GhcRn))
        || isJust (cast node :: Maybe (HsUntypedSplice GhcRn)) = True
      | Just expr <- (cast node :: Maybe (HsExpr GhcRn))
      = case expr of
          HsHole{}          -> True
          HsTypedSplice{}   -> True
          HsUntypedSplice{} -> True
          _                 -> gmapQr (||) False has_rn_splice_or_hole node
      | otherwise = gmapQr (||) False has_rn_splice_or_hole node

    has_rn_splice_or_qual :: Data a => a -> Bool
    has_rn_splice_or_qual node
      | isSkippableQueryLeaf node = False
      | isJust (cast node :: Maybe (HsTypedSplice GhcRn))
        || isJust (cast node :: Maybe (HsUntypedSplice GhcRn)) = True
      | Just (HsQualTy{}) <- (cast node :: Maybe (HsType GhcRn)) = True
      | Just (ConDeclGADT{con_telescope = tele})
          <- (cast node :: Maybe (ConDecl GhcRn))
      , not (null (gadtTelescopeContexts tele))
      = True
      | otherwise = gmapQr (||) False has_rn_splice_or_qual node

    sig_names :: Sig GhcRn -> [Name]
    sig_names (TypeSig _ _ ns _) = map unLoc ns
    sig_names (PatSynSig _ ns _) = map unLoc ns
    sig_names (InlineSig _ (L _ b) _) = [b]
    sig_names (SCCFunSig _ (L _ b) _) = [b]
    sig_names (TerminatingSig _ (L _ b)) = [b]
    sig_names (TotalSig _ (L _ b)) = [b]
    sig_names (PartialSig _ (L _ b)) = [b]
    sig_names (TrustedSig _ (L _ b)) = [b | isValName b]
    sig_names (ProgrammaticSig _ (L _ b)) = [b | isValName b]
    sig_names _ = []

    spec_name :: Sig GhcRn -> [Name]
    spec_name (SpecSig _ (L _ b) _ _) = [b]
    spec_name (SpecSigE b _ _ _) = [b]
    spec_name _ = []
splitLocalSourceTables _ _ _ = Nothing

-- | Keep the dependencies of data family instances that an early batch
-- checked. See Note [Instances in early source-table batches].
earlyDataFamilyDependencies :: [TyClGroup GhcRn] -> NameSet -> NameSet
earlyDataFamilyDependencies tycls previous
  | isEmptyNameSet initial = initial
  | otherwise = close initial
  where
    initial = unionNameSets
      [ previous
      , localFamInstHeads tycls
      , mkNameSet (hsTyClForeignBinders [tg { group_tyclds = [] } | tg <- tycls] []) ]
    dependents =
      [ (refs, hsTyClForeignBinders [tg { group_instds = [] }] [])
      | tg <- tycls, not (null (group_tyclds tg))
      , let refs = group_ext tg `unionNameSet` mkNameSet (astNamesIn (group_tyclds tg, group_kisigs tg)) ]
    add deps (refs, binders)
      | intersectsNameSet refs deps = extendNameSetList deps binders
      | otherwise = deps
    close deps
      | sizeUniqSet deps' == sizeUniqSet deps = deps
      | otherwise = close deps'
      where deps' = foldl' add deps dependents

addTcgDUs :: TcGblEnv -> DefUses -> TcGblEnv
-- This function could be defined lower down in the module hierarchy,
-- but there doesn't seem anywhere very logical to put it.
addTcgDUs tcg_env dus = tcg_env { tcg_dus = tcg_dus tcg_env `plusDU` dus }

rnList :: (a -> RnM (b, FreeNames)) -> [LocatedA a] -> RnM ([LocatedA b], FreeNames)
rnList f xs = mapFvRn (wrapLocFstMA f) xs

{-
*********************************************************
*                                                       *
        Source-code deprecations declarations
*                                                       *
*********************************************************

Check that the deprecated names are defined, are defined locally, and
that there are no duplicate deprecations.

It's only imported deprecations, dealt with in RnIfaces, that we
gather them together.
-}

-- checks that the deprecations are defined locally, and that there are no duplicates
rnSrcWarnDecls :: NameSet -> [LWarnDecls GhcPs] -> RnM (DeclWarnOccNames GhcRn)
rnSrcWarnDecls _ []
  = return []

rnSrcWarnDecls bndr_set decls'
  = do { -- check for duplicates
       ; mapM_ (\ dups -> let ((L loc rdr) :| (lrdr':_)) = fmap snd dups
                          in addErrAt (locA loc) (TcRnDuplicateWarningDecls lrdr' rdr))
               warn_rdr_dups
       ; pairs_s <- mapM (addLocM rn_deprec) decls
       ; return $ concat pairs_s }
 where
   decls = concatMap (wd_warnings . unLoc) decls'

   sig_ctxt = TopSigCtxt bndr_set

   rn_deprec w@(Warning _ ns_spec rdr_names txt)
       -- ensures that the names are defined locally
     = do { names <- concatMapM (lookupLocalTcNames sig_ctxt SigLikeDeprecation ns_spec . unLoc)
                                rdr_names
          ; unlessXOptM LangExt.ExplicitNamespaces $
            case ns_spec of
              NoNamespaceSpecifier{} -> return ()
              _ -> addErr (TcRnNamespacedWarningPragmaWithoutFlag w)
          ; txt' <- rnWarningTxt txt
          ; return [(nameOccName nm, txt') | (_, nm) <- names] }
  -- Use the OccName from the Name we looked up, rather than from the RdrName,
  -- as we might hit multiple different NameSpaces when looking up
  -- (e.g. deprecating both a variable and a record field).

   warn_rdr_dups = find_dup_warning_names
                   $ concatMap (\(L _ (Warning _ ns_spec ns _)) -> (ns_spec,) <$> ns) decls

   find_dup_warning_names :: [(NamespaceSpecifier GhcPs, LocatedN RdrName)] -> [NonEmpty (NamespaceSpecifier GhcPs, LocatedN RdrName)]
   find_dup_warning_names = findDupsEq (\ (spec1, x) -> \ (spec2, y) ->
                              overlappingNamespaceSpecifiers spec1 spec2 &&
                              rdrNameOcc (unLoc x) == rdrNameOcc (unLoc y))

rnWarningTxt :: WarningTxt GhcPs -> RnM (WarningTxt GhcRn)
rnWarningTxt (WarningTxt st mb_cat wst) = do
  mb_cat' <- case mb_cat of
    Nothing -> pure Nothing
    Just (L x (InWarningCategory y (L loc cat))) -> do
      unless (validWarningCategory cat) $
        addErrAt (locA loc) (TcRnInvalidWarningCategory cat)
      pure . Just $ L x (InWarningCategory y (L loc cat))
  wst' <- traverse (traverse rnHsDocIdentifiersOnly) wst
  pure . WarningTxt st mb_cat' $ fmap rnWithHsDocIdentifiers <$> wst'

rnWarningTxt (DeprecatedTxt st wst) = do
  wst' <- traverse (traverse rnHsDocIdentifiersOnly) wst
  pure . DeprecatedTxt st $ fmap rnWithHsDocIdentifiers <$> wst'

rnWithHsDocIdentifiers ::
  WithHsDocIdentifiers (StringLiteral GhcPs) GhcRn ->
  WithHsDocIdentifiers (StringLiteral GhcRn) GhcRn
rnWithHsDocIdentifiers ids = WithHsDocIdentifiers
  { hsDocString      = rnStringLit $ hsDocString ids
  , hsDocIdentifiers = hsDocIdentifiers ids
  }

rnLWarningTxt :: LWarningTxt GhcPs -> RnM (LWarningTxt GhcRn)
rnLWarningTxt (L loc warn) = L loc <$> rnWarningTxt warn

-- look for duplicates among the OccNames;
-- we check that the names are defined above
-- invt: the lists returned by findDupsEq always have at least two elements

{-
*********************************************************
*                                                      *
\subsection{Annotation declarations}
*                                                      *
*********************************************************
-}

rnAnnDecl :: AnnDecl GhcPs -> RnM (AnnDecl GhcRn, FreeNames)
rnAnnDecl ann@(HsAnnotation (_, s) provenance expr)
  = addErrCtxt (AnnCtxt ann) $
    do { (provenance', provenance_fvs) <- rnAnnProvenance provenance
       ; cur_level <- getThLevel
       ; (expr', expr_fvs) <- setThLevel (Splice Untyped cur_level) $
                              rnLExpr expr
       ; return (HsAnnotation (noAnn, s) provenance' expr',
                 provenance_fvs `plusFN` expr_fvs) }

rnAnnProvenance :: AnnProvenance GhcPs
                -> RnM (AnnProvenance GhcRn, FreeNames)
rnAnnProvenance provenance = do
    provenance' <- case provenance of
      ValueAnnProvenance n -> ValueAnnProvenance
                          <$> lookupLocatedTopBndrRnN WL_Term n
      TypeAnnProvenance n  -> TypeAnnProvenance
                          <$> lookupLocatedTopBndrRnN WL_Type n
      ModuleAnnProvenance  -> return ModuleAnnProvenance
    return (provenance', maybe emptyFNs unitFN (annProvenanceName_maybe provenance'))

{-
*********************************************************
*                                                      *
\subsection{Default declarations}
*                                                      *
*********************************************************
-}

rnDefaultDecl :: DefaultDecl GhcPs -> RnM (DefaultDecl GhcRn, FreeNames)
rnDefaultDecl (DefaultDecl _ mods mb_cls tys)
  = do {
       ; mb_cls' <- traverse (traverse $ lookupOccRn WL_TyCon) mb_cls
       ; (tys', ty_fvs) <- rnLHsTypes doc_str tys
       ; (mods', mods_fvs) <- rnModifiersContextAndWarn doc_str mods
       ; return (DefaultDecl noExtField mods' mb_cls' tys', ty_fvs `plusFN` mods_fvs) }
  where
    doc_str = DefaultDeclCtx

{-
*********************************************************
*                                                      *
\subsection{Foreign declarations}
*                                                      *
*********************************************************
-}

rnHsForeignDecl :: ForeignDecl GhcPs -> RnM (ForeignDecl GhcRn, FreeNames)
rnHsForeignDecl (ForeignImport { fd_name = name, fd_sig_ty = ty, fd_fi = spec, fd_modifiers = modifiers })
  = do { topEnv :: HscEnv <- getTopEnv
       ; name' <- lookupLocatedTopBndrRnN WL_TermVariable name
       ; let ctxt = ForeignDeclCtx name
       ; (ty', fvs) <- rnHsSigType ctxt TypeLevel ty

        -- Mark any PackageTarget style imports as coming from the current package
       ; let home_unit = hsc_home_unit topEnv
             spec'  = patchForeignImport (homeUnitAsUnit home_unit) spec

       ; (modifiers', mods_fvs) <- rnModifiersContext ctxt modifiers

       ; return (ForeignImport { fd_i_ext = noExtField
                               , fd_name = name', fd_sig_ty = ty'
                               , fd_fi = spec', fd_modifiers = modifiers' }
                , fvs `plusFN` mods_fvs) }

rnHsForeignDecl (ForeignExport { fd_name = name, fd_sig_ty = ty, fd_fe = spec, fd_modifiers = modifiers })
  = do { name' <- lookupLocatedOccRn WL_TermVariable name
       ; let ctxt = ForeignDeclCtx name
       ; (ty', fvs) <- rnHsSigType (ForeignDeclCtx name) TypeLevel ty
       ; (modifiers', mods_fvs) <- rnModifiersContext ctxt modifiers
       ; return (ForeignExport { fd_e_ext = noExtField
                               , fd_name = name', fd_sig_ty = ty'
                               , fd_fe = (\(CExport x c) -> CExport x c) spec
                               , fd_modifiers = modifiers' }
                , fvs `plusFN` mods_fvs `addOneFN` unLoc name') }
        -- NB: a foreign export is an *occurrence site* for name, so
        --     we add it to the free-variable list.  It might, for example,
        --     be imported from another module

-- | For Windows DLLs we need to know what packages imported symbols are from
--      to generate correct calls. Imported symbols are tagged with the current
--      package, so if they get inlined across a package boundary we'll still
--      know where they're from.
--
patchForeignImport :: Unit -> (ForeignImport GhcPs) -> (ForeignImport GhcRn)
patchForeignImport unit (CImport ext cconv safety fs spec)
        = CImport ext cconv safety (renameHeader <$> fs) (patchCImportSpec unit spec)

patchCImportSpec :: Unit -> CImportSpec GhcPs -> CImportSpec GhcRn
patchCImportSpec unit = \case
    CFunction callTarget -> CFunction $ patchCCallTarget unit callTarget
    CLabel    cLabel     -> CLabel cLabel
    CWrapper             -> CWrapper

patchCCallTarget :: Unit -> CCallTarget GhcPs -> CCallTarget GhcRn
patchCCallTarget unit = \case
    DynamicTarget x -> DynamicTarget x
    StaticTarget sTxt label targetKind ->
      let ext = StaticTargetGhc
            { staticTargetLabel = sTxt
            , staticTargetUnit  = TargetIsInThat unit
            }
      in  StaticTarget ext label targetKind

{-
*********************************************************
*                                                      *
\subsection{Instance declarations}
*                                                      *
*********************************************************
-}

rnSrcInstDecl :: InstDecl GhcPs -> RnM (InstDecl GhcRn, FreeNames)
rnSrcInstDecl (TyFamInstD { tfid_inst = tfi })
  = do { (tfi', fvs) <- rnTyFamInstDecl (NonAssocTyFamEqn NotClosedTyFam) tfi
       ; return (TyFamInstD { tfid_ext = noExtField, tfid_inst = tfi' }, fvs) }

rnSrcInstDecl (DataFamInstD { dfid_inst = dfi })
  = do { (dfi', fvs) <- rnDataFamInstDecl (NonAssocTyFamEqn NotClosedTyFam) dfi
       ; return (DataFamInstD { dfid_ext = noExtField, dfid_inst = dfi' }, fvs) }

rnSrcInstDecl (ClsInstD { cid_inst = cid })
  = do { traceRn "rnSrcIstDecl {" (ppr cid)
       ; (cid', fvs) <- rnClsInstDecl cid
       ; traceRn "rnSrcIstDecl end }" empty
       ; return (ClsInstD { cid_d_ext = noExtField, cid_inst = cid' }, fvs) }

-- | Warn and error for non-canonical typeclass instance declarations
--
-- A "non-canonical" instance definition can occur for instances of a
-- class which redundantly defines an operation its superclass
-- provides as well (c.f. `return`/`pure`). In such cases, a canonical
-- instance is one where the subclass inherits its method
-- implementation from its superclass instance (usually the subclass
-- has a default method implementation to that effect). Consequently,
-- a non-canonical instance occurs when this is not the case.
--
-- See also descriptions of 'checkCanonicalMonadInstances' and
-- 'checkCanonicalMonoidInstances'
checkCanonicalInstances :: Name -> LHsSigType GhcRn -> LHsBinds GhcRn -> RnM ()
checkCanonicalInstances cls poly_ty mbinds = do
    checkCanonicalMonadInstances
    checkCanonicalMonoidInstances
  where
    -- Raise errors or warnings for non-canonical 'Applicative'/'Monad' 'pure'/'return',
    -- and warn for non-canonical '(>>)' declarations. Specifically, the
    -- following conditions are verified:
    --
    -- In 'Monad' instances declarations:
    --
    --  * Warn if @return = pure@, error if return is otherwise overridden
    --  * If '(>>)' is overridden it must be canonical (i.e. @(>>) = (*>)@)
    --
    -- In 'Applicative' instance declarations:
    --
    --  * Error if 'pure' is defined backwards (i.e. @pure = return@).
    --  * Warn if '(*>)' is defined backwards (i.e. @(*>) = (>>)@).
    --
    checkCanonicalMonadInstances
      | cls `hasKnownKey` applicativeClassKey =
          forM_ mbinds $ \(L loc mbind) -> setSrcSpanA loc $
              case mbind of
                  FunBind { fun_id = L _ name
                          , fun_matches = mg }
                      | name `hasKnownKey` pureAClassOpKey
                      , isAliasMG mg returnMClassOpKey
                      -> addErrNonCanonicalMonad NonCanonical_Pure

                      | name `hasKnownKey` thenAClassOpKey
                      , isAliasMG mg thenMClassOpKey
                      -> whenWOptM Opt_WarnNonCanonicalMonadInstances $
                          addWarnNonCanonicalMonad NonCanonical_ThenA

                  _ -> return ()

      | cls `hasKnownKey` monadClassKey =
          forM_ mbinds $ \(L loc mbind) -> setSrcSpanA loc $
              case mbind of
                  FunBind { fun_id = L _ name
                          , fun_matches = mg }
                      | name `hasKey` returnMClassOpKey
                      ->
                        if isAliasMG mg pureAClassOpKey then
                          redundantCanonicalMethod Canonical_Return
                        else
                          addErrNonCanonicalMonad NonCanonical_Return

                      -- we currently always allow canonical `(>>)` definitions
                      -- and just warn on non-canonical definitions
                      | name `hasKey` thenMClassOpKey
                      , not (isAliasMG mg thenAClassOpKey)
                      -> whenWOptM Opt_WarnNonCanonicalMonadInstances $
                          addWarnNonCanonicalMonad NonCanonical_ThenM

                  _ -> return ()

      | otherwise = return ()

    -- Raise errors or warnings for non-canonical 'Semigroup'/'Monoid' '(<>)'/'mappend'
    -- declarations. Specifically, the following conditions are verified:
    --
    -- In 'Monoid' instances declarations:
    --
    --  * Warn if @mappend = (<>)@, error if 'mappend' is otherwise overridden
    --
    -- In 'Semigroup' instance declarations:
    --
    --  * Error if '(<>)' is defined backwards (i.e. @(<>) = mappend@).
    --
    checkCanonicalMonoidInstances
      | cls `hasKnownKey`semigroupClassKey =
          forM_ mbinds $ \(L loc mbind) -> setSrcSpanA loc $
              case mbind of
                  FunBind { fun_id      = L _ name
                          , fun_matches = mg }
                      | name `hasKnownKey` sappendClassOpKey
                      , isAliasMG mg mappendClassOpKey
                      -> addErrNonCanonicalMonoid NonCanonical_Sappend

                  _ -> return ()

      | cls `hasKnownKey` monoidClassKey =
          forM_ mbinds $ \(L loc mbind) -> setSrcSpanA loc $
              case mbind of
                  FunBind { fun_id = L _ name
                          , fun_matches = mg }
                      | name `hasKnownKey` mappendClassOpKey
                      ->
                        if isAliasMG mg sappendClassOpKey then
                          redundantCanonicalMethod Canonical_Mappend
                        else
                          addErrNonCanonicalMonoid NonCanonical_Mappend

                  _ -> return ()

      | otherwise = return ()

    -- test whether MatchGroup represents a trivial \"lhsName = rhsName\"
    -- binding, and return @Just rhsName@ if this is the case
    isAliasMG :: MatchGroup GhcRn (LHsExpr GhcRn) -> KnownKey -> Bool
    isAliasMG (MG {mg_alts = (L _ [L _ (Match { m_pats = L _ []
                                              , m_grhss = grhss })])}) key
        | GRHSs _ (L _ (GRHS _ [] body) :| []) lbinds <- grhss
        , L _ (EmptyLocalBinds _) <- lbinds
        , HsVar _ (L _ rhsName)  <- unLoc body
        = getName rhsName `hasKnownKey` key
    isAliasMG _ _ = False

    addErrNonCanonicalMonoid reason =
      addErrNonCanonicalDefinition (NonCanonicalMonoid reason)

    addErrNonCanonicalMonad reason =
      addErrNonCanonicalDefinition (NonCanonicalMonad reason)

    addErrNonCanonicalDefinition reason =
      addErr (TcRnNonCanonicalDefinition reason poly_ty)

    addWarnNonCanonicalMonad reason =
      addWarnNonCanonicalDefinition (NonCanonicalMonad reason)

    addWarnNonCanonicalDefinition reason =
      addDiagnostic (TcRnNonCanonicalDefinition reason poly_ty)

    redundantCanonicalMethod reason =
      whenWOptM Opt_WarnRedundantCanonicalMethods $
        addDiagnostic (TcRnRedundantCanonicalMethod reason poly_ty)

rnClsInstDecl :: ClsInstDecl GhcPs -> RnM (ClsInstDecl GhcRn, FreeNames)
rnClsInstDecl (ClsInstDecl { cid_ext = (inst_warn_ps, _)
                           , cid_poly_ty = inst_ty
                           , cid_decls = decls
                           , cid_overlap_mode = omode
                           , cid_modifiers = modifiers })
  = do { rec { let HsNestedGroup { ng_meths = mbinds, ng_sigs = uprags
                                 , ng_tyfam_insts = ats
                                 , ng_datafam_insts = adts} = partitionBindsAndSigs decls
             ; let ctxt = ClassInstanceCtx head_ty'
             ; checkInferredVars ctxt inst_ty
             ; (inst_ty', inst_fvs) <- rnHsSigType ctxt TypeLevel inst_ty
             ; let (ktv_names, _, head_ty') = splitLHsInstDeclTy inst_ty'
             }
      ; env <- getGlobalRdrEnv
      ; let
          -- Check if there are any nested `forall`s or contexts, which are
          -- illegal in the type of an instance declaration (see
          -- Note [No nested foralls or contexts in instance types] in
          -- GHC.Hs.Type)...
          mb_nested_msg = noNestedForallsContextsErr NFC_InstanceHead head_ty'
          -- ...then check if the instance head is actually headed by a
          -- class type constructor...
          instance_head :: Either IllegalInstanceHeadReason Name
          instance_head =
           case hsTyGetAppHead_maybe head_ty' of
             Just (L _ nm_with_rdr) ->
               let nm = getName nm_with_rdr in
               case lookupGRE_Name env nm of
                 Just (GRE { gre_info = IAmTyCon flav }) ->
                   if
                     | flav == ClassFlavour
                     -> Right nm
                     | flav == AbstractTypeFlavour
                     -> Left $ InstHeadAbstractClass nm_with_rdr
                     | otherwise
                     -> Left $ InstHeadNonClassHead $ InstNonClassTyCon nm_with_rdr flav
                 _ ->
                  -- The head of the instance head is out of scope;
                  -- we'll deal with that later. Continue for now.
                  Right nm

             Nothing ->
               Left $ InstHeadNonClassHead InstNonTyCon
          eith_cls =
            case instance_head of
              Right cls -> Right cls
              Left illegal_head_reason ->
                 Left
                  ( getLocA head_ty'
                  , TcRnIllegalInstance $
                      IllegalClassInstance (HsTypeRnThing $ unLoc head_ty') $
                      IllegalInstanceHead illegal_head_reason
                  )
         -- ...finally, attempt to retrieve the class type constructor, failing
         -- with an error message if there isn't one. To avoid excessive
         -- amounts of error messages, we will only report one of the errors
         -- from mb_nested_msg or eith_cls at a time.
       ; cls <- case (mb_nested_msg, eith_cls) of
           (Nothing,   Right cls) -> pure cls
           (Just err1, _)         -> bail_out ctxt err1
           (_,         Left err2) -> bail_out ctxt err2

          -- Rename the bindings
          -- The typechecker (not the renamer) checks that all
          -- the bindings are for the right class
          -- (Slightly strangely) when scoped type variables are on, the
          -- forall-d tyvars scope over the method bindings too
       ; (mbinds', uprags', meth_fvs) <- rnMethodBinds False cls ktv_names mbinds uprags

       ; checkCanonicalInstances cls inst_ty' mbinds'

       -- Rename the associated types, and type signatures
       -- Both need to have the instance type variables in scope
       ; traceRn "rnSrcInstDecl" (ppr inst_ty' $$ ppr ktv_names)
       ; ((ats', adts'), more_fvs)
             <- bindLocalNamesFV ktv_names $
                do { (ats',  at_fvs)  <- rnATInstDecls rnTyFamInstDecl cls ktv_names ats
                   ; (adts', adt_fvs) <- rnATInstDecls rnDataFamInstDecl cls ktv_names adts
                   ; return ( (ats', adts'), at_fvs `plusFN` adt_fvs) }

       ; let omode'  = rnOverlapMode omode
       ; (modifiers', mods_fvs) <- rnModifiersContextAndWarn ctxt modifiers
       ; let all_fvs = meth_fvs `plusFN` more_fvs
                                `plusFN` inst_fvs
                                `plusFN` mods_fvs
       ; inst_warn_rn <- mapM rnLWarningTxt inst_warn_ps
       ; return (ClsInstDecl { cid_poly_ty = inst_ty'
                             , cid_decls = [] -- See Note [Pass-sensitive decls for ClassDecls/ClsInstDecls]
                             , cid_ext = (inst_warn_rn, HsNestedGroup
                                            { ng_meths = mbinds'
                                            , ng_sigs = uprags'
                                            , ng_tyfam_insts = ats'
                                            , ng_datafam_insts = adts'
                                            -- Next two not used for ClsInstDecl
                                            , ng_ats = []
                                            , ng_docs = []})
                             , cid_overlap_mode = omode'
                             , cid_modifiers = modifiers' },
                 all_fvs) }
             -- We return the renamed associated data type declarations so
             -- that they can be entered into the list of type declarations
             -- for the binding group, but we also keep a copy in the instance.
             -- The latter is needed for well-formedness checks in the type
             -- checker (eg, to ensure that all ATs of the instance actually
             -- receive a declaration).
             -- NB: Even the copies in the instance declaration carry copies of
             --     the instance context after renaming.  This is a bit
             --     strange, but should not matter (and it would be more work
             --     to remove the context).
  where
    -- The instance is malformed. We'd still like to make *some* progress
    -- (rather than failing outright), so we report an error and continue for
    -- as long as we can. Importantly, this error should be thrown before we
    -- reach the typechecker, lest we encounter different errors that are
    -- hopelessly confusing (such as the one in #16114).
    bail_out ctxt (l, err_msg) = do
      addErrAt l $ TcRnWithHsDocContext ctxt err_msg
      pure $ mkUnboundName (mkTcOccFS (fsLit "<class>"))

rnOverlapMode :: Maybe (XRec GhcPs (OverlapMode GhcPs))
              -> Maybe (XRec GhcRn (OverlapMode GhcRn))
rnOverlapMode =
    let advancePass = \case
          NoOverlap    s -> NoOverlap    s
          Overlappable s -> Overlappable s
          Overlapping  s -> Overlapping  s
          Overlaps     s -> Overlaps     s
          Incoherent   s -> Incoherent   s
          NonCanonical s -> NonCanonical s
    in  fmap (fmap advancePass)

rnFamEqn :: HsDocContext
         -> AssocTyFamInfo
         -> FamEqn GhcPs rhs
         -> (HsDocContext -> rhs -> RnM (rhs', FreeNames))
         -> RnM (FamEqn GhcRn rhs', FreeNames)
rnFamEqn doc atfi
    (FamEqn { feqn_tycon  = tycon
            , feqn_bndrs  = outer_bndrs
            , feqn_pats   = pats
            , feqn_fixity = fixity
            , feqn_rhs    = payload }) rn_payload
  = do { tycon' <- lookupFamInstName mb_cls tycon

         -- all_imp_vars represent the implicitly bound type variables. This is
         -- empty if we have an explicit `forall` (see
         -- Note [forall-or-nothing rule] in GHC.Hs.Type), which means
         -- ignoring pat_kity_vars, the free variables mentioned in the type patterns
         -- on the LHS of the equation
         --
         -- Some examples:
         --
         -- @
         -- type family F a b
         -- type instance forall a b c. F [(a, b)] c = a -> b -> c
         --   -- all_imp_vars = []
         -- type instance F [(a, b)] c = a -> b -> c
         --   -- all_imp_vars = [a, b, c]
         --
         -- type family G :: Maybe a
         -- type instance forall a. G = (Nothing :: Maybe a)
         --   -- all_imp_vars = []
         --
         -- data family H :: k -> Type
         -- data instance forall k. H :: k -> Type where ...
         --   -- all_imp_vars = []
         -- data instance H :: k -> Type where ...
         --   -- all_imp_vars = [k]
         -- @
         --
         -- For associated type family instances, exclude the type variables
         -- bound by the instance head with filterInScopeM (#19649).
       ; all_imp_vars <- filterInScopeM $ pat_kity_vars

       ; bindHsOuterTyVarBndrs doc mb_cls all_imp_vars outer_bndrs $ \rn_outer_bndrs ->
    do { (pats', pat_fvs) <- rnLHsTypeArgs (FamPatCtx tycon) pats
       ; (payload', rhs_fvs) <- rn_payload doc payload

          -- Report unused binders on the LHS
          -- See Note [Unused type variables in family instances]
       ; let -- The SrcSpan that bindHsOuterFamEqnTyVarBndrs will attach to each
             -- implicitly bound type variable Name in outer_bndrs' will
             -- span the entire type family instance, which will be reflected in
             -- -Wunused-type-patterns warnings. We can be a little more precise
             -- than that by pointing to the LHS of the instance instead, which
             -- is what lhs_loc corresponds to.
             rn_outer_bndrs' = mapHsOuterImplicit (map (`setNameLoc` lhs_loc))
                                                  rn_outer_bndrs

             groups :: [NonEmpty (LocatedN RdrName)]
             groups = equivClasses cmpLocated pat_kity_vars
       ; nms_dups <- mapM (lookupOccRn WL_TyVar . unLoc) $
                        [ tv | (tv :| (_:_)) <- groups ]
             -- Add to the used variables
             --  a) any variables that appear *more than once* on the LHS
             --     e.g.   F a Int a = Bool
             --  b) for associated instances, the variables
             --     of the instance decl.  See
             --     Note [Unused type variables in family instances]
       ; let nms_used = extendNameSetList rhs_fvs $
                           nms_dups {- (a) -} ++ inst_head_tvs {- (b) -}
             all_nms = hsOuterTyVarNames rn_outer_bndrs'
       ; warnUnusedTypePatterns all_nms nms_used

         -- For associated family instances, if a type variable from the
         -- parent instance declaration is mentioned on the RHS of the
         -- associated family instance but not bound on the LHS, then reject
         -- that type variable as being out of scope.
         -- See Note [Renaming associated types].
         -- Per that Note, the LHS type variables consist of the variables
         -- mentioned in the instance's type patterns (pat_fvs)
       ; let improperly_scoped cls_tkv =
                  cls_tkv `elemNameSet` rhs_fvs
                    -- Mentioned on the RHS...
               && not (cls_tkv `elemNameSet` pat_fvs)
                    -- ...but not bound on the LHS.
             bad_tvs = filter improperly_scoped inst_head_tvs
       ; for_ (nonEmpty bad_tvs) $ \ ne_bad_tvs ->
           addErr $
           TcRnIllegalInstance $ IllegalFamilyInstance $
             FamInstRHSOutOfScopeTyVars Nothing ne_bad_tvs

       ; let eqn_fvs = rhs_fvs `plusFN` pat_fvs
             -- See Note [Type family equations and occurrences]
             all_fvs = case atfi of
                         NonAssocTyFamEqn ClosedTyFam
                           -> eqn_fvs
                         _ -> eqn_fvs `addOneFN` unLoc tycon'

       ; return (FamEqn { feqn_ext    = noAnn
                        , feqn_tycon  = tycon'
                          -- Note [Wildcards in family instances]
                        , feqn_bndrs  = rn_outer_bndrs'
                        , feqn_pats   = pats'
                        , feqn_fixity = fixity
                        , feqn_rhs    = payload' },
                 all_fvs) } }
  where
    -- The parent class, if we are dealing with an associated type family
    -- instance.
    mb_cls = case atfi of
      NonAssocTyFamEqn _   -> Nothing
      AssocTyFamDeflt cls  -> Just cls
      AssocTyFamInst cls _ -> Just cls

    -- The type variables from the instance head, if we are dealing with an
    -- associated type family instance.
    inst_head_tvs = case atfi of
      NonAssocTyFamEqn _             -> []
      AssocTyFamDeflt _              -> []
      AssocTyFamInst _ inst_head_tvs -> inst_head_tvs

    pat_kity_vars = extractHsTyArgRdrKiTyVars pats
             -- It is crucial that extractHsTyArgRdrKiTyVars return
             -- duplicate occurrences, since they're needed to help
             -- determine unused binders on the LHS.

    -- The SrcSpan of the LHS of the instance. For example, lhs_loc would be
    -- the highlighted part in the example below:
    --
    --   type instance F a b c = Either a b
    --                   ^^^^^
    lhs_loc = case map lhsTypeArgSrcSpan pats of
      []         -> panic "rnFamEqn.lhs_loc"
      [loc]      -> loc
      (loc:locs) -> loc `combineSrcSpans` last locs

rnTyFamInstDecl :: AssocTyFamInfo
                -> TyFamInstDecl GhcPs
                -> RnM (TyFamInstDecl GhcRn, FreeNames)
rnTyFamInstDecl atfi (TyFamInstDecl { tfid_xtn = x, tfid_eqn = eqn })
  = do { (eqn', fvs) <- rnTyFamInstEqn atfi eqn
       ; return (TyFamInstDecl { tfid_xtn = x, tfid_eqn = eqn' }, fvs) }

-- | Tracks whether we are renaming:
--
-- 1. A type family equation that is not associated
--    with a parent type class ('NonAssocTyFamEqn'). Examples:
--
--    @
--    type family F a
--    type instance F Int = Bool  -- NonAssocTyFamEqn NotClosed
--
--    type family G a where
--       G Int = Bool             -- NonAssocTyFamEqn Closed
--    @
--
-- 2. An associated type family default declaration ('AssocTyFamDeflt').
--    Example:
--
--    @
--    class C a where
--      type A a
--      type instance A a = a -> a  -- AssocTyFamDeflt C
--    @
--
-- 3. An associated type family instance declaration ('AssocTyFamInst').
--    Example:
--
--    @
--    instance C a => C [a] where
--      type A [a] = Bool  -- AssocTyFamInst C [a]
--    @
data AssocTyFamInfo
  = NonAssocTyFamEqn
      ClosedTyFamInfo -- Is this a closed type family?
  | AssocTyFamDeflt
      Name            -- Name of the parent class
  | AssocTyFamInst
      Name            -- Name of the parent class
      [Name]          -- Names of the tyvars of the parent instance decl

-- | Tracks whether we are renaming an equation in a closed type family
-- equation ('ClosedTyFam') or not ('NotClosedTyFam').
data ClosedTyFamInfo
  = NotClosedTyFam
  | ClosedTyFam

rnTyFamInstEqn :: AssocTyFamInfo
               -> TyFamInstEqn GhcPs
               -> RnM (TyFamInstEqn GhcRn, FreeNames)
rnTyFamInstEqn atfi eqn@(FamEqn { feqn_tycon = tycon })
  = rnFamEqn (TySynCtx tycon) atfi eqn rnTySyn


rnTyFamDefltDecl :: Name
                 -> TyFamDefltDecl GhcPs
                 -> RnM (TyFamDefltDecl GhcRn, FreeNames)
rnTyFamDefltDecl cls = rnTyFamInstDecl (AssocTyFamDeflt cls)

rnDataFamInstDecl :: AssocTyFamInfo
                  -> DataFamInstDecl GhcPs
                  -> RnM (DataFamInstDecl GhcRn, FreeNames)
rnDataFamInstDecl atfi (DataFamInstDecl { dfid_eqn =
                    eqn@(FamEqn { feqn_tycon = tycon })})
  = do { (eqn', fvs) <-
           rnFamEqn (TyDataCtx tycon) atfi eqn (rnDataDefn Nothing)
       ; return (DataFamInstDecl { dfid_eqn = eqn' }, fvs) }

-- Renaming of the associated types in instances.

-- Rename associated type family decl in class
rnATDecls :: Name      -- Class
          -> [Name]    -- Class variables. See Note [Class variables and filterInScope] in GHC.Rename.HsType
          -> [LFamilyDecl GhcPs]
          -> RnM ([LFamilyDecl GhcRn], FreeNames)
rnATDecls cls cls_tvs at_decls
  = rnList (rnFamDecl (Just (cls, cls_tvs))) at_decls

rnATInstDecls :: (AssocTyFamInfo ->           -- The function that renames
                  decl GhcPs ->               -- an instance. rnTyFamInstDecl
                  RnM (decl GhcRn, FreeNames)) -- or rnDataFamInstDecl
              -> Name      -- Class
              -> [Name]
              -> [LocatedA (decl GhcPs)]
              -> RnM ([LocatedA (decl GhcRn)], FreeNames)
-- Used for data and type family defaults in a class decl
-- and the family instance declarations in an instance
--
-- NB: We allow duplicate associated-type decls;
--     See Note [Associated type instances] in GHC.Tc.TyCl.Instance
rnATInstDecls rnFun cls tv_ns at_insts
  = rnList (rnFun (AssocTyFamInst cls tv_ns)) at_insts
    -- See Note [Renaming associated types]

{- Note [Wildcards in family instances]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Wild cards can be used in type/data family instance declarations to indicate
that the name of a type variable doesn't matter. Each wild card will be
replaced with a new unique type variable. For instance:

    type family F a b :: *
    type instance F Int _ = Int

is the same as

    type family F a b :: *
    type instance F Int b = Int

This is implemented as follows: Unnamed wildcards remain unchanged after
the renamer, and then given fresh meta-variables during typechecking, and
it is handled pretty much the same way as the ones in partial type signatures.
We however don't want to emit hole constraints on wildcards in family
instances, so we turn on PartialTypeSignatures and turn off warning flag to
let typechecker know this.
See related Note [Wildcards in visible kind application] in GHC.Tc.Gen.HsType

Note [Unused type variables in family instances]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When the flag -fwarn-unused-type-patterns is on, the compiler reports
warnings about unused type variables in type-family instances. A
tpye variable is considered used (i.e. cannot be turned into a wildcard)
when

 * it occurs on the RHS of the family instance
   e.g.   type instance F a b = a    -- a is used on the RHS

 * it occurs multiple times in the patterns on the LHS
   e.g.   type instance F a a = Int  -- a appears more than once on LHS

 * it is one of the instance-decl variables, for associated types
   e.g.   instance C (a,b) where
            type T (a,b) = a
   Here the type pattern in the type instance must be the same as that
   for the class instance, so
            type T (a,_) = a
   would be rejected.  So we should not complain about an unused variable b

As usual, the warnings are not reported for type variables with names
beginning with an underscore.

Extra-constraints wild cards are not supported in type/data family
instance declarations.

Relevant tickets: #3699, #10586, #10982 and #11451.

Note [Renaming associated types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When renaming a type/data family instance, be it top-level or associated with
a class, we must check that all of the type variables mentioned on the RHS are
properly scoped. Specifically, the rule is this:

  Every variable mentioned on the RHS of a type instance declaration
  (whether associated or not) must be mentioned on the LHS

Here is a simple example of something we should reject:

  class C a b where
    type F a x
  instance C Int Bool where
    type F Int x = z

Here, `z` is mentioned on the RHS of the associated instance without being
mentioned on the LHS. The renamer will reject `z` as being out of scope without much fuss.

Things get slightly trickier when the instance header itself binds type
variables. Consider this example (adapted from #5515):

   instance C (p,q) z where
      type F (p,q) x = (x, z)

According to the rule above, this instance is improperly scoped. However, due
to the way GHC's renamer works, `z` is /technically/ in scope, as GHC will
always bring type variables from an instance header into scope over the
associated type family instances. As a result, the renamer won't simply reject
the `z` as being out of scope (like it would for the `type F Int x = z`
example) unless further action is taken. It is important to reject this sort of
thing in the renamer, because if it is allowed to make it through to the
typechecker, unexpected shenanigans can occur (see #18021 for examples).

To prevent these sorts of shenanigans, we reject programs like the one above
with an extra validity check in rnFamEqn. For each type variable bound in the
parent instance head, we check if it is mentioned on the RHS of the associated
family instance but not bound on the LHS. If any of the instance-head-bound
variables meet these criteria, we throw an error.
(See rnFamEqn.improperly_scoped for how this is implemented.)

Some additional wrinkles:

* This Note only applies to *instance* declarations.  In *class* declarations
  there is no RHS to worry about, and the class variables can all be in scope
  (#5862):

    class Category (x :: k -> k -> *) where
      type Ob x :: k -> Constraint
      id :: Ob x a => x a a
      (.) :: (Ob x a, Ob x b, Ob x c) => x b c -> x a b -> x a c

  Here 'k' is in scope in the kind signature, just like 'x'.

* Although type family equations can bind type variables with explicit foralls,
  it need not be the case that all variables that appear on the RHS must be
  bound by a forall. For instance, the following is acceptable:

    class C4 a where
      type T4 a b
    instance C4 (Maybe a) where
      type forall b. T4 (Maybe a) b = Either a b

  Even though `a` is not bound by the forall, this is still accepted because `a`
  was previously bound by the `instance C4 (Maybe a)` part. (see #16116).

* In addition to the validity check in rnFamEqn.improperly_scoped, there is an
  additional check in GHC.Tc.Validity.checkFamPatBinders that checks each family
  instance equation for type variables used on the RHS but not bound on the
  LHS. This is not made redundant by rmFamEqn.improperly_scoped, as there are
  programs that each check will reject that the other check will not catch:

  - checkValidFamPats is used on all forms of family instances, whereas
    rmFamEqn.improperly_scoped only checks associated family instances. Since
    checkFamPatBinders occurs after typechecking, it can catch programs that
    introduce dodgy scoping by way of type synonyms (see #7536), which is
    impractical to accomplish in the renamer.
  - rnFamEqn.improperly_scoped catches some programs that, if allowed to escape
    the renamer, would accidentally be accepted by the typechecker. Here is one
    such program (#18021):

      class C5 a where
        data family D a

      instance forall a. C5 Int where
        data instance D Int = MkD a

    If this is not rejected in the renamer, the typechecker would treat this
    program as though the `a` were existentially quantified, like so:

      data instance D Int = forall a. MkD a

    This is likely not what the user intended!

    Here is another such program (#9574):

      class Funct f where
        type Codomain f
      instance Funct ('KProxy :: KProxy o) where
        type Codomain 'KProxy = NatTr (Proxy :: o -> Type)

    Where:

      data Proxy (a :: k) = Proxy
      data KProxy (t :: Type) = KProxy
      data NatTr (c :: o -> Type)

    Note that the `o` in the `Codomain 'KProxy` instance should be considered
    improperly scoped. It does not meet the criteria for being explicitly
    quantified, as it is not mentioned by name on the LHS.
    However, `o` /is/ bound by the instance header, so if this
    program is not rejected by the renamer, the typechecker would treat it as
    though you had written this:

      instance Funct ('KProxy :: KProxy o) where
        type Codomain ('KProxy @o) = NatTr (Proxy :: o -> Type)

    Although this is a valid program, it's probably a stretch too far to turn
    `type Codomain 'KProxy = ...` into `type Codomain ('KProxy @o) = ...` here.
    If the user really wants the latter, it is simple enough to communicate
    their intent by mentioning `o` on the LHS by name.

* Historical note: Previously we had to add type variables from the outermost
  kind signature on the RHS to the scope of associated type family instance,
  i.e. GHC did implicit quantification over them. But now that we implement
  GHC Proposal #425 "Invisible binders in type declarations"
  we don't need to do this anymore.

Note [Type family equations and occurrences]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In most data/type family equations, the type family name used in the equation
is treated as an occurrence. For example:

  module A where
    type family F a

  module B () where
    import B (F)
    type instance F Int = Bool

We do not want to warn about `F` being unused in the module `B`, as the
instance constitutes a use site for `F`. The exception to this rule is closed
type families, whose equations constitute a definition, not occurrences. For
example:

  module C () where
    type family CF a where
      CF Char = Float

Here, we /do/ want to warn that `CF` is unused in the module `C`, as it is
defined but not used (#18470).

GHC accomplishes this in rnFamEqn when determining the set of free
variables to return at the end. If renaming a data family or open type family
equation, we add the name of the type family constructor to the set of returned
free variables to ensure that the name is marked as an occurrence. If renaming
a closed type family equation, we avoid adding the type family constructor name
to the free variables. This is quite simple, but it is not a perfect solution.
Consider this example:

  module X () where
    type family F a where
      F Int = Bool
      F Double = F Int

At present, GHC will treat any use of a type family constructor on the RHS of a
type family equation as an occurrence. Since `F` is used on the RHS of the
second equation of `F`, it is treated as an occurrence, causing `F` not to be
warned about. This is not ideal, since `F` isn't exported—it really /should/
cause a warning to be emitted. There is some discussion in #10089/#12920 about
how this limitation might be overcome, but until then, we stick to the
simplistic solution above, as it fixes the egregious bug in #18470.
-}


{-
*********************************************************
*                                                      *
\subsection{Stand-alone deriving declarations}
*                                                      *
*********************************************************
-}

rnSrcDerivDecl :: DerivDecl GhcPs -> RnM (DerivDecl GhcRn, FreeNames)
rnSrcDerivDecl (DerivDecl (inst_warn_ps, ann) ty mds overlap)
  = do { standalone_deriv_ok <- xoptM LangExt.StandaloneDeriving
       ; unless standalone_deriv_ok (addErr TcRnUnexpectedStandaloneDerivingDecl)
       ; checkInferredVars ctxt nowc_ty
       ; (mds', ty', fvs) <- rnLDerivStrategy ctxt mds $ rnHsSigWcType ctxt ty
         -- Check if there are any nested `forall`s or contexts, which are
         -- illegal in the type of an instance declaration (see
         -- Note [No nested foralls or contexts in instance types] in
         -- GHC.Hs.Type).
       ; addNoNestedForallsContextsErr ctxt
           NFC_StandaloneDerivedInstanceHead
           (getLHsInstDeclHead $ dropWildCards ty')
       ; inst_warn_rn <- mapM rnLWarningTxt inst_warn_ps
       ; let overlap' = rnOverlapMode overlap
       ; return (DerivDecl (inst_warn_rn, ann) ty' mds' overlap', fvs) }
  where
    ctxt    = DerivDeclCtx
    nowc_ty = dropWildCards ty

{-
*********************************************************
*                                                      *
\subsection{Rules}
*                                                      *
*********************************************************
-}

rnHsRuleDecls :: RuleDecls GhcPs -> RnM (RuleDecls GhcRn, FreeNames)
rnHsRuleDecls (HsRules { rds_ext = (_, src)
                       , rds_rules = rules })
  = do { (rn_rules,fvs) <- rnList rnHsRuleDecl rules
       ; return (HsRules { rds_ext = src
                         , rds_rules = rn_rules }, fvs) }

rnHsRuleDecl :: RuleDecl GhcPs -> RnM (RuleDecl GhcRn, FreeNames)
rnHsRuleDecl (HsRule { rd_ext   = (_, st)
                     , rd_name  = lrule_name@(L _ rule_name)
                     , rd_act   = act
                     , rd_bndrs = bndrs
                     , rd_lhs   = lhs
                     , rd_rhs   = rhs })
  = let rule_name_fs = mkFastStringShortText rule_name in
    bindRuleBndrs (RuleCtx rule_name_fs) bndrs $ \tm_names bndrs' ->
    do { (lhs', fv_lhs') <- rnLExpr lhs
       ; (rhs', fv_rhs') <- rnLExpr rhs
       ; checkValidRule rule_name_fs tm_names lhs' fv_lhs'
       ; return (HsRule { rd_ext   = (HsRuleRn fv_lhs' fv_rhs', st)
                        , rd_name  = lrule_name
                        , rd_act   = act
                        , rd_bndrs = bndrs'
                        , rd_lhs   = lhs'
                        , rd_rhs   = rhs' }
                , fv_lhs' `plusFN` fv_rhs') }

{-
Note [Rule LHS validity checking]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Check the shape of a rewrite rule LHS.  Currently we only allow
LHSs of the form @(f e1 .. en)@, where @f@ is not one of the
@forall@'d variables.

We used restrict the form of the 'ei' to prevent you writing rules
with LHSs with a complicated desugaring (and hence unlikely to match);
(e.g. a case expression is not allowed: too elaborate.)

But there are legitimate non-trivial args ei, like sections and
lambdas.  So it seems simpler not to check at all, and that is why
check_e is commented out.

Note [Parens on the LHS of a RULE]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
You may think that no one would write

   {-# RULES "foo" (f True) = blah #-}

with the LHS wrapped in parens. But Template Haskell does (#24621)!
So we should accommodate them.
-}

checkValidRule :: RuleName -> [Name] -> LHsExpr GhcRn -> NameSet -> RnM ()
checkValidRule rule_name ids lhs' fv_lhs'
  = do  {       -- Check for the form of the LHS
          case (validRuleLhs ids lhs') of
                Nothing  -> return ()
                Just bad -> failWithTc (badRuleLhsErr rule_name lhs' bad)

                -- Check that LHS vars are all bound
        ; let bad_vars = [var | var <- ids, not (var `elemNameSet` fv_lhs')]
        ; mapM_ (addErr . TcRnUnusedVariableInRuleDecl rule_name) bad_vars }

validRuleLhs :: [Name] -> LHsExpr GhcRn -> Maybe (HsExpr GhcRn)
-- Nothing => OK
-- Just e  => Not ok, and e is the offending sub-expression
validRuleLhs foralls lhs
  = checkl lhs
  where
    checkl = check . unLoc

    check (OpApp _ e1 op e2)              = checkl op `mplus` checkl_e e1
                                                      `mplus` checkl_e e2
    check (HsApp _ e1 e2)                 = checkl e1 `mplus` checkl_e e2
    check (HsAppType _ e _)               = checkl e
    check (HsVar _ lv)
      | getName lv `notElem` foralls      = Nothing
    -- See Note [Parens on the LHS of a RULE]
    check (HsPar _ e)                     = checkl e
    check other                           = Just other  -- Failure

        -- Check an argument
    checkl_e _ = Nothing
    -- Was (check_e e); see Note [Rule LHS validity checking]

{-      Commented out; see Note [Rule LHS validity checking] above
    check_e (HsVar v)     = Nothing
    check_e (HsPar e)     = checkl_e e
    check_e (HsLit e)     = Nothing
    check_e (HsOverLit e) = Nothing

    check_e (OpApp e1 op _ e2)   = checkl_e e1 `mplus` checkl_e op `mplus` checkl_e e2
    check_e (HsApp e1 e2)        = checkl_e e1 `mplus` checkl_e e2
    check_e (NegApp e _)         = checkl_e e
    check_e (ExplicitList _ es)  = checkl_es es
    check_e other                = Just other   -- Fails

    checkl_es es = foldr (mplus . checkl_e) Nothing es
-}


badRuleLhsErr :: FastString -> LHsExpr GhcRn -> HsExpr GhcRn -> TcRnMessage
badRuleLhsErr name lhs bad_e
  = TcRnIllegalRuleLhs errReason name lhs bad_e
  where
    errReason = case bad_e of
      HsHole (HoleVar (L _ uv)) ->
        UnboundVariable uv $ notInScopeErr WL_Global uv
      _ -> IllegalExpression

{- **************************************************************
         *                                                      *
      Renaming type, class, instance and role declarations
*                                                               *
*****************************************************************

@rnTyDecl@ uses the `global name function' to create a new type
declaration in which local names have been replaced by their original
names, reporting any unknown names.

Renaming type variables is a pain. Because they now contain uniques,
it is necessary to pass in an association list which maps a parsed
tyvar to its @Name@ representation.
In some cases (type signatures of values),
it is even necessary to go over the type first
in order to get the set of tyvars used by it, make an assoc list,
and then go over it again to rename the tyvars!
However, we can also do some scoping checks at the same time.

Note [Dependency analysis of type and class decls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A TyClGroup represents a strongly connected component of type/class/instance
decls, together with the role annotations and standalone kind signatures for the
type/class declarations. The renamer uses strongly connected component analysis
to build these groups. We do this for a number of reasons:

* Improve kind error messages. Consider

     data T f a = MkT f a
     data S f a = MkS f (T f a)

  This has a kind error, but the error message is better if you
  check T first, (fixing its kind) and *then* S.  If you do kind
  inference together, you might get an error reported in S, which
  is jolly confusing.  See #4875

* Increase kind polymorphism.  See GHC.Tc.TyCl
  Note [Grouping of type and class declarations]

What about instances? Based on a number of tickets (#12088, #12239, #14668,
#15561, #16410, #16448, #16693, #19611, #20875, #21172, #22257, #25238, #25834,
etc) we concluded that we cannot handle them at this stage.

It is not possible, by looking at the free variables of a declaration, to
determine which instances a declaration depends on; furthermore, it is not
possible to discover dependencies between instances, for the same reason.

Previously GHC inserted instances at the earliest positions where their FVs are
bound, but it only helped with a subset of tickets. The current approach is to
accept that the dependency analysis here is incomplete and recover in the kind
checker with a retrying mechanism. See Note [Retrying TyClGroups] in GHC.Tc.TyCl

------------------------------------
So much for why we want SCCs.  What about how and when we construct them?

First, an overview:
  (TCDEP1) Flatten TyClGroups from the parser
  (TCDEP2) Rename the type/class declarations, standalone kind signatures, role
           declarations, and instances individually
  (TCDEP3) Preprocess FVs and build a dependency graph
  (TCDEP4) Find strongly connected components (SCCs) of declarations
  (TCDEP5) Attach roles and kind signatures to the appropriate SCC
  (TCDEP6) Create one singleton "SCC" per instance and put them at the end

And now the deep dive:

(TCDEP1) We start with a `HsGroup GhcPs`, containing a `[TyClGroup GhcPs]`:
  a big pile of declarations. It is not important how the parser distributes
  declarations across those TyClGroups, as the first thing we do in `rnTyClDecls`
  is flatten them using a few helpers:

    tyClGroupTyClDecls = Data.List.concatMap group_tyclds
    tyClGroupInstDecls = Data.List.concatMap group_instds
    tyClGroupRoleDecls = Data.List.concatMap group_roles
    tyClGroupKindSigs  = Data.List.concatMap group_kisigs

  In practice, the parser just puts all declarations in a single `TyClGroup`,
  so the `concatMap` is a no-op.

(TCDEP2) Rename each declaration separately, yielding the following lists
  in `rnTyClDecls`:

    tycls_w_fvs  :: [(LTyClDecl GhcRn, FreeNames)]
    instds_w_fvs :: [(LInstDecl GhcRn, FreeNames)]
    kisigs_w_fvs :: [(LStandaloneKindSig GhcRn, FreeNames)]
    role_annots  :: [LRoleAnnotDecl GhcRn]

  The `FreeNames` are the free type/data constructors of the decl. For example:

    type family F (a :: k)        -- FVs: {}
    data X = MkX Char (Maybe X)   -- FVs: {Char, Maybe, X}
    data Y = MkY X (Maybe Y)      -- FVs: {Maybe, Y, X}
    type instance F MkX = X       -- FVs: {F, MkX, X}
    type instance F MkY = Int     -- FVs: {F, MkY, Int}

(TCDEP3) Build a graph where each node is a `TyClDecl` keyed by its name, and
  its `FreeNames` give rise to edges. Happens in `depAnalTyClDecls`. Examples:

    data A x = MkA x       -- node `A`, edges: {}
    data B x = MkB (A x)   -- node `B`, edges: {B -> A}
    data C = MkC (B C)     -- node `C`, edges: {C -> B, C -> C}

  The `FreeNames` are not used "as is" to create the edges. They first undergo a
  few transformations.

  (TCDEP3.fvs_kisig) If a standalone kind signature is present, add its free
    variables to those of the declaration. Consider:

      data A = MkA
      data B = MkB

      type P :: A -> Type           -- sig  FVs: {A, Type}
      data P x = MkP (Proxy MkB)    -- decl FVs: {Proxy, MkB}

    By adding the sig and decl FVs together, we get {A, Type, Proxy, MkB}.
    Then proceed to the next step.

  (TCDEP3.fvs_parent) Replace any mention of a (promoted) data constructor
    with its parent TyCon. Consider the FVs from the previous step:

      the name set {A, Type, Proxy, MkB}
      turns into   {A, Type, Proxy, B}

    MkB does not get its own node in the graph, so an edge to it must actually
    point to B.

  (TCDEP3.fvs_nogbl) Filter out references to type constructors outside this
    `HsGroup`. They just clutter things up:

      the name set {A, Type, Proxy, B}
      turns into   {A, B}

  Note [Prepare TyClGroup FVs] describes these transformations in more detail.
  Back to our `P` example, the final nodes and edges are as follows:

      data A = MkA    -- node `A`, edges: {}
      data B = MkB    -- node `B`, edges: {}

      type P :: A -> Type
      data P x = MkP (Proxy MkB)  -- node `P`, edges: {P -> A, P -> B}

(TCDEP4) Find strongly connected components (SCCs) of `TyClDecl`s.
  This happens immediately after building the dependency graph in
  `depAnalTyClDecls`. As the result, in `rnTyClDecls` we get

    tycl_sccs :: [SCC (LTyClDecl GhcRn, NameSet)]

  These SCCs are topologically sorted, but only according to lexical
  dependencies (i.e. dependencies that can be found by looking at the FVs).
  Non-lexical dependencies (i.e. dependencies on instances) are ignored because
  they can't be reliably found prior to type checking.

  More on that in Note [Retrying TyClGroups] in GHC.Tc.TyCl.

(TCDEP5) For each SCC, create a `TyClGroup GhcRn`. Standalone kind signatures
  and role annotations are looked up by name and included in the same
  `TyClGroup` as the corresponding type/class declarations.

  The extension field `group_ext` of `TyClGroup GhcRn` contains the dependencies
  of the SCC computed from FVs in step (TCDEP3), but /excluding/ the type
  constructors bound by the group itself. Example:

     -- TyClGroup: binds {Z}
     --            depends on {}
     data Z = MkZ      -- FVs: {}

     -- TyClGroup: binds {X, Y}
     --            depends on {Z} rather than {X, Y, Z}
     data X = MkX Y Z  -- FVs: {Y, Z}
     data Y = MkY X Z  -- FVs: {X, Z}

  Reason: `isReadyTyClGroup` in GHC.Tc.TyCl is a function that checks whether
  all of a TyClGroup's dependencies are present in the type checking env, and we
  wouldn't want it to consider a group to be "blocked" on its own declarations.

(TCDEP6) For each instance, create a singleton `TyClGroup GhcRn`, and put them
  all at the end, where their lexical dependencies are surely satisfied.
  More on that in Note [Put instances at the end].

  The `group_ext` field in an instance TyClGroup is set to the FVs of the
  instance, preprocessed much in the same way as declaration FVs in step
  (TCDEP3). See Note [Prepare TyClGroup FVs] for details.

Note [No dependencies on data instances]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this
   data family D a
   data instance D Int = D1
   data S = MkS (Proxy 'D1)

Here the declaration of S depends on the /data instance/ declaration
for 'D Int'.  That makes things a lot more complicated, especially
if the data instance is an associated type of an enclosing class instance.
(And the class instance might have several associated type instances
with different dependency structure!)

Ugh.  For now we simply don't allow promotion of data constructors for
data instances.  See Note [AFamDataCon: not promoting data family
constructors] in GHC.Tc.Utils.Env

Note [Put instances at the end]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
There is no point including type family instances or class instances in the
graph for SCC analysis because instances are not referred to by name. We cannot
discover, by looking at the free variables of a declaration, what instances it
depends on.

Instead, we create one singleton "SCC" per instance using mkInstGroups and put
them at the end. This is simple and guarantees that the FVs of all instances are
bound in the preceding TyClGroups.

The problem is that if there are any declarations that depend on instances,
they're going to fail kind checking, because instances come after the
declarations. To account for that, the kind checker goes through a multipass
ordeal described in Note [Retrying TyClGroups] in GHC.Tc.TyCl.

One might ask, "why not insert instances at the earliest positions where their
FVs are bound?" Indeed, this sounds like a plausible solution, and GHC used to
do it at one point. However, there are many tickets (and now test cases)
demonstrating its inadequacy: #12088, #12239, #14668, #15561, #16410, #16448,
#16693, #19611, #20875, #21172, #22257, #25238, #25834, etc.

As to why we put each instance in its own group, as opposed to using just one
group with all the instances, the reason is that an instance may depend on
another instance, so we better add them to the environment one by one.
-}


rnTyClDecls :: [TyClGroup GhcPs]
            -> RnM ([TyClGroup GhcRn], FreeNames)
-- Rename the declarations and do dependency analysis on them
rnTyClDecls tycl_ds
  = do { -- Flatten TyClGroups and rename each declaration individually.
         -- Steps (TCDEP1) and (TCDEP2) of Note [Dependency analysis of type and class decls]
       ; tycls_w_fvs0 <- mapM (wrapLocFstMA rnTyClDecl) (tyClGroupTyClDecls tycl_ds)
       ; level <- getThLevel
       ; (tycls_w_fvs, owner_edges) <- case level of
           UntypedBrack{} -> pure (tycls_w_fvs0, [])
           _              -> lowerClosedFamDecls tycls_w_fvs0
       ; let tc_names = mkNameSet (map (tcdName . unLoc . fst) tycls_w_fvs)
       ; traceRn "rnTyClDecls" $
           vcat [ text "tyClGroupTyClDecls:" <+> ppr tycls_w_fvs
                , text "tc_names:" <+> ppr tc_names ]
       ; kisigs_w_fvs <- rnStandaloneKindSignatures tc_names (tyClGroupKindSigs tycl_ds)
       ; instds_w_fvs <- mapM (wrapLocFstMA rnSrcInstDecl) (tyClGroupInstDecls tycl_ds)
       ; role_annots  <- rnRoleAnnots tc_names (tyClGroupRoleDecls tycl_ds)

       -- Do SCC analysis on the type/class declarations.
       -- Steps (TCDEP3) and (TCDEP4) of Note [Dependency analysis of type and class decls]
       ; rdr_env <- getGlobalRdrEnv
       ; traceRn "rnTyClDecls SCC analysis" $
           vcat [ text "rdr_env:" <+> ppr rdr_env ]
       ; let tycl_sccs = depAnalTyClDecls owner_edges rdr_env tc_names kisig_fv_env tycls_w_fvs
             (kisig_env, kisig_fv_env) = mkKindSig_fv_env kisigs_w_fvs
             role_annot_env = mkRoleAnnotEnv role_annots

       -- Construct renamed TyClGroups.
       -- Steps (TCDEP5) and (TCDEP6) of Note [Dependency analysis of type and class decls]
       ; let tycl_groups = map (mk_group role_annot_env kisig_env) tycl_sccs
             inst_groups = mkInstGroups rdr_env tc_names instds_w_fvs
             all_groups  = tycl_groups ++ inst_groups

       ; traceRn "rnTycl dependency analysis made groups" (ppr all_groups)

       ; let all_fvs = foldr (plusFN . snd) emptyFNs tycls_w_fvs  `plusFN`
                       foldr (plusFN . snd) emptyFNs instds_w_fvs `plusFN`
                       foldr (plusFN . snd) emptyFNs kisigs_w_fvs

       ; return (all_groups, all_fvs) }
  where
    -- Construct a type/class declaration TyClGroup.
    -- Step (TCDEP5) of Note [Dependency analysis of type and class decls]
    mk_group :: RoleAnnotEnv
             -> KindSigEnv
             -> SCC (LTyClDecl GhcRn, NameSet)
             -> TyClGroup GhcRn
    mk_group role_env kisig_env scc = group
      where
        (tycl_ds, nodes_deps) = unzip (flattenSCC scc)
        node_bndrs = map (tcdName . unLoc) tycl_ds
        deps = delFNs node_bndrs (plusFNs nodes_deps)
          -- (delFNs node_bndrs) removes the self-references.
          -- See Note [Prepare TyClGroup FVs]
        group = TyClGroup { group_ext    = deps
                          , group_tyclds = tycl_ds
                          , group_kisigs = getKindSigs node_bndrs kisig_env
                          , group_roles  = getRoleAnnots node_bndrs role_env
                          , group_instds = [] }

{- Note [Lowering type cases in closed type families]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When an equation right-hand side of a closed type family contains an
'HsTypeCaseRn' outside type lambdas (GHC Proposal #378; Eisenberg and Stolarek,
Haskell Symposium 2014), 'lowerClosedFamDecls' extracts a companion closed type
family @$case:<Fam>:<i>@ in the same 'TyClGroup' strongly connected component:

* Free equation binders referenced by the case become unannotated leading
  parameters of @$case:<Fam>:<i>@; kind inference in the shared SCC determines
  their kinds without copying surface kind annotations.
* When the scrutinee is a bare equation variable @v@, @v@ is passed once in the
  scrutinee slot and any unshadowed right-hand-side occurrence of @v@ is bound
  to the branch pattern via 'HsTypeCaseAliasRn' so recursive termination checks
  in 'GHC.Tc.Validity.refineCaseCall' see the refined constructor pattern.
* When a surrounding 'HsTypeLetRn' right-hand side itself lowers a type case,
  the @let@ variable becomes an explicit capture parameter of any subsequent
  type case in its body so 'GHC.Tc.Validity.checkFamInstRhs' validates the
  nested selector call.
-}

-- | Extract companion @$case:<Fam>:<i>@ closed type families for type cases in
-- closed type family equations, returning the expanded declaration list and
-- helper-to-owner SCC edges.
-- See Note [Lowering type cases in closed type families].
lowerClosedFamDecls
  :: [(LTyClDecl GhcRn, FreeNames)]
  -> RnM ([(LTyClDecl GhcRn, FreeNames)], [(Name, Name)])
lowerClosedFamDecls decls = do
  results <- mapM lower_one decls
  let (decls_lists, edge_lists) = unzip results
  pure (concat decls_lists, concat edge_lists)
  where
    lower_one (L decl_loc (FamDecl _ fam@FamilyDecl
                      { fdInfo  = ClosedTypeFamily (anns, mb_scope) (Just eqns)
                      , fdLName = L _ fam_name }), fvs)
      | any (has_eqn_case . feqn_rhs . unLoc) eqns = do
          idx_ref <- newTcRef (0 :: Int)
          (eqns', helper_batches) <- unzip <$> mapM (lower_eqn decl_loc fam_name idx_ref) eqns
          let helpers     = concat helper_batches
              helper_nms  = [tcdName (unLoc d) | (d, _) <- helpers]
              fam'        = fam { fdInfo = ClosedTypeFamily (anns, mb_scope) (Just eqns') }
              owner_fvs   = extendNameSetList fvs helper_nms
              owner_edges = [(h, fam_name) | h <- helper_nms]
          pure ((L decl_loc (FamDecl noExtField fam'), owner_fvs) : helpers, owner_edges)
    lower_one item = pure ([item], [])

    has_eqn_case :: LHsType GhcRn -> Bool
    has_eqn_case (L _ ty) = case ty of
      XHsType HsTypeCaseRn{}        -> True
      XHsType HsTypeLambdaQuoteRn{} -> False
      XHsType HsTypeLambdaCheckRn{} -> False
      HsForAllTy{}                  -> False
      HsParTy _ t                   -> has_eqn_case t
      HsKindSig _ t k               -> has_eqn_case t || has_eqn_case k
      HsAppTy _ f a                 -> has_eqn_case f || has_eqn_case a
      HsAppKindTy _ t k             -> has_eqn_case t || has_eqn_case k
      HsFunTy _ _ a b               -> has_eqn_case a || has_eqn_case b
      HsOpTy _ a _ b                -> has_eqn_case a || has_eqn_case b
      HsListTy _ t                  -> has_eqn_case t
      HsTupleTy _ _ ts              -> any has_eqn_case ts
      HsSumTy _ ts                  -> any has_eqn_case ts
      HsExplicitListTy _ _ ts       -> any has_eqn_case ts
      HsExplicitTupleTy _ _ ts      -> any has_eqn_case ts
      HsQualTy _ (L _ (HsContext _ cs)) b -> any has_eqn_case cs || has_eqn_case b
      HsDocTy _ t _                 -> has_eqn_case t
      HsIParamTy _ _ t              -> has_eqn_case t
      HsSpliceTy (HsUntypedSpliceTop _ inner) _ -> has_eqn_case inner
      XHsType (HsTypeLetRn _ _ r b) -> has_eqn_case r || has_eqn_case b
      XHsType (HsTypeExistsRn _ _ b) -> has_eqn_case b
      XHsType (HsTypeLetProductCheckRn _ _ r) -> has_eqn_case r
      _                             -> False

    lower_eqn decl_loc fam_name idx_ref (L eqn_loc eqn@FamEqn { feqn_bndrs = bndrs, feqn_rhs = rhs }) = do
      let base_caps = [ (nm, mk_var_ty nm, False) | nm <- hsOuterTyVarNames bndrs ]
      (rhs', helpers) <- lower_ty decl_loc fam_name idx_ref base_caps rhs
      pure (L eqn_loc (eqn { feqn_rhs = rhs' }), helpers)

    is_bare_var :: LHsType GhcRn -> Bool
    is_bare_var (L _ (HsParTy _ t)) = is_bare_var t
    is_bare_var (L _ (HsTyVar _ NotPromoted _)) = True
    is_bare_var _ = False

    mk_var_ty :: Name -> LHsType GhcRn
    mk_var_ty nm = noLocA (HsTyVar noAnn NotPromoted (noLocA (noUserRdr nm)))

    mk_plain_tvb :: Name -> LHsTyVarBndr (HsBndrVis GhcRn) GhcRn
    mk_plain_tvb nm =
      noLocA (HsTvb noAnn (HsBndrRequired noExtField)
                (HsBndrVar noExtField (noLocA nm))
                (HsBndrNoKind noExtField))

    lower_ty decl_loc fam_name idx_ref caps (L loc ty) = case ty of
      HsParTy x t -> do
        (t', hs) <- lower_ty decl_loc fam_name idx_ref caps t
        pure (L loc (HsParTy x t'), hs)
      HsKindSig x t k -> do
        (t', hs1) <- lower_ty decl_loc fam_name idx_ref caps t
        (k', hs2) <- lower_ty decl_loc fam_name idx_ref caps k
        pure (L loc (HsKindSig x t' k'), hs1 ++ hs2)
      HsAppTy x f a -> do
        (f', hs1) <- lower_ty decl_loc fam_name idx_ref caps f
        (a', hs2) <- lower_ty decl_loc fam_name idx_ref caps a
        pure (L loc (HsAppTy x f' a'), hs1 ++ hs2)
      HsAppKindTy x t k -> do
        (t', hs1) <- lower_ty decl_loc fam_name idx_ref caps t
        (k', hs2) <- lower_ty decl_loc fam_name idx_ref caps k
        pure (L loc (HsAppKindTy x t' k'), hs1 ++ hs2)
      HsFunTy x m a b -> do
        (a', hs1) <- lower_ty decl_loc fam_name idx_ref caps a
        (b', hs2) <- lower_ty decl_loc fam_name idx_ref caps b
        pure (L loc (HsFunTy x m a' b'), hs1 ++ hs2)
      HsOpTy x a op b -> do
        (a', hs1) <- lower_ty decl_loc fam_name idx_ref caps a
        (b', hs2) <- lower_ty decl_loc fam_name idx_ref caps b
        pure (L loc (HsOpTy x a' op b'), hs1 ++ hs2)
      HsListTy x t -> do
        (t', hs) <- lower_ty decl_loc fam_name idx_ref caps t
        pure (L loc (HsListTy x t'), hs)
      HsTupleTy x s ts -> do
        (ts', hss) <- unzip <$> mapM (lower_ty decl_loc fam_name idx_ref caps) ts
        pure (L loc (HsTupleTy x s ts'), concat hss)
      HsSumTy x ts -> do
        (ts', hss) <- unzip <$> mapM (lower_ty decl_loc fam_name idx_ref caps) ts
        pure (L loc (HsSumTy x ts'), concat hss)
      HsExplicitListTy x ip ts -> do
        (ts', hss) <- unzip <$> mapM (lower_ty decl_loc fam_name idx_ref caps) ts
        pure (L loc (HsExplicitListTy x ip ts'), concat hss)
      HsExplicitTupleTy x ip ts -> do
        (ts', hss) <- unzip <$> mapM (lower_ty decl_loc fam_name idx_ref caps) ts
        pure (L loc (HsExplicitTupleTy x ip ts'), concat hss)
      HsQualTy x (L cloc (HsContext ca cs)) b -> do
        (cs', hss) <- unzip <$> mapM (lower_ty decl_loc fam_name idx_ref caps) cs
        (b', hsb)  <- lower_ty decl_loc fam_name idx_ref caps b
        pure (L loc (HsQualTy x (L cloc (HsContext ca cs')) b'), concat hss ++ hsb)
      HsDocTy x t doc -> do
        (t', hs) <- lower_ty decl_loc fam_name idx_ref caps t
        pure (L loc (HsDocTy x t' doc), hs)
      HsIParamTy x n t -> do
        (t', hs) <- lower_ty decl_loc fam_name idx_ref caps t
        pure (L loc (HsIParamTy x n t'), hs)
      HsSpliceTy (HsUntypedSpliceTop mf inner) sp -> do
        (inner', hs) <- lower_ty decl_loc fam_name idx_ref caps inner
        pure (L loc (HsSpliceTy (HsUntypedSpliceTop mf inner') sp), hs)
      XHsType (HsTypeExistsRn fl v b) -> do
        (b', hs) <- lower_ty decl_loc fam_name idx_ref caps b
        pure (L loc (XHsType (HsTypeExistsRn fl v b')), hs)
      XHsType (HsTypeLetProductCheckRn con ar r) -> do
        (r', hs) <- lower_ty decl_loc fam_name idx_ref caps r
        pure (L loc (XHsType (HsTypeLetProductCheckRn con ar r')), hs)
      XHsType (HsTypeLetRn src lb@(L _ let_nm) rhs body) -> do
        (rhs', hs_rhs) <- lower_ty decl_loc fam_name idx_ref caps rhs
        if not (has_eqn_case body)
          then pure (L loc (XHsType (HsTypeLetRn src lb rhs' body)), hs_rhs)
          else if null hs_rhs && not (is_bare_var rhs')
            then do
              let body_sub = substRnNameInType (unitNameEnv let_nm rhs') body
              (body', hs_body) <- lower_ty decl_loc fam_name idx_ref caps body_sub
              pure (body', hs_rhs ++ hs_body)
            else do
              let caps' = filter (\(cn, _, _) -> cn /= let_nm) caps ++ [(let_nm, rhs', True)]
              (body', hs_body) <- lower_ty decl_loc fam_name idx_ref caps' body
              pure (L loc (XHsType (HsTypeLetRn src lb rhs' body')), hs_rhs ++ hs_body)
      XHsType (HsTypeCaseRn scrut rows) -> do
        (scrut', hs_scrut) <- lower_ty decl_loc fam_name idx_ref caps scrut
        idx <- readTcRef idx_ref
        writeTcRef idx_ref (idx + 1)
        helper_name <- newImplicitBinder fam_name $ \occ ->
          mkTcOcc ("$case:" ++ occNameString occ ++ ":" ++ show idx)
        scrut_param <- newSysName (mkTyVarOcc "$scrutinee")
        let bare_scrut_nm = case unLoc (ignoreParens scrut') of
              HsTyVar _ NotPromoted (L _ (WithUserRdr _ n)) -> Just n
              _ -> Nothing
            case_fvs  = freeRnNames (L loc (XHsType (HsTypeCaseRn scrut' rows)) :: LHsType GhcRn)
            used_caps = [ (cn, cexpr)
                        | (cn, cexpr, is_let) <- caps
                        , cn `elemNameSet` case_fvs
                        , not (is_let && Just cn == bare_scrut_nm) ]
            n_caps    = length used_caps
        header_cap_nms <- mapM (newSysName . nameOccName . fst) used_caps
        (helper_eqns, hs_rows_batches) <- unzip <$> forM rows (\(pat_nms, pat_ty, row_rhs) -> do
          let row_caps = [c | c@(cn, _, _) <- caps, cn `notElem` pat_nms]
          (row_rhs1, hs_row) <- lower_ty decl_loc fam_name idx_ref row_caps row_rhs
          lhs_cap_nms <- mapM (newSysName . nameOccName . fst) used_caps
          let cap_sub = mkNameEnv [ (cn, mk_var_ty ln)
                                  | ((cn, _), ln) <- zip used_caps lhs_cap_nms
                                  , cn `notElem` pat_nms
                                  , Just cn /= bare_scrut_nm ]
              row_rhs2 = substRnNameInType cap_sub row_rhs1
          (mb_alias, row_rhs3) <- case bare_scrut_nm of
            Just sn | sn `notElem` pat_nms, sn `elemNameSet` freeRnNames row_rhs2 -> do
              alias_nm <- newSysName (nameOccName sn)
              let r' = substRnNameInType (unitNameEnv sn (mk_var_ty alias_nm)) row_rhs2
              pure (Just (noLocA alias_nm), r')
            _ -> pure (Nothing, row_rhs2)
          let eqn_loc  = combineSrcSpans (getLocA pat_ty) (getLocA row_rhs)
              lhs_args = [HsValArg noExtField (mk_var_ty ln) | ln <- lhs_cap_nms]
                         ++ [HsValArg noExtField pat_ty]
              alias_rhs = L (getLoc row_rhs) $ XHsType $
                            HsTypeCaseAliasRn (fam_name, n_caps, mb_alias) row_rhs3
              feqn = FamEqn
                { feqn_ext    = noAnn
                , feqn_tycon  = noLocA helper_name
                , feqn_bndrs  = HsOuterImplicit { hso_ximplicit = lhs_cap_nms ++ pat_nms }
                , feqn_pats   = lhs_args
                , feqn_fixity = Prefix
                , feqn_rhs    = alias_rhs }
          pure (L (noAnnSrcSpan eqn_loc) feqn, hs_row))
        let helper_tvs  = HsQTvs { hsq_ext = []
                                 , hsq_explicit = map mk_plain_tvb (header_cap_nms ++ [scrut_param]) }
            helper_fam  = FamilyDecl
              { fdExt       = noAnn
              , fdInfo      = ClosedTypeFamily (noAnn, Nothing) (Just helper_eqns)
              , fdTopLevel  = TopLevel
              , fdLName     = noLocA helper_name
              , fdTyVars    = helper_tvs
              , fdFixity    = Prefix
              , fdResultSig = noLocA (NoSig noExtField)
              , fdInjectivityAnn = Nothing }
            helper_decl = L decl_loc (FamDecl noExtField helper_fam)
            helper_fvs  = delFromNameSet (freeRnExternalNames helper_eqns) helper_name
            call_head   = L loc (HsTyVar noAnn NotPromoted (noLocA (noUserRdr helper_name)))
            call_ty     = foldl' mkHsAppTy call_head ([cexpr | (_, cexpr) <- used_caps] ++ [scrut'])
        pure (call_ty, hs_scrut ++ concat hs_rows_batches ++ [(helper_decl, helper_fvs)])
      _ -> pure (L loc ty, [])

    freeRnNames :: Data a => a -> NameSet
    freeRnNames root = go emptyNameSet root
      where
        go :: Data a => NameSet -> a -> NameSet
        go bound thing
          | Just (_ :: SrcSpanAnnA) <- cast thing = emptyNameSet
          | Just (_ :: SrcSpanAnnN) <- cast thing = emptyNameSet
          | Just (_ :: SrcSpan)     <- cast thing = emptyNameSet
          | Just (_ :: Type)        <- cast thing = emptyNameSet
          | Just (nm :: Name)       <- cast thing
          = if nm `elemNameSet` bound then emptyNameSet else unitNameSet nm
          | Just (L _ (HsSpliceTy (HsUntypedSpliceTop _ inner) _)) <- (cast thing :: Maybe (LHsType GhcRn))
          = go bound inner
          | Just (L _ HsSpliceTy{}) <- (cast thing :: Maybe (LHsType GhcRn)) = emptyNameSet
          | Just (L _ (XHsType (HsTypeLetRn _ (L _ b) r body))) <- (cast thing :: Maybe (LHsType GhcRn))
          = go bound r `unionNameSet` go (extendNameSet bound b) body
          | Just (L _ (XHsType (HsTypeCaseRn scrut rows))) <- (cast thing :: Maybe (LHsType GhcRn))
          = go bound scrut `unionNameSet`
            unionNameSets [go (extendNameSetList bound ns) r | (ns, _, r) <- rows]
          | otherwise = unionNameSets (gmapQ (go bound) thing)

    freeRnExternalNames :: Data a => a -> NameSet
    freeRnExternalNames thing
      | Just (_ :: SrcSpanAnnA) <- cast thing = emptyNameSet
      | Just (_ :: SrcSpanAnnN) <- cast thing = emptyNameSet
      | Just (_ :: SrcSpan)     <- cast thing = emptyNameSet
      | Just (_ :: Type)        <- cast thing = emptyNameSet
      | Just (nm :: Name)       <- cast thing
      = if isExternalName nm then unitNameSet nm else emptyNameSet
      | Just (L _ (HsSpliceTy (HsUntypedSpliceTop _ inner) _)) <- (cast thing :: Maybe (LHsType GhcRn))
      = freeRnExternalNames inner
      | Just (L _ HsSpliceTy{}) <- (cast thing :: Maybe (LHsType GhcRn)) = emptyNameSet
      | otherwise = unionNameSets (gmapQ freeRnExternalNames thing)

    substRnNameInType :: NameEnv (LHsType GhcRn) -> LHsType GhcRn -> LHsType GhcRn
    substRnNameInType env root
      | isEmptyNameEnv env = root
      | otherwise          = go env root
      where
        go :: Data a => NameEnv (LHsType GhcRn) -> a -> a
        go sub thing
          | isEmptyNameEnv sub = thing
          | Just (_ :: SrcSpanAnnA) <- cast thing = thing
          | Just (_ :: SrcSpanAnnN) <- cast thing = thing
          | Just (_ :: SrcSpan)     <- cast thing = thing
          | Just (_ :: Name)        <- cast thing = thing
          | Just (_ :: Type)        <- cast thing = thing
          | Just (lty :: LHsType GhcRn) <- cast thing
          , Just lty' <- cast (go_lty sub lty) = lty'
          | otherwise = gmapT (go sub) thing

        go_lty sub orig@(L loc ty) = case ty of
          HsTyVar _ NotPromoted (L _ (WithUserRdr _ nm))
            | Just repl <- lookupNameEnv sub nm -> L loc (unLoc repl)
            | otherwise -> orig
          HsForAllTy x tele body ->
            let bs = case tele of
                  HsForAllVis   _ _ vs -> mapMaybe hsLTyVarName vs
                  HsForAllInvis _ _ vs -> mapMaybe hsLTyVarName vs
            in L loc (HsForAllTy x (go sub tele) (go_lty (delListFromNameEnv sub bs) body))
          HsForEachTy x vs body ->
            L loc (HsForEachTy x (go sub vs) (go_lty (delListFromNameEnv sub (mapMaybe hsLTyVarName vs)) body))
          HsSpliceTy (HsUntypedSpliceTop mf inner) sp ->
            L loc (HsSpliceTy (HsUntypedSpliceTop mf (go_lty sub inner)) sp)
          HsSpliceTy{} -> orig
          XHsType (HsTypeExistsRn fl v body) ->
            L loc (XHsType (HsTypeExistsRn fl (go sub v) (go_lty (delListFromNameEnv sub (maybeToList (hsLTyVarName v))) body)))
          XHsType (HsTypeLambdaQuoteRn vs body) ->
            L loc (XHsType (HsTypeLambdaQuoteRn (go sub vs) (go_lty (delListFromNameEnv sub (mapMaybe hsLTyVarName vs)) body)))
          XHsType (HsTypeLetRn src lb@(L _ b) r body) ->
            L loc (XHsType (HsTypeLetRn src lb (go_lty sub r) (go_lty (delFromNameEnv sub b) body)))
          XHsType (HsTypeCaseRn scrut rows) ->
            L loc (XHsType (HsTypeCaseRn (go_lty sub scrut)
              [ (ns, p, go_lty (delListFromNameEnv sub ns) r) | (ns, p, r) <- rows ]))
          _ -> gmapT (go sub) orig

-- | Free variables of standalone kind signatures.
newtype KindSig_FV_Env = KindSig_FV_Env (NameEnv FreeNames)

lookupKindSig_FV_Env :: KindSig_FV_Env -> Name -> FreeNames
lookupKindSig_FV_Env (KindSig_FV_Env e) name
  = fromMaybe emptyFNs (lookupNameEnv e name)

-- | Standalone kind signatures.
type KindSigEnv = NameEnv (LStandaloneKindSig GhcRn)

mkKindSig_fv_env :: [(LStandaloneKindSig GhcRn, FreeNames)] -> (KindSigEnv, KindSig_FV_Env)
mkKindSig_fv_env kisigs_w_fvs = (kisig_env, kisig_fv_env)
  where
    kisig_env = mapNameEnv fst compound_env
    kisig_fv_env = KindSig_FV_Env (mapNameEnv snd compound_env)
    compound_env :: NameEnv (LStandaloneKindSig GhcRn, FreeNames)
      = mkNameEnvWith (standaloneKindSigName . unLoc . fst) kisigs_w_fvs

getKindSigs :: [Name] -> KindSigEnv -> [LStandaloneKindSig GhcRn]
getKindSigs bndrs kisig_env = mapMaybe (lookupNameEnv kisig_env) bndrs

rnStandaloneKindSignatures
  :: NameSet  -- names of types and classes in the current TyClGroup
  -> [LStandaloneKindSig GhcPs]
  -> RnM [(LStandaloneKindSig GhcRn, FreeNames)]
rnStandaloneKindSignatures tc_names kisigs
  = do { let (no_dups, dup_kisigs) = removeDupsOn get_name kisigs
             get_name = standaloneKindSigName . unLoc
       ; mapM_ dupKindSig_Err dup_kisigs
       ; mapM (wrapLocFstMA (rnStandaloneKindSignature tc_names)) no_dups
       }

rnStandaloneKindSignature
  :: NameSet  -- names of types and classes in the current TyClGroup
  -> StandaloneKindSig GhcPs
  -> RnM (StandaloneKindSig GhcRn, FreeNames)
rnStandaloneKindSignature tc_names (StandaloneKindSig _ v ki)
  = do  { standalone_ki_sig_ok <- xoptM LangExt.StandaloneKindSignatures
        ; unless standalone_ki_sig_ok $
            addErr TcRnUnexpectedStandaloneKindSig
        ; new_v <- lookupSigCtxtOccRn (TopSigCtxt tc_names) SigLikeStandaloneKindSig v
        ; (new_ki, fvs) <- rnHsSigType (StandaloneKindSigCtx v) KindLevel ki
        ; return (StandaloneKindSig noExtField new_v new_ki, fvs)
        }

-- See Note [Dependency analysis of type and class decls]
depAnalTyClDecls :: [(Name, Name)]
                 -> GlobalRdrEnv
                 -> NameSet                         -- Names in the current HsGroup
                 -> KindSig_FV_Env                  -- FVs of standalone kind signatures
                 -> [(LTyClDecl GhcRn, FreeNames)]
                 -> [SCC (LTyClDecl GhcRn, NameSet)]
depAnalTyClDecls owner_edges rdr_env tc_names kisig_fv_env ds_w_fvs
  = stronglyConnCompFromEdgedVerticesUniq edges
  where
    owner_map = mkNameEnv owner_edges
    owner_edge name = maybe emptyNameSet unitNameSet (lookupNameEnv owner_map name)
    -- Build a graph where each node is a `TyClDecl` keyed by its name, and
    -- its `FreeNames` give rise to edges.
    -- Step (TCDEP3) of Note [Dependency analysis of type and class decls]
    edges :: [ Node Name (LTyClDecl GhcRn, NameSet) ]
    edges = [ DigraphNode (d, deps) name (nonDetEltsUniqSet deps)
              -- nonDetEltsUniqSet is OK to use here because the order of the edges
              -- has no effect on the result of stronglyConnCompFromEdgedVerticesUniq.
              -- See Note [Deterministic SCC] in GHC.Data.Graph.Directed.

            | (d, fvs) <- ds_w_fvs,
              let { name = tcdName (unLoc d)
                  ; kisig_fvs = lookupKindSig_FV_Env kisig_fv_env name
                  ; node_fvs = fvs `plusFN` kisig_fvs `plusFN` owner_edge name -- (TCDEP3.fvs_kisig)
                  ; deps = toParents rdr_env node_fvs `intersectFNs` tc_names
                      -- (toParents rdr_env) maps datacons to parent tycons (TCDEP3.fvs_parent),
                      -- (`intersectFNs` tc_names) filters out imported names (TCDEP3.fvs_nogbl).
                      -- See also Note [Prepare TyClGroup FVs]
                  }
            ]

toParents :: GlobalRdrEnv -> NameSet -> NameSet
toParents rdr_env ns
  = nonDetStrictFoldUniqSet add emptyNameSet ns
  -- It's OK to use a non-deterministic fold because we immediately forget the
  -- ordering by creating a set
  where
    add n s = extendNameSet s (getParent rdr_env n)

getParent :: GlobalRdrEnv -> Name -> Name
getParent rdr_env n
  = case lookupGRE_Name rdr_env n of
      Just gre -> case greParent gre of
                    ParentIs  { par_is = p } -> p
                    _                        -> n
      Nothing -> n

{- Note [Prepare TyClGroup FVs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The renamer returns, alongside each renamed type/class declaration or instance,
the set of its free variables:

  rnTyClDecl    :: TyClDecl GhcPs -> RnM (TyClDecl GhcRn, FreeNames)
  rnSrcInstDecl :: InstDecl GhcPs -> RnM (InstDecl GhcRn, FreeNames)

For example:

  type family F (a :: k)        -- FVs: {}
  data X = MkX Char (Maybe X)   -- FVs: {Char, Maybe, X}
  data Y = MkY X (Maybe Y)      -- FVs: {Maybe, Y, X}
  type instance F MkX = X       -- FVs: {F, MkX, X}
  type instance F MkY = Int     -- FVs: {F, MkY, Int}

This is almost what we need for dependency analysis (i.e. to figure out in which
order to check the declarations), but first we apply a few transformations:

* toParents rdr_env inst_fvs `intersectFVs` tc_names   -- in mkInstGroups
* toParents rdr_env node_fvs `intersectFVs` tc_names   -- in depAnalTyClDecls
* delFVs node_bndrs (plusFVs nodes_deps)               -- in rnTyClGroups

The cited lines of code are somewhat far apart; to see the big picture, refer
to Note [Dependency analysis of type and class decls], and more specifically
steps TCDEP3, TCDEP5, and TCDEP6.

The cumulative effect of these transformations is as follows:

* Data constructor names are replaced by the parent type constructors:
    {MkX} ==> {X}
  Part of the code:
    toParents rdr_env
  Reason:
    MkX does not get its own node in the dependency graph,
    so we cannot make an edge to it in `depAnalTyClDecls`

* Names defined outside the current HsGroup are filtered out:
    {Char,Maybe} ==> {}
  Part of the code:
    `intersectFVs` tc_names
  Reason:
    makes the NameSet smaller, so there are fewer subsequent lookups
    in `graphFromEdgedVertices` (GHC.Data.Graph.Directed)
    and in `isReadyTyClGroup`   (GHC.Tc.TyCl)

* Self-references are removed:
    {A,B,C} ==> {C}, iff in the TyClGroup that defines {A,B}
  Part of the code:
    delFVs node_bndrs
  Reason:
    avoids the problem that `isReadyTyClGroup` would otherwise consider
    a recursive TyClGroup to be blocked on itself
  Note:
    needs to happen after the SCC analysis because of
    mutually-recursive data types

These "prepared" FVs are the lexical dependencies of a TyClGroup that are stored
in the XCTyClGroup extension field:

  type family F (a :: k)        -- XCTyClGroup: {}
  data X = MkX Char (Maybe X)   -- XCTyClGroup: {}
  data Y = MkY X (Maybe Y)      -- XCTyClGroup: {X}
  type instance F MkX = X       -- XCTyClGroup: {F, X}
  type instance F MkY = Int     -- XCTyClGroup: {F, Y}

Before attempting to kind-check a TyClGroup, all of its lexical dependencies
need to be satisfied, i.e. there must be a TyThing in the TypeEnv for each of
these names.

Imported names {Char,Maybe} don't need to be explicitly included in the set of
lexical dependencies because `isReadyTyClGroup` can safely assume those are
definitely already in the env.
-}


{- ******************************************************
*                                                       *
       Role annotations
*                                                       *
****************************************************** -}

-- | Renames role annotations, returning them as the values in a NameEnv
-- and checks for duplicate role annotations.
-- It is quite convenient to do both of these in the same place.
-- See also Note [Role annotations in the renamer]
rnRoleAnnots :: NameSet
             -> [LRoleAnnotDecl GhcPs]
             -> RnM [LRoleAnnotDecl GhcRn]
rnRoleAnnots tc_names role_annots
  = do {  -- Check for duplicates *before* renaming, to avoid
          -- lumping together all the unboundNames
         let (no_dups, dup_annots) = removeDupsOn get_name role_annots
             get_name = roleAnnotDeclName . unLoc
       ; mapM_ dupRoleAnnotErr dup_annots
       ; mapM (wrapLocMA rn_role_annot1) no_dups }
  where
    rn_role_annot1 (RoleAnnotDecl _ tycon roles)
      = do {  -- the name is an *occurrence*, but look it up only in the
              -- decls defined in this group (see #10263)
             tycon' <- lookupSigCtxtOccRn (RoleAnnotCtxt tc_names)
                                          SigLikeRoleAnnotation
                                          tycon
           ; return $ RoleAnnotDecl noExtField tycon' roles }

dupRoleAnnotErr :: NonEmpty (LRoleAnnotDecl GhcPs) -> RnM ()
dupRoleAnnotErr list@(L loc _ :| _)
  = addErrAt (locA loc) (TcRnDuplicateRoleAnnot list)

dupKindSig_Err :: NonEmpty (LStandaloneKindSig GhcPs) -> RnM ()
dupKindSig_Err list@(L loc _ :| _)
  = addErrAt (locA loc) (TcRnDuplicateKindSig list)

{- Note [Role annotations in the renamer]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We must ensure that a type's role annotation is put in the same group as the
proper type declaration. This is because role annotations are needed during
type-checking when creating the type's TyCon. So, rnRoleAnnots builds a
NameEnv (LRoleAnnotDecl Name) that maps a name to a role annotation for that
type, if any. Then, this map can be used to add the role annotations to the
groups after dependency analysis.

This process checks for duplicate role annotations, where we must be careful
to do the check *before* renaming to avoid calling all unbound names duplicates
of one another.

The renaming process, as usual, might identify and report errors for unbound
names. This is done by using lookupSigCtxtOccRn in rnRoleAnnots (using
lookupGlobalOccRn led to #8485).
-}


{- ******************************************************
*                                                       *
       Dependency info for instances
*                                                       *
****************************************************** -}

----------------------------------------------------------
-- | Construct a @TyClGroup@ for each @InstDecl@.
-- Step (TCDEP6) of Note [Dependency analysis of type and class decls]
mkInstGroups :: GlobalRdrEnv
             -> NameSet
             -> [(LInstDecl GhcRn, FreeNames)]
             -> [TyClGroup GhcRn]
mkInstGroups rdr_env tc_names inst_ds_fvs
  = [ mk_inst_group deps inst_decl
    | (inst_decl, inst_fvs) <- inst_ds_fvs
    , let deps = toParents rdr_env inst_fvs `intersectFNs` tc_names ]
            -- (toParents rdr_env) maps datacons to parent tycons,
            -- (`intersectFNs` tc_names) filters out imported names.
            -- See Note [Prepare TyClGroup FVs]
  where
    mk_inst_group :: NameSet -> LInstDecl GhcRn -> TyClGroup GhcRn
    mk_inst_group deps inst_d =
      TyClGroup { group_ext = deps
                , group_tyclds = []
                , group_kisigs = []
                , group_roles  = []
                , group_instds = [inst_d] }

{- ******************************************************
*                                                       *
         Renaming a type or class declaration
*                                                       *
****************************************************** -}

rnTyClDecl :: TyClDecl GhcPs
           -> RnM (TyClDecl GhcRn, FreeNames)

-- All flavours of top-level type family declarations ("type family", "newtype
-- family", and "data family")
rnTyClDecl (FamDecl { tcdFam = fam })
  = do { (fam', fvs) <- rnFamDecl Nothing fam
       ; return (FamDecl noExtField fam', fvs) }

rnTyClDecl (SynDecl { tcdLName = tycon, tcdTyVars = tyvars,
                      tcdFixity = fixity, tcdRhs = rhs })
  = do { tycon' <- lookupLocatedTopBndrRnN WL_TyCon tycon
       ; let kvs = extractHsTyRdrTyVarsKindVars rhs
             doc = TySynCtx tycon
       ; traceRn "rntycl-ty" (ppr tycon <+> ppr kvs)
       ; bindHsQTyVars doc Nothing kvs tyvars $ \ tyvars' free_rhs_kvs ->
    do { mapM_ warn_implicit_kvs (nubL free_rhs_kvs)
       ; (rhs', fvs) <- rnTySyn doc rhs
       ; return (SynDecl { tcdLName = tycon', tcdTyVars = tyvars'
                         , tcdFixity = fixity
                         , tcdRhs = rhs', tcdSExt = fvs }, fvs) } }
  where
    warn_implicit_kvs :: LocatedN RdrName -> RnM ()
    warn_implicit_kvs kv =
      addDiagnosticAt (getLocA kv) (TcRnImplicitRhsQuantification kv)

-- "data", "newtype" declarations
rnTyClDecl (DataDecl
    { tcdLName = tycon, tcdTyVars = tyvars,
      tcdFixity = fixity,
      tcdDataDefn = defn@HsDataDefn{ dd_cons = cons, dd_kindSig = kind_sig},
      tcdModifiers = mods })
  = do { tycon' <- lookupLocatedTopBndrRnN WL_TyCon tycon
       ; let kvs = extractDataDefnKindVars defn
             doc = TyDataCtx tycon
             new_or_data = dataDefnConsNewOrData cons
       ; traceRn "rntycl-data" (ppr tycon <+> ppr kvs)
       ; bindHsQTyVars doc Nothing kvs tyvars $ \ tyvars' free_rhs_kvs ->
    do { let record_parent
               | null mods
               , Just parameters <- traverse required_parameter (hsq_explicit tyvars')
               = Just (foldl' nlHsAppTy (nlHsTyVar NotPromoted (unLoc tycon'))
                           (map (nlHsTyVar NotPromoted) parameters))
               | otherwise = Nothing
             required_parameter binder@(L _ HsTvb{tvb_flag = HsBndrRequired{}}) = hsLTyVarName binder
             required_parameter _ = Nothing
       ; (defn', fvs) <- rnDataDefn record_parent doc defn
       ; cusk <- data_decl_has_cusk tyvars' new_or_data (null free_rhs_kvs) kind_sig
       ; let rn_info = DataDeclRn { tcdDataCusk = cusk
                                  , tcdFVs      = fvs }
       ; traceRn "rndata" (ppr tycon <+> ppr cusk <+> ppr free_rhs_kvs)
       ; (mods', mods_fvs) <- rnModifiersContextAndWarn doc mods
       ; return (DataDecl { tcdLName    = tycon'
                          , tcdTyVars   = tyvars'
                          , tcdFixity   = fixity
                          , tcdDataDefn = defn'
                          , tcdDExt     = rn_info
                          , tcdModifiers = mods' }, fvs `plusFN` mods_fvs) } }

rnTyClDecl (ClassDecl { tcdCtxt = context, tcdLName = lcls,
                        tcdTyVars = tyvars, tcdFixity = fixity,
                        tcdFDs = fds,
                        tcdDecls = decls,
                        tcdModifiers = modifiers})
  = do  { let HsNestedGroup { ng_meths = mbinds, ng_sigs = sigs, ng_ats = ats
                            , ng_tyfam_insts = at_defs, ng_docs = docs} = partitionBindsAndSigs decls
        ; lcls' <- lookupLocatedTopBndrRnN WL_TyCon lcls
        ; let cls' = unLoc lcls'
              kvs = []  -- No scoped kind vars except those in
                        -- kind signatures on the tyvars

        -- Tyvars scope over superclass context and method signatures
        ; ((tyvars', context', fds', ats'), stuff_fvs)
            <- bindHsQTyVars cls_doc Nothing kvs tyvars $ \ tyvars' _ -> do
                  -- Checks for distinct tyvars
             { (context', cxt_fvs) <- rnMaybeContext cls_doc context
             ; fds'  <- rnFds fds
                         -- The fundeps have no free variables
             ; (ats', fv_ats) <- rnATDecls cls' (hsAllLTyVarNames tyvars') ats
             ; let fvs = cxt_fvs     `plusFN`
                         fv_ats
             ; return ((tyvars', context', fds', ats'), fvs) }

        ; (at_defs', fv_at_defs) <- rnList (rnTyFamDefltDecl cls') at_defs

        -- No need to check for duplicate associated type decls
        -- since that is done by GHC.Rename.Names.extendGlobalRdrEnvRn

        -- Check the signatures
        -- First process the class op sigs (op_sigs), then the fixity sigs (non_op_sigs).
        ; let sig_rdr_names_w_locs =
                [op | L _ (ClassOpSig _ False ops _) <- sigs
                    , op <- ops]
        ; checkDupRdrNames sig_rdr_names_w_locs
                -- Typechecker is responsible for checking that we only
                -- give default-method bindings for things in this class.
                -- The renamer *could* check this for class decls, but can't
                -- for instance decls.

        -- The newLocals call is tiresome: given a generic class decl
        --      class C a where
        --        op :: a -> a
        --        op {| x+y |} (Inl a) = ...
        --        op {| x+y |} (Inr b) = ...
        --        op {| a*b |} (a*b)   = ...
        -- we want to name both "x" tyvars with the same unique, so that they are
        -- easy to group together in the typechecker.
        ; (mbinds', sigs', meth_fvs)
            <- rnMethodBinds True cls' (hsAllLTyVarNames tyvars') mbinds sigs
                -- No need to check for duplicate method signatures
                -- since that is done by GHC.Rename.Names.extendGlobalRdrEnvRn
                -- and the methods are already in scope

        ; (modifiers', mods_fvs) <- rnModifiersContextAndWarn cls_doc modifiers
        ; let all_fvs = meth_fvs `plusFN` stuff_fvs `plusFN` fv_at_defs `plusFN` mods_fvs
        ; docs' <- traverse rnLDocDecl docs
        ; return (ClassDecl { tcdCtxt = context', tcdLName = lcls',
                              tcdTyVars = tyvars', tcdFixity = fixity,
                              tcdFDs = fds',
                              tcdDecls = [], -- See Note [Pass-sensitive decls for ClassDecls/ClsInstDecls]
                              tcdCExt = (HsNestedGroup { ng_sigs          = sigs',
                                                         ng_meths         = mbinds',
                                                         ng_ats           = ats',
                                                         ng_tyfam_insts   = at_defs',
                                                         ng_docs          = docs',
                                                         ng_datafam_insts = [] -- Not used in a ClassDecl
                                                         },
                              all_fvs), tcdModifiers = modifiers' },
                  all_fvs ) }
  where
    cls_doc  = ClassDeclCtx lcls

-- Does the data type declaration include a CUSK?
data_decl_has_cusk :: LHsQTyVars (GhcPass p) -> NewOrData -> Bool -> Maybe (LHsKind (GhcPass p')) -> RnM Bool
data_decl_has_cusk tyvars new_or_data no_rhs_kvs kind_sig = do
  { -- See Note [Unlifted Newtypes and CUSKs], and for a broader
    -- picture, see Note [Implementation of UnliftedNewtypes].
  ; unlifted_newtypes <- xoptM LangExt.UnliftedNewtypes
  ; let non_cusk_newtype
          | NewType <- new_or_data =
              unlifted_newtypes && isNothing kind_sig
          | otherwise = False
    -- See Note [CUSKs: complete user-supplied kind signatures] in GHC.Hs.Decls
  ; return $ hsTvbAllKinded tyvars && no_rhs_kvs && not non_cusk_newtype
  }

{- Note [Unlifted Newtypes and CUSKs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When unlifted newtypes are enabled, a newtype must have a kind signature
in order to be considered have a CUSK. This is because the flow of
kind inference works differently. Consider:

  newtype Foo = FooC Int

When UnliftedNewtypes is disabled, we decide that Foo has kind
`TYPE 'LiftedRep` without looking inside the data constructor. So, we
can say that Foo has a CUSK. However, when UnliftedNewtypes is enabled,
we fill in the kind of Foo as a metavar that gets solved by unification
with the kind of the field inside FooC (that is, Int, whose kind is
`TYPE 'LiftedRep`). But since we have to look inside the data constructors
to figure out the kind signature of Foo, it does not have a CUSK.

See Note [Implementation of UnliftedNewtypes] for where this fits in to
the broader picture of UnliftedNewtypes.
-}

-- "type" and "type instance" declarations
rnTySyn :: HsDocContext -> LHsType GhcPs -> RnM (LHsType GhcRn, FreeNames)
rnTySyn doc rhs = rnLHsType doc rhs

rnDataDefn :: Maybe (LHsType GhcRn) -> HsDocContext -> HsDataDefn GhcPs
           -> RnM (HsDataDefn GhcRn, FreeNames)
rnDataDefn record_parent doc (HsDataDefn { dd_cType = cType, dd_ctxt = context, dd_cons = condecls
                           , dd_kindSig = m_sig, dd_derivs = derivs })
  = do  { -- DatatypeContexts (i.e., stupid contexts) can't be combined with
          -- GADT syntax. See Note [The stupid context] in GHC.Core.DataCon.
          checkTc (h98_style || null (hsc_ctxt $ fromMaybeContext context))
                  (TcRnStupidThetaInGadt doc)

        -- Check restrictions on "type data" declarations.
        -- See Note [Type data declarations].
        ; when (isTypeDataDefnCons condecls) check_type_data

        ; (m_sig', sig_fvs) <- case m_sig of
             Just sig -> first Just <$> rnLHsKind doc sig
             Nothing  -> return (Nothing, emptyFNs)
        ; (context', fvs1) <- rnMaybeContext doc context
        ; (derivs',  fvs3) <- rn_derivs derivs

        -- For the constructor declarations, drop the LocalRdrEnv
        -- in the GADT case, where the type variables in the declaration
        -- do not scope over the constructor signatures
        -- data T a where { T1 :: forall b. b-> b }
        ; let zap_lcl_env thing
                | h98_style = thing
                | otherwise = do
                    -- Start tracking again for the constructors' own binders.
                    warn_uses <- woptM Opt_WarnPunUses
                    warn_bindings <- woptM Opt_WarnPunBindings
                    let rdr_env | warn_uses || warn_bindings = trackPunScopes emptyLocalRdrEnv
                                | otherwise = emptyLocalRdrEnv
                    setLocalRdrEnv rdr_env thing
        ; let retained_parent
                | DataTypeCons False (_ : _) <- condecls
                , Just owner <- record_parent
                = Just $ if | isJust context -> Left RetainedRecordDatatypeContext
                            | isJust cType   -> Left RetainedRecordCType
                            | isJust m_sig   -> Left RetainedRecordKindSig
                            | otherwise      -> Right owner
                | otherwise = Nothing
        ; (condecls', con_fvs) <- zap_lcl_env $ rnConDecls retained_parent condecls
           -- No need to check for duplicate constructor decls
           -- since that is done by GHC.Rename.Names.extendGlobalRdrEnvRn

        ; let all_fvs = fvs1 `plusFN` fvs3 `plusFN`
                        con_fvs `plusFN` sig_fvs
        ; return ( HsDataDefn { dd_ext = noAnn
                              , dd_cType = fmap rn_ctype <$> cType
                              , dd_ctxt = context'
                              , dd_kindSig = m_sig'
                              , dd_cons = condecls'
                              , dd_derivs = derivs' }
                 , all_fvs )
        }
  where
    rn_ctype :: CType GhcPs -> CType GhcRn
    rn_ctype (CType x y z) = CType x (renameHeader <$> y) z
    h98_style = not $ anyLConIsGadt condecls  -- Note [Stupid theta]

    rn_derivs ds
      = do { deriv_strats_ok <- xoptM LangExt.DerivingStrategies
           ; failIfTc (lengthExceeds ds 1 && not deriv_strats_ok)
               TcRnIllegalMultipleDerivClauses
           ; (ds', fvs) <- mapFvRn (rnLHsDerivingClause doc) ds
           ; return (ds', fvs) }

    -- Given a "type data" declaration, check that the TypeData extension
    -- is enabled and check restrictions (R1), (R2), (R3) and (R5)
    -- on the declaration.  See Note [Type data declarations].
    check_type_data
      = do { unlessXOptM LangExt.TypeData $ failWith TcRnIllegalTypeData
           ; unless (null (hsc_ctxt $ fromMaybeContext context)) $
               failWith $ TcRnTypeDataForbids TypeDataForbidsDatatypeContexts
           ; mapM_ (addLocM check_type_data_condecl) condecls
           ; unless (null derivs) $
               failWith $ TcRnTypeDataForbids TypeDataForbidsDerivingClauses
           }

    -- Check restrictions (R2) and (R3) on a "type data" constructor.
    -- See Note [Type data declarations].
    check_type_data_condecl :: ConDecl GhcPs -> RnM ()
    check_type_data_condecl condecl
      = do {
           ; when (has_labelled_fields condecl) $
               failWith $ TcRnTypeDataForbids TypeDataForbidsLabelledFields
           ; when (has_field_annotations condecl) $
               failWith $ TcRnTypeDataForbids TypeDataForbidsFieldAnnotations
           }

    has_labelled_fields (ConDeclGADT { con_g_args = RecConGADT _ _ }) = True
    has_labelled_fields (ConDeclH98 { con_args = RecCon _ flds })
      = not (null (unLoc flds))
    has_labelled_fields _ = False

    has_field_annotations condecl
      = not (all unannotated (con_arg_fields condecl))
      where
        unannotated (CDF { cdf_bang = NoSrcStrict
                         , cdf_unpack = NoSrcUnpack
                         , cdf_multiplicity = HsModifiedFunArr _ [] (HsStandardArr _)
                         , cdf_type = ty })
          -- The parsed fields after a telescope still carry their bangs
          -- in the field type. The prefix parser already split those bangs.
          = case unLoc ty of
              XHsType HsBangTy{} -> False
              _                  -> True
        unannotated _ = False

    con_arg_fields (ConDeclGADT { con_g_args = details@(PrefixConGADT _ args)
                               , con_res_ty = result })
      = args ++ case HsDecls.splitGadtInterior details result of
                  Just (groups, _) -> [field | Right field <- groups]
                  Nothing          -> []
    con_arg_fields (ConDeclH98 { con_args = PrefixCon _ args }) = args
    con_arg_fields (ConDeclH98 { con_args = InfixCon _ arg1 arg2 }) = [arg1, arg2]
    con_arg_fields _ = []

{-
Note [Type data declarations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With the TypeData extension (GHC proposal #106), one can write `type data`
declarations, like

    type data Nat = Zero | Succ Nat

or equivalently in GADT style:

    type data Nat where
        Zero :: Nat
        Succ :: Nat -> Nat

This defines the constructors `Zero` and `Succ` in the TcCls namespace
(type constructors and classes) instead of the Data namespace (data
constructors).  This contrasts with the DataKinds extension, which
allows constructors defined in the Data namespace to be promoted to the
TcCls namespace at the point of use in a type.

Type data declarations have the syntax of `data` declarations (but not
`newtype` declarations), either ordinary algebraic data types or GADTs,
preceded by `type`, with the following restrictions:

(R0) 'data' decls only, not 'newtype' decls.  This is checked by
     the parser.

(R1) There are no data type contexts (even with the DatatypeContexts
     extension).

(R2) There are no labelled fields.  Perhaps these could be supported
     using type families, but they are omitted for now.

(R3) There are no strictness, unpackedness or multiplicity annotations
     (!, ~, {-# UNPACK #-}, {-# NOUNPACK #-}, %m ->, ⊸), because they
     don't make sense at the type level.

(R4) The types of the constructors contain only equality constraints.

(R5) There are no deriving clauses.

The data constructors of a `type data` declaration obey the following
Core invariant:

(I1) The data constructors of a `type data` declaration may be mentioned in
     /types/, but never in /terms/ or the /pattern of a case alternative/.

Wrinkles:

(W0) Wrappers.  The data constructor of a `type data` declaration has a worker
     (like every data constructor) but does /not/ have a wrapper.  Wrappers
     only make sense for value-level data constructors. Indeed, the worker Id
     is never used (invariant (I1)), so it barely makes sense to talk about
     the worker. A `type data` constructor only shows up in types, where it
     appears as a TyCon, specifically a PromotedDataCon -- no Id in sight.
     See #24620 for an example of what happens if you accidentally include
     a wrapper.

     See `wrapped_reqd` in GHC.Types.Id.Make.mkDataConRep` for the place where
     this check is implemented.

     This specifically includes `type data` declarations implemented as GADTs,
     such as this example from #22948:

        type data T a where
          A :: T Int
          B :: T a

     If `T` were an ordinary `data` declaration, then `A` would have a wrapper
     to account for the GADT-like equality in its return type. Because `T` is
     declared as a `type data` declaration, however, the wrapper is omitted.

(W1) To prevent users from conjuring up `type data` values at the term level,
     we disallow using the tagToEnum# function on a type headed by a `type
     data` type. For instance, GHC will reject this code:

       type data Letter = A | B | C

       f :: Letter
       f = tagToEnum# 0#

     See `GHC.Tc.Gen.App.checkTagToEnum`, specifically `check_enumeration`.

(W2) Although `type data` data constructors do not exist at the value level,
     it is still possible to match on a value whose type is headed by a `type data`
     type constructor, such as this example from #22964:

       type data T a where
         A :: T Int
         B :: T a

       f :: T a -> ()
       f x = case x of {}

     And yet we must guarantee invariant (I1). This has three consequences:

     (W2a) During checking the coverage of `f`'s pattern matches, we treat `T`
           as if it were an empty data type so that GHC does not warn the user
           to match against `A` or `B`. (Otherwise, you end up with the bug
           reported in #22964.)  See GHC.HsToCore.Pmc.Solver.vanillaCompleteMatchTC.

     (W2b) In `GHC.Core.Utils.refineDataAlt`, do /not/ fill in the DEFAULT case
           with the data constructor, else (I1) is violated. See GHC.Core.Utils
           Note [Refine DEFAULT case alternatives] Exception 2

     (W2c) In `GHC.Core.Opt.ConstantFold.caseRules`, we do not want to transform
              case dataToTagLarge# x of t -> blah
           into
              case x of { A -> ...; B -> .. }
           because again that conjures up the type-level-only data constructors
           `A` and `B` in a pattern, violating (I1) (#23023).
           So we check for "type data" TyCons before applying this
           transformation.  (In practice, this doesn't matter because
           we also refuse to solve DataToTag instances at types
           corresponding to type data declarations.  See rule C1 from
           Note [DataToTag overview] in GHC.Tc.Instance.Class.)

The main parts of the implementation are:

* The parser recognizes `type data` (but not `type newtype`); this ensures (R0).

* During the initial construction of the AST,
  GHC.Parser.PostProcess.checkNewOrData sets the `Bool` argument of the
  `DataTypeCons` inside a `HsDataDefn` to mark a `type data` declaration.
  It also puts the the constructor names (`Zero` and `Succ` in our
  example) in the TcCls namespace.

* GHC.Rename.Module.rnDataDefn calls `check_type_data` on these
  declarations, which checks that the TypeData extension is enabled and
  checks restrictions (R1), (R2), (R3) and (R5).  They could equally
  well be checked in the typechecker, but we err on the side of catching
  imposters early.

* GHC.Tc.TyCl.checkValidDataCon checks restriction (R4) on these declarations.

* When beginning to type check a mutually recursive group of declarations,
  the `type data` constructors (`Zero` and `Succ` in our example) are
  added to the type-checker environment as `APromotionErr TyConPE` by
  GHC.Tc.TyCl.mkPromotionErrorEnv, so they cannot be used within the
  recursive group.  This mirrors the DataKinds behaviour described
  at Note [Recursion and promoting data constructors] in GHC.Tc.TyCl.
  For example, this is rejected:

    type data T f = K (f (K Int)) -- illegal: tycon K is recursively defined

* The `type data` data type, such as `Nat` in our example, is represented
  by a `TyCon` that is an `AlgTyCon`, but its `AlgTyConRhs` has the
  `is_type_data` field set.

* The constructors of the data type, `Zero` and `Succ` in our example,
  are each represented by a `DataCon` as usual.  That `DataCon`'s
  `dcPromotedField` is a `TyCon` (for `Zero`, say) that you can use
  in a type.

* After a `type data` declaration has been type-checked, the
  type-checker environment entry (a `TyThing`) for each constructor
  (`Zero` and `Succ` in our example) is
  - just an `ATyCon` for the promoted type constructor,
  - not the bundle (`ADataCon` for the data con, `AnId` for the work id,
    wrap id) required for a normal data constructor
  See GHC.Types.TyThing.implicitTyConThings.

* GHC.Core.TyCon.isDataKindsPromotedDataCon ignores promoted constructors
  from `type data`, which do not use the distinguishing quote mark added
  to constructors promoted by DataKinds.

* GHC.Core.TyCon.isBoxedDataTyCon ignores types coming from a `type data`
  declaration (by checking the `is_type_data` field), so that these do
  not contribute executable code such as constructor wrappers.

* The `is_type_data` field is copied into a Boolean argument
  of the `IfDataTyCon` constructor of `IfaceConDecls` by
  GHC.Iface.Make.tyConToIfaceDecl.

* The Template Haskell `Dec` type has an constructor `TypeDataD` for
  `type data` declarations.  When these are converted back to Hs types
  in a splice, the constructors are placed in the TcCls namespace.

-}

rnLHsDerivingClause :: HsDocContext -> LHsDerivingClause GhcPs
                    -> RnM (LHsDerivingClause GhcRn, FreeNames)
rnLHsDerivingClause doc
                (L loc (HsDerivingClause
                              { deriv_clause_ext = noExtField
                              , deriv_clause_strategy = dcs
                              , deriv_clause_tys = dct }))
  = do { (dcs', dct', fvs)
           <- rnLDerivStrategy doc dcs $ rn_deriv_clause_tys dct
       ; pure ( L loc (HsDerivingClause { deriv_clause_ext = noExtField
                                        , deriv_clause_strategy = dcs'
                                        , deriv_clause_tys = dct' })
              , fvs ) }
  where
    rn_deriv_clause_tys :: LDerivClauseTys GhcPs
                        -> RnM (LDerivClauseTys GhcRn, FreeNames)
    rn_deriv_clause_tys (L l dct) = case dct of
      DctSingle x ty -> do
        (ty', fvs) <- rn_clause_pred ty
        pure (L l (DctSingle x ty'), fvs)
      DctMulti x tys -> do
        (tys', fvs) <- mapFvRn rn_clause_pred tys
        pure (L l (DctMulti x tys'), fvs)

    rn_clause_pred :: LHsSigType GhcPs -> RnM (LHsSigType GhcRn, FreeNames)
    rn_clause_pred pred_ty = do
      checkInferredVars doc pred_ty
      ret@(pred_ty', _) <- rnHsSigType doc TypeLevel pred_ty
      -- Check if there are any nested `forall`s, which are illegal in a
      -- `deriving` clause.
      -- See Note [No nested foralls or contexts in instance types]
      -- (Wrinkle: Derived instances) in GHC.Hs.Type.
      addNoNestedForallsContextsErr doc NFC_DerivedClassType
        (getLHsInstDeclHead pred_ty')
      pure ret

rnLDerivStrategy :: forall a.
                    HsDocContext
                 -> Maybe (LDerivStrategy GhcPs)
                 -> RnM (a, FreeNames)
                 -> RnM (Maybe (LDerivStrategy GhcRn), a, FreeNames)
rnLDerivStrategy doc mds thing_inside
  = case mds of
      Nothing -> boring_case Nothing
      Just (L loc ds) ->
        setSrcSpanA loc $ do
          (ds', thing, fvs) <- rn_deriv_strat ds
          pure (Just (L loc ds'), thing, fvs)
  where
    rn_deriv_strat :: DerivStrategy GhcPs
                   -> RnM (DerivStrategy GhcRn, a, FreeNames)
    rn_deriv_strat ds = do
      let extNeeded :: LangExt.Extension
          extNeeded
            | ViaStrategy{} <- ds
            = LangExt.DerivingVia
            | otherwise
            = LangExt.DerivingStrategies

      unlessXOptM extNeeded $
        failWith $ TcRnIllegalDerivStrategy ds

      case ds of
        StockStrategy    _ -> boring_case (StockStrategy noExtField)
        AnyclassStrategy _ -> boring_case (AnyclassStrategy noExtField)
        NewtypeStrategy  _ -> boring_case (NewtypeStrategy noExtField)
        ViaStrategy (XViaStrategyPs _ via_ty) ->
          do checkInferredVars doc via_ty
             (via_ty', fvs1) <- rnHsSigType doc TypeLevel via_ty
             let HsSig { sig_bndrs = via_outer_bndrs
                       , sig_body  = via_body } = unLoc via_ty'
                 via_tvs = hsOuterTyVarNames via_outer_bndrs
             -- Check if there are any nested `forall`s, which are illegal in a
             -- `via` type.
             -- See Note [No nested foralls or contexts in instance types]
             -- (Wrinkle: Derived instances) in GHC.Hs.Type.
             addNoNestedForallsContextsErr doc
               NFC_ViaType via_body
             (thing, fvs2) <- bindLocalNamesFV via_tvs thing_inside
             pure (ViaStrategy via_ty', thing, fvs1 `plusFN` fvs2)

    boring_case :: ds -> RnM (ds, a, FreeNames)
    boring_case ds = do
      (thing, fvs) <- thing_inside
      pure (ds, thing, fvs)

rnFamDecl :: Maybe (Name, [Name])
                        -- Just (cls, cls_tvs) => this FamilyDecl is nested
                        --             inside an *class decl* for cls
                        --             used for associated types
          -> FamilyDecl GhcPs
          -> RnM (FamilyDecl GhcRn, FreeNames)
rnFamDecl mb_cls (FamilyDecl { fdLName = tycon, fdTyVars = tyvars
                             , fdTopLevel = toplevel
                             , fdFixity = fixity
                             , fdInfo = info, fdResultSig = res_sig
                             , fdInjectivityAnn = injectivity })
  = do { tycon' <- lookupLocatedTopBndrRnN WL_TyCon tycon
       ; ((tyvars', res_sig', injectivity'), fv1) <-
            bindHsQTyVars doc mb_cls kvs tyvars $ \ tyvars' _ ->
            do { let rn_sig = rnFamResultSig doc
               ; (res_sig', fv_kind) <- wrapLocFstMA rn_sig res_sig
               ; injectivity' <- traverse (rnInjectivityAnn tyvars' res_sig')
                                          injectivity
               ; return ( (tyvars', res_sig', injectivity') , fv_kind ) }
       ; (info', fv2) <- rn_info info
       ; return (FamilyDecl { fdExt = noAnn
                            , fdLName = tycon', fdTyVars = tyvars'
                            , fdTopLevel = toplevel
                            , fdFixity = fixity
                            , fdInfo = info', fdResultSig = res_sig'
                            , fdInjectivityAnn = injectivity' }
                , fv1 `plusFN` fv2) }
  where
     doc = TyFamilyCtx tycon
     kvs = extractRdrKindSigVars res_sig

     ----------------------
     rn_info :: FamilyInfo GhcPs -> RnM (FamilyInfo GhcRn, FreeNames)
     rn_info (ClosedTypeFamily anns (Just eqns))
       = do { (eqns', fvs)
                <- rnList (rnTyFamInstEqn (NonAssocTyFamEqn ClosedTyFam)) eqns
                                          -- no class context
            ; return (ClosedTypeFamily (anns, Nothing) (Just eqns'), fvs) }
     rn_info (ClosedTypeFamily anns Nothing)
       = return (ClosedTypeFamily (anns, Nothing) Nothing, emptyFNs)
     rn_info (OpenTypeFamily x) = return (OpenTypeFamily x, emptyFNs)
     rn_info (DataFamily x)     = return (DataFamily x, emptyFNs)

rnFamResultSig :: HsDocContext
               -> FamilyResultSig GhcPs
               -> RnM (FamilyResultSig GhcRn, FreeNames)
rnFamResultSig _ (NoSig _)
   = return (NoSig noExtField, emptyFNs)
rnFamResultSig doc (KindSig _ kind)
   = do { (rndKind, ftvs) <- rnLHsKind doc kind
        ;  return (KindSig noExtField rndKind, ftvs) }
rnFamResultSig doc (TyVarSig _ tvbndr)
   = do { -- `TyVarSig` tells us that user named the result of a type family by
          -- writing `= tyvar` or `= (tyvar :: kind)`. In such case we want to
          -- be sure that the supplied result name is not identical to an
          -- already in-scope type variable from an enclosing class.
          --
          --  Example of disallowed declaration:
          --         class C a b where
          --            type F b = a | a -> b
          rdr_env <- getLocalRdrEnv

       ; case hsBndrVar (unLoc tvbndr) of
          HsBndrWildCard _ ->
            -- See Note [Wildcard binders in disallowed contexts] in GHC.Hs.Type
            addErrAt (getLocA tvbndr) $
              TcRnIllegalWildcardInType Nothing WildcardBndrInTyFamResultVar
          HsBndrVar _ (L _ resName) ->
            when (resName `elemLocalRdrEnv` rdr_env) $
            addErrAt (getLocA tvbndr) $
              TcRnShadowedTyVarNameInFamResult resName

       ; bindLHsTyVarBndr doc Nothing -- This might be a lie, but it's used for
                                      -- scoping checks that are irrelevant here
                          tvbndr $ \ tvbndr' ->
         return (TyVarSig noExtField tvbndr', maybe emptyFNs unitFN (hsLTyVarName tvbndr')) }

-- Note [Renaming injectivity annotation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- During renaming of injectivity annotation we have to make several checks to
-- make sure that it is well-formed.  At the moment injectivity annotation
-- consists of a single injectivity condition, so the terms "injectivity
-- annotation" and "injectivity condition" might be used interchangeably.  See
-- Note [Injectivity annotation] for a detailed discussion of currently allowed
-- injectivity annotations.
--
-- Checking LHS is simple because the only type variable allowed on the LHS of
-- injectivity condition is the variable naming the result in type family head.
-- Example of disallowed annotation:
--
--     type family Foo a b = r | b -> a
--
-- Verifying RHS of injectivity consists of checking that:
--
--  1. only variables defined in type family head appear on the RHS (kind
--     variables are also allowed).  Example of disallowed annotation:
--
--        type family Foo a = r | r -> b
--
--  2. for associated types the result variable does not shadow any of type
--     class variables. Example of disallowed annotation:
--
--        class Foo a b where
--           type F a = b | b -> a
--
-- Breaking any of these assumptions results in an error.

-- | Rename injectivity annotation. Note that injectivity annotation is just the
-- part after the "|".  Everything that appears before it is renamed in
-- rnFamDecl.
rnInjectivityAnn :: LHsQTyVars GhcRn           -- ^ Type variables declared in
                                               --   type family head
                 -> LFamilyResultSig GhcRn     -- ^ Result signature
                 -> LInjectivityAnn GhcPs      -- ^ Injectivity annotation
                 -> RnM (LInjectivityAnn GhcRn)
rnInjectivityAnn tvBndrs (L _ (TyVarSig _ resTv))
                 (L srcSpan (InjectivityAnn x injFrom injTo))
 = do
   { (injDecl'@(L _ (InjectivityAnn _ injFrom' injTo')), rn_errors)
          <- askErrsFound $
             bindLocalNames (maybeToList (hsLTyVarName resTv)) $
             -- The return type variable scopes over the injectivity annotation
             -- e.g.   type family F a = (r::*) | r -> a
             do { injFrom' <- fmap greName <$> rnLTyVar injFrom
                ; injTo'   <- mapM (fmap (fmap greName) . rnLTyVar) injTo
                -- Note: srcSpan is unchanged, but typechecker gets
                -- confused, l2l call makes it happy
                ; return $ L (l2l srcSpan) (InjectivityAnn x injFrom' injTo') }

   ; let tvNames  = Set.fromList $ hsAllLTyVarNames tvBndrs

   ; case hsLTyVarName resTv of { Nothing -> return ()
                                ; Just resName -> do {

   ; let -- See Note [Renaming injectivity annotation]
         lhsValid = EQ == (stableNameCmp resName (unLoc injFrom'))
         rhsValid = Set.fromList (map unLoc injTo') `Set.difference` tvNames

   -- if renaming of type variables ended with errors (eg. there were
   -- not-in-scope variables) don't check the validity of injectivity
   -- annotation. This gives better error messages.
   ; unless (rn_errors || lhsValid) $
        addErrAt (getLocA injFrom) $
          TcRnIncorrectTyVarOnLhsOfInjCond resName injFrom

   ; unless (rn_errors || Set.null rhsValid) $
      do { let errorVars = Set.toList rhsValid
         ; addErrAt (locA srcSpan) $
              TcRnUnknownTyVarsOnRhsOfInjCond errorVars } } }

   ; return injDecl' }

-- We can only hit this case when the user writes injectivity annotation without
-- naming the result:
--
--   type family F a | result -> a
--   type family F a :: * | result -> a
--
-- So we rename injectivity annotation like we normally would except that
-- this time we expect "result" to be reported not in scope by rnLTyVar.
rnInjectivityAnn _ _ (L srcSpan (InjectivityAnn x injFrom injTo)) =
   setSrcSpanA srcSpan $ do
   (injDecl', _) <- askErrsFound $ do
     injFrom' <- rnLTyVar injFrom
     injTo'   <- mapM rnLTyVar injTo
     return $ L srcSpan (InjectivityAnn x (fmap greName injFrom') (fmap (fmap greName) injTo'))
   return $ injDecl'

{-
Note [Stupid theta]
~~~~~~~~~~~~~~~~~~~
#3850 complains about a regression wrt 6.10 for
     data Show a => T a
There is no reason not to allow the stupid theta if there are no data
constructors.  It's still stupid, but does no harm, and I don't want
to cause programs to break unnecessarily (notably HList).  So if there
are no data constructors we allow h98_style = True
-}


{- *****************************************************
*                                                      *
     Support code for type/data declarations
*                                                      *
***************************************************** -}

-----------------
rnConDecls :: Maybe (Either RetainedRecordClause (LHsType GhcRn))
            -> DataDefnCons (LConDecl GhcPs)
            -> RnM (DataDefnCons (LConDecl GhcRn), FreeNames)
rnConDecls parent = mapFvRn (wrapLocFstMA (rnConDecl parent))

rnConDecl :: Maybe (Either RetainedRecordClause (LHsType GhcRn))
          -> ConDecl GhcPs -> RnM (ConDecl GhcRn, FreeNames)
rnConDecl parent decl@(ConDeclH98 { con_name = name, con_telescope = teles
                           , con_args = args
                           , con_doc = mb_doc
                           , con_modifiers = mods })
  = do  { _        <- addLocM checkConName name
        ; new_name <- lookupLocatedTopBndrRnN WL_ConLike name

        -- We bind no implicit binders here; this is just like
        -- a nested HsForAllTy.  E.g. consider
        --         data T a = forall (b::k). MkT (...)
        -- The 'k' will already be in scope from the bindHsQTyVars
        -- for the data decl itself. So we'll get
        --         data T {k} a = ...
        -- And indeed we may later discover (a::k).  But that's the
        -- scoping we get.  So no implicit binders at the existential forall

        ; let ctxt = ConDeclCtx [new_name]
        ; bindHsGadtTelescopes ctxt teles $ \ new_teles ->
    do  { (retained, new_args, fvs2) <- case (parent, teles, mods, args) of
             (Just owner, [], [], RecCon ann (L loc fields))
               -> do { fls <- lookupConstructorFields (noUserRdr (unLoc new_name))
                     ; result <- rnRetainedHsRecordFields owner ctxt fls fields
                     ; case result of
                         Just (ty, fields', fvs) ->
                           pure (Just ty, RecCon ann (L loc fields'), fvs)
                         Nothing -> ordinary_args new_name ctxt }
             _ -> ordinary_args new_name ctxt
        ; (mods', mods_fvs) <- rnModifiersContextAndWarn ctxt mods
        ; let all_fvs  = fvs2 `plusFN` mods_fvs
        ; traceRn "rnConDecl (ConDeclH98)" (ppr name <+> vcat
             [ text "telescopes:" <+> ppr teles
             , text "renamed telescopes:" <+> ppr new_teles ])

        ; mb_doc' <- traverse rnLHsDoc mb_doc
        ; return (decl { con_ext = retained
                       , con_name = new_name, con_telescope = new_teles
                       , con_args = new_args
                       , con_doc = mb_doc'
                       , con_modifiers = mods' },
                  all_fvs) }}
  where
    ordinary_args new_name ctxt = do
      (new_args, fvs) <- rnConDeclH98Details (unLoc new_name) ctxt args
      pure (Nothing, new_args, fvs)

rnConDecl _ decl@(ConDeclGADT { con_names   = names
                       , con_outer_bndrs = L outer_bndrs_loc outer_bndrs
                       , con_telescope = inner_bndrs
                       , con_g_args  = args
                       , con_res_ty  = res_ty
                       , con_modifiers = mods
                       , con_doc     = mb_doc })
  = do  { mapM_ (addLocM checkConName) names
        ; new_names <- mapM (lookupLocatedTopBndrRnN WL_ConLike) names

        ; let -- We must ensure that we extract the free tkvs in left-to-right
              -- order of their appearance in the constructor type.
              -- That order governs the order the implicitly-quantified type
              -- variable, and hence the order needed for visible type application
              -- See #14808.
              free_vars =
                extractHsOuterTvBndrs outer_bndrs           $
                extractHsGadtTelescopes inner_bndrs         $
                extractConDeclGADTDetailsTyVars args        $
                extractHsTysRdrTyVars [res_ty] []

        ; implicit_bndrs <- filterGadtConTyVars decl free_vars
        ; let ctxt = ConDeclCtx (toList new_names)
        ; case args of
            PrefixConGADT{} -> checkEmptyGadtRequiredGroups ctxt inner_bndrs res_ty
            RecConGADT{} -> pure () -- The record grammar rejects visible groups.

        ; bindHsOuterTyVarBndrs ctxt Nothing implicit_bndrs outer_bndrs $ \outer_bndrs' ->
          bindHsGadtTelescopes ctxt inner_bndrs $ \inner_bndrs' ->
    do  { (new_args, fvs2)   <- rnConDeclGADTDetails (unLoc (head new_names)) ctxt args
        ; (new_res_ty, fvs3) <-
            if hsHasForEachTy (unLoc res_ty)
            then do { enabled <- xoptM LangExt.DependentTypes
                    ; if enabled then rnRetainedGadtSuffix ctxt res_ty
                                 else rnLHsType ctxt res_ty }
            else case HsDecls.splitGadtInterior args res_ty of
                   Just{} -> rnLHsGadtSuffix ctxt res_ty
                   Nothing -> rnLHsType ctxt res_ty
        ; (mods', mods_fvs) <- rnModifiersContextAndWarn ctxt mods

         -- Keep terminal groups on the source side of the declaration.
         -- The prefix fields have already been renamed in their own scope.
       ; let con_result
               | Just (_, _, result) <- HsDecls.splitGadtTerminal new_args new_res_ty
               = result
               | Just (_, result) <- HsDecls.splitGadtInterior new_args new_res_ty
               = result
               | otherwise = new_res_ty
       ; addNoNestedForallsContextsErr ctxt NFC_GadtConSig con_result
       ; when (isNothing (noNestedForallsContextsErr NFC_GadtConSig con_result)) $
           unlessXOptM LangExt.DependentTypes $
             checkStockGadtSignature ctxt inner_bndrs' new_args new_res_ty

        ; let all_fvs = fvs2 `plusFN` fvs3 `plusFN` mods_fvs

        ; traceRn "rnConDecl (ConDeclGADT)"
            (ppr names $$ ppr outer_bndrs' $$ ppr inner_bndrs')
        ; new_mb_doc <- traverse rnLHsDoc mb_doc
        ; return (ConDeclGADT { con_g_ext = noExtField, con_names = new_names
                              , con_outer_bndrs = L outer_bndrs_loc outer_bndrs'
                              , con_telescope = inner_bndrs'
                              , con_g_args = new_args, con_res_ty = new_res_ty
                              , con_doc = new_mb_doc, con_modifiers = mods' },
                  all_fvs) } }

{- Note [Nested contexts in constructor signatures without DependentTypes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC Proposal #402 permits foralls and contexts in any order in a prefix
constructor signature, for example `MkT :: Int -> forall a. Eq a => T a`.
GHC accepts this order only with -XDependentTypes. Without it, a
constructor signature has the shape that GHC without the fork accepts:
foralls, then consecutive contexts (#27424 permits curried contexts), then
the fields and the result. Parentheses can enclose the whole signature
(#27423), but not a later part of it. A forall after a context, or a forall
or a context after a field, gives the error of that GHC (GHC-71492, or
GHC-51580 for a visible forall). This follows the Opt-In Principle of #378:
a module without -XDependentTypes behaves as without the fork.

`checkStockGadtSignature` removes the leading foralls and contexts (when no
field comes before them), then the fields, and checks the rest with
`noNestedForallsContextsErr`, as the renamer of that GHC does with the
result of `splitLHsGadtTy`. A forall group, or a parenthesis group, of the
telescope after a context is an error too. When the existing check of `rnConDecl` already reports the
constructor, this one adds nothing.
-}

-- | Without -XDependentTypes, reject a constructor signature that stock GHC
-- rejects. See Note [Nested contexts in constructor signatures without
-- DependentTypes].
checkStockGadtSignature :: HsDocContext -> [LHsGadtTelescope GhcRn]
                        -> HsConDeclGADTDetails GhcRn -> LHsType GhcRn -> RnM ()
checkStockGadtSignature ctxt tele args res_ty =
  case dropWhile is_context (dropWhile (not . is_context) tele) of
    L l (HsGadtForAll _ HsForAllVis{}) : _ ->
      addErrAt (locA l) $ TcRnWithHsDocContext ctxt $ TcRnVDQInTermType Nothing
    L l group : _ | nested group ->
      addErrAt (locA l) $ TcRnWithHsDocContext ctxt $ TcRnNestedForallsContexts NFC_GadtConSig
    _ -> addNoNestedForallsContextsErr ctxt NFC_GadtConSig (fields_off (prefix_off res_ty))
  where
    is_context (L _ HsGadtContext{}) = True
    is_context _ = False
    -- A forall, or parentheses around the rest of the signature, after a
    -- context.
    nested HsGadtForAll{} = True
    nested HsGadtPar{} = True
    nested _ = False
    no_fields = case args of
      PrefixConGADT _ [] -> True
      _ -> False
    prefix_off ty
      | no_fields, null tele = go False (ignoreParens ty)
      | no_fields = go (any is_context tele) ty
      | otherwise = ty
      where
        go seen_context t = case t of
          L _ HsForAllTy{hst_body = body} | not seen_context -> go False body
          L _ HsQualTy{hst_body = body} -> go True body
          _ -> t
    fields_off t = case ignoreParens t of
      L _ (HsFunTy _ _ _ body) -> fields_off body
      _ -> t

{- Note [Required type arguments in empty GADT groups]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
checkValidType checks nonempty visible groups in the constructor type and
reports the existing validity errors. An empty group contributes no Core
binder, so check it on the parsed signature before the type checker removes
it. The parser stores leading groups in the prefix and later groups on the
right spine of the remaining type. Check both in the constructor renamer,
which also handles Template Haskell constructors. Do not descend into field
types or contexts. They use the ordinary rules for types. The record grammar
already rejects visible groups, including empty groups.
-}
checkEmptyGadtRequiredGroups :: HsDocContext -> [LHsGadtTelescope GhcPs]
                             -> LHsType GhcPs -> RnM ()
checkEmptyGadtRequiredGroups ctxt prefix suffix =
  unlessXOptM LangExt.RequiredTypeArguments $ do
    for_ prefix $ \case
      L l (HsGadtForAll _ tele) -> check_group (locA l) tele
      _ -> pure ()
    check_suffix suffix
  where
    check_group :: SrcSpan -> HsForAllTelescope GhcPs -> RnM ()
    check_group loc HsForAllVis{hsf_vis_bndrs = []} =
      addErrAt loc $ TcRnWithHsDocContext ctxt $ TcRnVDQInTermType Nothing
    check_group _ _ = pure ()

    check_suffix :: LHsType GhcPs -> RnM ()
    check_suffix (L l ty) = case ty of
      HsForAllTy{hst_tele = tele, hst_body = body} ->
        check_group (locA l) tele >> check_suffix body
      HsForEachTy{hst_body = body} -> check_suffix body
      HsQualTy{hst_body = body} -> check_suffix body
      HsFunTy _ _ _ body -> check_suffix body
      HsParTy _ body -> check_suffix body
      _ -> pure ()

rnConDeclH98Details ::
      Name
   -> HsDocContext
   -> HsConDeclH98Details GhcPs
   -> RnM (HsConDeclH98Details GhcRn, FreeNames)
rnConDeclH98Details _ doc (PrefixCon x tys)
  = do { (new_tys, fvs) <- mapFvRn (rnHsConDeclField doc) tys
       ; return (PrefixCon x new_tys, fvs) }
rnConDeclH98Details _ doc (InfixCon x ty1 ty2)
  = do { (new_ty1, fvs1) <- rnHsConDeclField doc ty1
       ; (new_ty2, fvs2) <- rnHsConDeclField doc ty2
       ; return (InfixCon x new_ty1 new_ty2, fvs1 `plusFN` fvs2) }
rnConDeclH98Details con doc (RecCon x flds)
  = do { (new_flds, fvs) <- rnRecHsConDeclRecFields con doc flds
       ; return (RecCon x new_flds, fvs) }

rnConDeclGADTDetails ::
      Name
   -> HsDocContext
   -> HsConDeclGADTDetails GhcPs
   -> RnM (HsConDeclGADTDetails GhcRn, FreeNames)
rnConDeclGADTDetails _ doc (PrefixConGADT _ tys)
  = do { (new_tys, fvs) <- mapFvRn (rnHsConDeclField doc) tys
       ; return (PrefixConGADT noExtField new_tys, fvs) }
rnConDeclGADTDetails con doc (RecConGADT _ flds)
  = do { (new_flds, fvs) <- rnRecHsConDeclRecFields con doc flds
       ; return (RecConGADT noExtField new_flds, fvs) }

rnRecHsConDeclRecFields ::
     Name
  -> HsDocContext
  -> LocatedA [LHsConDeclRecField GhcPs]
  -> RnM (LocatedA [LHsConDeclRecField GhcRn], FreeNames)
rnRecHsConDeclRecFields con doc (L l fields)
  = do  { fls <- lookupConstructorFields (noUserRdr con)
        ; (new_fields, fvs) <- rnHsConDeclRecFields doc fls fields
                -- No need to check for duplicate fields
                -- since that is done by GHC.Rename.Names.extendGlobalRdrEnvRn
        ; pure (L l new_fields, fvs) }

-------------------------------------------------

-- | Brings pattern synonym names and also pattern synonym selectors
-- from record pattern synonyms into scope.
extendPatSynEnv :: DuplicateRecordFields -> FieldSelectors -> HsValBinds GhcPs -> MiniFixityEnv
                -> ([Name] -> TcRnIf TcGblEnv TcLclEnv a) -> TcM a
extendPatSynEnv dup_fields_ok has_sel val_decls local_fix_env thing = do {
     names_with_fls <- new_ps val_decls
   ; let pat_syn_bndrs = concat [ conLikeName_Name name : map flSelector flds
                                | (name, con_info) <- names_with_fls
                                , let flds = conInfoFields con_info ]
   ; let gres =  map (mkLocalConLikeGRE NoParent) names_with_fls
              ++ mkLocalFieldGREs NoParent names_with_fls
      -- Recall Note [Parents] in GHC.Types.Name.Reader:
      --
      -- pattern synonym constructors and their record fields have no parent
      -- in the module in which they are defined.
   ; (gbl_env, lcl_env) <- extendGlobalRdrEnvRn gres local_fix_env
   ; restoreEnvs (gbl_env, lcl_env) (thing pat_syn_bndrs) }
  where

    new_ps :: HsValBinds GhcPs -> TcM [(ConLikeName, ConInfo)]
    new_ps (ValBinds _ binds) = foldrM new_ps' [] (val_binds binds)
    new_ps _ = panic "new_ps"

    new_ps' :: LHsBindLR GhcPs GhcPs
            -> [(ConLikeName, ConInfo)]
            -> TcM [(ConLikeName, ConInfo)]
    new_ps' bind names
      | (L bind_loc (PatSynBind _ (PSB { psb_id = L _ n
                                       , psb_args = RecCon _ as }))) <- bind
      = do
          bnd_name <- newTopSrcBinder (L (l2l bind_loc) n)
          let field_occs = map ((\ f -> L (noAnnSrcSpan $ getLocA (foLabel f)) f) . recordPatSynField) as
          flds <- mapM (newRecordFieldLabel dup_fields_ok has_sel [bnd_name]) field_occs
          let con_info = mkConInfo ConIsPatSyn (conDetailsVisArity (RecCon noAnn as)) flds
          return ((PatSynName bnd_name, con_info) : names)
      | L bind_loc (PatSynBind _ (PSB { psb_id = L _ n, psb_args = as })) <- bind
      = do
        bnd_name <- newTopSrcBinder (L (l2l bind_loc) n)
        let con_info = mkConInfo ConIsPatSyn (conDetailsVisArity as) []
        return ((PatSynName bnd_name, con_info) : names)
      | otherwise
      = return names

conDetailsVisArity :: HsPatSynDetails GhcPs -> VisArity
conDetailsVisArity = \case
  PrefixCon _ args -> length (filter (not . isTvOcc . rdrNameOcc . unLoc) args)
  RecCon _ flds -> length flds
  InfixCon _ _ _ -> 2

{-
*********************************************************
*                                                      *
\subsection{Support code to rename types}
*                                                      *
*********************************************************
-}

rnFds :: [LHsFunDep GhcPs] -> RnM [LHsFunDep GhcRn]
rnFds fds
  = mapM (wrapLocMA rn_fds) fds
  where
    rn_fds :: FunDep GhcPs -> RnM (FunDep GhcRn)
    rn_fds (FunDep x tys1 tys2)
      = do { tys1' <- rnHsTyVars tys1
           ; tys2' <- rnHsTyVars tys2
           ; return (FunDep x tys1' tys2') }

rnHsTyVars :: [LocatedN RdrName] -> RnM [LocatedN Name]
rnHsTyVars tvs  = mapM rnHsTyVar tvs

rnHsTyVar :: LocatedN RdrName -> RnM (LocatedN Name)
rnHsTyVar (L l tyvar) = do
  tyvar' <- lookupOccRn WL_TyVar tyvar
  return (L l tyvar')

{-
*********************************************************
*                                                      *
        findSplice
*                                                      *
*********************************************************

This code marches down the declarations, looking for the first
Template Haskell splice.  As it does so it
        a) groups the declarations into a HsGroup
        b) runs any top-level quasi-quotes
-}

findSplice :: [LHsDecl GhcPs]
           -> RnM (HsGroup GhcPs, Maybe (SpliceDecl GhcPs, [LHsDecl GhcPs]))
findSplice ds = addl emptyRdrGroup ds

addl :: HsGroup GhcPs -> [LHsDecl GhcPs]
     -> RnM (HsGroup GhcPs, Maybe (SpliceDecl GhcPs, [LHsDecl GhcPs]))
-- This stuff reverses the declarations (again) but it doesn't matter
addl gp []           = return (gp, Nothing)
addl gp (L l d : ds) = add gp l d ds


add :: HsGroup GhcPs -> SrcSpanAnnA -> HsDecl GhcPs -> [LHsDecl GhcPs]
    -> RnM (HsGroup GhcPs, Maybe (SpliceDecl GhcPs, [LHsDecl GhcPs]))

-- #10047: Declaration QuasiQuoters are expanded immediately, without
--         causing a group split
add gp _ (SpliceD _ (SpliceDecl _ (L _ qq@HsQuasiQuote{}) _)) ds
  = do { (ds', _) <- rnTopSpliceDecls qq
       ; addl gp (ds' ++ ds)
       }

add gp loc (SpliceD _ splice@(SpliceDecl _ _ flag)) ds
  = do { -- We've found a top-level splice.  If it is an *implicit* one
         -- (i.e. a naked top level expression), throw an error if
         -- TemplateHaskell is not enabled.
         case flag of
           DollarSplice -> return ()
           BareSplice -> do { unlessXOptM LangExt.TemplateHaskell
                            $ setSrcSpan (locA loc)
                            $ failWith badImplicitSplice }

       ; return (gp, Just (splice, ds)) }
  where
    badImplicitSplice :: TcRnMessage
    badImplicitSplice = TcRnTHError (THSyntaxError BadImplicitSplice)

-- Class declarations: added to the TyClGroup
add gp@(HsGroup {hs_tyclds = ts}) l (TyClD _ d) ds
  = addl (gp { hs_tyclds = add_tycld (L l d) ts }) ds

-- Signatures: fixity sigs go a different place than all others
add gp@(HsGroup {hs_fixds = ts}) l (SigD _ (FixSig _ f)) ds
  = addl (gp {hs_fixds = L l f : ts}) ds

-- Standalone kind signatures: added to the TyClGroup
add gp@(HsGroup {hs_tyclds = ts}) l (KindSigD _ s) ds
  = addl (gp {hs_tyclds = add_kisig (L l s) ts}) ds

add gp@(HsGroup {hs_valds = ts}) l (SigD _ d) ds
  = addl (gp {hs_valds = add_sig (L l d) ts}) ds

-- Value declarations: use add_bind
add gp@(HsGroup {hs_valds  = ts}) l (ValD _ d) ds
  = addl (gp { hs_valds = add_bind (L l d) ts }) ds

-- Role annotations: added to the TyClGroup
add gp@(HsGroup {hs_tyclds = ts}) l (RoleAnnotD _ d) ds
  = addl (gp { hs_tyclds = add_role_annot (L l d) ts }) ds

-- NB instance declarations go into TyClGroups. We throw them into the first
-- group, just as we do for the TyClD case. The renamer will go on to group
-- and order them later.
add gp@(HsGroup {hs_tyclds = ts})  l (InstD _ d) ds
  = addl (gp { hs_tyclds = add_instd (L l d) ts }) ds

-- The rest are routine
add gp@(HsGroup {hs_derivds = ts})  l (DerivD _ d) ds
  = addl (gp { hs_derivds = L l d : ts }) ds
add gp@(HsGroup {hs_defds  = ts})  l (DefD _ d) ds
  = addl (gp { hs_defds = L l d : ts }) ds
add gp@(HsGroup {hs_fords  = ts}) l (ForD _ d) ds
  = addl (gp { hs_fords = L l d : ts }) ds
add gp@(HsGroup {hs_warnds  = ts})  l (WarningD _ d) ds
  = addl (gp { hs_warnds = L l d : ts }) ds
add gp@(HsGroup {hs_annds  = ts}) l (AnnD _ d) ds
  = addl (gp { hs_annds = L l d : ts }) ds
add gp@(HsGroup {hs_ruleds  = ts}) l (RuleD _ d) ds
  = addl (gp { hs_ruleds = L l d : ts }) ds
add gp l (DocD _ d) ds
  = addl (gp { hs_docs = (L l d) : (hs_docs gp) })  ds

add_tycld :: LTyClDecl GhcPs -> [TyClGroup GhcPs]
          -> [TyClGroup GhcPs]
add_tycld d []       = [TyClGroup { group_ext    = noExtField
                                  , group_tyclds = [d]
                                  , group_kisigs = []
                                  , group_roles  = []
                                  , group_instds = []
                                  }
                       ]
add_tycld d (ds@(TyClGroup { group_tyclds = tyclds }):dss)
  = ds { group_tyclds = d : tyclds } : dss

add_instd :: LInstDecl GhcPs -> [TyClGroup GhcPs]
          -> [TyClGroup GhcPs]
add_instd d []       = [TyClGroup { group_ext    = noExtField
                                  , group_tyclds = []
                                  , group_kisigs = []
                                  , group_roles  = []
                                  , group_instds = [d]
                                  }
                       ]
add_instd d (ds@(TyClGroup { group_instds = instds }):dss)
  = ds { group_instds = d : instds } : dss

add_role_annot :: LRoleAnnotDecl GhcPs -> [TyClGroup GhcPs]
               -> [TyClGroup GhcPs]
add_role_annot d [] = [TyClGroup { group_ext    = noExtField
                                 , group_tyclds = []
                                 , group_kisigs = []
                                 , group_roles  = [d]
                                 , group_instds = []
                                 }
                      ]
add_role_annot d (tycls@(TyClGroup { group_roles = roles }) : rest)
  = tycls { group_roles = d : roles } : rest

add_kisig :: LStandaloneKindSig GhcPs
         -> [TyClGroup GhcPs] -> [TyClGroup GhcPs]
add_kisig d [] = [TyClGroup { group_ext    = noExtField
                            , group_tyclds = []
                            , group_kisigs = [d]
                            , group_roles  = []
                            , group_instds = []
                            }
                 ]
add_kisig d (tycls@(TyClGroup { group_kisigs = kisigs }) : rest)
  = tycls { group_kisigs = d : kisigs } : rest

add_bind :: LHsBind a -> HsValBinds a -> HsValBinds a
add_bind b (ValBinds x bs) = ValBinds x (bs ++ [VbBind b])
add_bind _ (XValBindsLR {})     = panic "GHC.Rename.Module.add_bind"

add_sig :: LSig (GhcPass a) -> HsValBinds (GhcPass a) -> HsValBinds (GhcPass a)
add_sig s (ValBinds x bs) = ValBinds x (VbSig s:bs)
add_sig _ (XValBindsLR {})     = panic "GHC.Rename.Module.add_sig"
