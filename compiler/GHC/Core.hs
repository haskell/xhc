{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998
-}

{-# LANGUAGE NoPolyKinds #-}
{-# LANGUAGE LambdaCase #-}

-- | GHC.Core holds all the main data types for use by for the Glasgow Haskell Compiler midsection
module GHC.Core (
        -- * Main data types
        Expr(..), Alt(..), Bind(..), AltCon(..), Arg,
        CoreProgram, CoreExpr, CoreAlt, CoreBind, CoreArg, CoreBndr,
        TaggedExpr, TaggedAlt, TaggedBind, TaggedArg, TaggedBndr(..), deTagExpr,

        -- * In/Out type synonyms
        InId, InBind, InExpr, InAlt, InArg, InType, InKind,
               InBndr, InVar, InCoercion, InTyVar, InCoVar, InTyCoVar,
        OutId, OutBind, OutExpr, OutAlt, OutArg, OutType, OutKind,
               OutBndr, OutVar, OutCoercion, OutCoercionR, OutTyVar, OutCoVar,
               OutTyCoVar, MOutCoercion,

        -- ** 'Expr' construction
        mkLet, mkLets, mkLetNonRec, mkLetRec, mkLams,
        mkApps, mkTyApps, mkCoApps, mkVarApps, mkTyArg,

        mkIntLit, mkIntLitWrap,
        mkWordLit, mkWordLitWrap,
        mkWord8Lit,
        mkWord32LitWord32, mkWord64LitWord64, mkInt64LitInt64,
        mkCharLit, mkStringLit,
        mkFloatLit,
        mkDoubleLit,

        mkConApp, mkConApp2, mkTyBind, mkCoBind,
        varToCoreExpr, varsToCoreExprs, exprToBoolIndex,
        exprToNativeIndex, normaliseNativeIndexExpr, mapNativeIndex, mapNativeIndexWithNatural,
        nativeSourceCallIndex, nativeComputedIndex, retainedArgIndex, nativeDeferredArgIndex,
        isTransparentNativeTick,
        exprToNativeCaseIndex, exprToPreparedNativeCaseIndex,
        isNativeIndexedCaseScrutinee,
        termVar_maybe, nativeIndexFunctionVar_maybe, nativeIndexFunctionArgIndex,
        nativeLocalFunctionArgIndex, nativeIndexArgKinds,
        nativeClassSelectorBinders, nativeClassSelectorTys, nativeClassSelectorIndex,
        ScopedDictResolution(..), projectUniqueClassDict, reachableClassPredArgs,
        nativeIndexedConArgs,
        nativeIndexedOperandSignature_maybe,
        splitNativeIndexedConApp, splitNativeRetainedConApp, splitNativeNewtypeConApp,
        splitTrailingForwardNewtypeCo, peelNewtypeUnwrapCast,
        hasRetainedNominalCastPrefix, mapRetainedCastCo, mapRetainedCastCoM,
        wrapPromotedNewtypes, liftPromotedNewtypeCo, peelCancelledNewtypeEq,
        isNativeConstructedGadtIndex,
        nativeFamilyConHead_maybe, nativeFamilyPromotedCon_maybe, isDataFamInstCoercion,
        containsIndexedConOperand, containsGeneralIndexedConOperand, containsRetainedCharLiteral,
        containsRetainedDataFamilyConOperand,
        containsRetainedNaturalLiteral, isBoxedBigNaturalLiteral, isBoxedBigIntegerLiteral,
        isBoxedLiteralIndex,
        isNativeIndexAlt, isNativeIndexDataAlt, isNativeIndexAliasAlt, isNativeIndexAliasBinder,
        isStrictRetainedRecordDataAlt, isValidRetainedRecordWitnessFamily,
        isNativeIndexedDataAlt, splitNativeIndexedDataAlt, isNativeIndexedGadtCon,
        isNativeIndexedGadtFieldDomain, isNativeRetainedGadtFieldType,
        isNativeIndexedOrdinaryCon, isNativeOpaqueOrdinaryCon, isNativeIndexedRetainedCon,
        isNativeIndexedDiagonalCon,
        splitNativeIndexedPatternEvidence, nativeIndexedCon_maybe,

        mkBinds,

        isId, cmpAltCon, cmpAlt, ltAlt, altsLevity, CaseLevity(..),

        -- ** Simple 'Expr' access functions and predicates
        bindersOf, bindersOfBinds, rhssOfBind, rhssOfBinds, rhssOfAlts,
        foldBindersOfBindStrict, foldBindersOfBindsStrict,
        collectBinders, collectTyBinders, collectTyAndValBinders,
        collectNBinders, collectNValBinders_maybe,
        collectArgs, collectValArgs, stripNArgs, collectArgsTicks, flattenBinds,
        collectFunSimple,

        exprToType,
        wrapLamBody,

        isValArg, isTypeArg, isCoArg, isTyCoArg, valArgCount, valBndrCount,
        isRuntimeArg, isRuntimeVar,

        -- * Unfolding data types
        Unfolding(..),  UnfoldingCache(..), UnfoldingGuidance(..), UnfoldingSource(..),

        -- ** Constructing 'Unfolding's
        noUnfolding, bootUnfolding, evaldUnfolding, mkOtherCon,
        unSaturatedOk, needSaturated, boringCxtOk, boringCxtNotOk,

        -- ** Predicates and deconstruction on 'Unfolding'
        expandUnfolding_maybe, expandUnfolding_always,
        maybeUnfoldingTemplate, otherCons,
        isValueUnfolding, isEvaldUnfolding, isCheapUnfolding,
        isExpandableUnfolding, isConLikeUnfolding, isCompulsoryUnfolding,
        isStableUnfolding, isStableUserUnfolding, isStableSystemUnfolding,
        isRetainedUserUnfolding,
        isInlineUnfolding, isBootUnfolding, isBetterUnfoldingThan,
        hasCoreUnfolding, hasSomeUnfolding,
        canUnfold, neverUnfoldGuidance, isStableSource,

        -- * Annotated expression data types
        AnnExpr, AnnExpr'(..), AnnBind(..), AnnAlt(..),

        -- ** Operations on annotated expressions
        collectAnnArgs, collectAnnArgsTicks,

        -- ** Operations on annotations
        deAnnotate, deAnnotate', deAnnAlt, deAnnBind,
        collectAnnBndrs, collectNAnnBndrs,

        -- * Orphanhood
        IsOrphan(..), isOrphan, notOrphan, chooseOrphanAnchor,

        -- * Core rule data types
        CoreRule(..), RuleMatch(..),
        RuleName, RuleFun, IdUnfoldingFun, InScopeEnv(..), RuleOpts,

        -- * Floats
        FloatBind(..), FloatBinds, emptyFloatBinds, isEmptyFloatBinds,
        floatBinders, floatsBinders,

        -- ** Operations on 'CoreRule's
        ruleArity, ruleName, ruleKey, ruleActivation,
        setRuleIdName, ruleModule,
        isBuiltinRule, isLocalRule, isAutoRule,
    ) where

import GHC.Prelude
import GHC.Platform

import GHC.Core.Type
import GHC.Core.TyCo.Compare ( eqType, eqTypes )
import GHC.Core.TyCo.Rep ( Type(TermVarTy, ClassAppTy, TyConApp, CastTy, LitTy, DepFunTy), TyLit(IntPrimTyLit, WordPrimTyLit, BigNatPrimTyLit, FloatPrimTyLit, DoublePrimTyLit), Coercion(SubCo, SymCo, TransCo, AppCo, AxiomCo), Scaled(..) )
import qualified GHC.Core.TyCo.Subst as TyCoSubst
import GHC.Builtin.KnownKeys ( boolTyConKey, charDataConKey, doubleDataConKey, floatDataConKey, intDataConKey, integerISDataConKey, integerIPDataConKey, integerINDataConKey, wordDataConKey, naturalNSDataConKey, naturalNBDataConKey )
import {-# SOURCE #-} GHC.Builtin.WiredIn.Types (unmatchableDataConTy)
import GHC.Core.Coercion
import GHC.Core.Coercion.Axiom (CoAxiom, Unbranched, CoAxiomRule(UnbranchedAxiom),
                                coAxiomArity, coAxiomTyCon, coAxiomBranches, fromBranches,
                                coAxBranchTyVars, coAxBranchCoVars, coAxBranchLHS, coAxBranchRHS)
import GHC.Core.Rules.Config ( RuleOpts )
import GHC.Core.Class (Class, classMethods, classSCSelIds, classSCTheta, classTyVars)
import GHC.Core.Predicate (classOpPredicateArgs, getClassPredTys_maybe)
import GHC.Core.DataCon
import GHC.Core.TyCon ( TyCon, isPromotedDataCon_maybe, isVanillaAlgTyCon,
                        isDataFamInstTyCon, tyConDataFamInstSig_maybe,
                        closedFamilyTyConCoAxiom_maybe, tyConArity,
                        tyConTyVars, tyConResKind, tyConKind, tyConDataCons, tyConSingleDataCon_maybe,
                        isBoxedDataTyCon, isNewTyCon, isLiftedAlgTyCon, isTypeDataTyCon,
                        newTyConCo_maybe, tyConDataFamCoercion_maybe )
import GHC.Unit.Module

import GHC.Types.InlinePragma
import GHC.Types.Name
import GHC.Types.Name.Set
import GHC.Types.Var.Env( InScopeSet, IdEnv, emptyVarEnv, lookupVarEnv, extendVarEnv, mapVarEnv, mkInScopeSet )
import GHC.Types.Var.Set ( unionVarSet )
import GHC.Types.Var
import {-# SOURCE #-} GHC.Types.Id ( isDataConWorkId_maybe, isDataConWrapId_maybe, idName, recordSelectorTypeAtMany, sourceTableId_maybe, uninterpTableId_maybe )
import GHC.Types.Literal
import GHC.Types.Literal.Floating
  ( doubleToLitFloating, floatToLitFloating
  , litFloatingToHostDouble, litFloatingToHostFloat )
import GHC.Float ( castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble )
import GHC.Types.Tickish
import GHC.Types.Basic
import GHC.Types.Unique
import GHC.Types.Unique.Set
import GHC.Types.Unique.FM ( nonDetEltsUFM )

import GHC.Utils.Binary
import GHC.Utils.Misc
import GHC.Utils.Outputable
import GHC.Utils.Panic

import GHC.Data.OrdList

import Control.Applicative ( (<|>) )
import Data.Data hiding (TyCon)
import Data.Int
import Data.List (elemIndex, unsnoc)
import Data.List.NonEmpty (nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word

import Control.DeepSeq
import Control.Monad ( foldM, guard )

infixl 4 `mkApps`, `mkTyApps`, `mkVarApps`, `App`, `mkCoApps`
-- Left associative, so that we can say (f `mkTyApps` xs `mkVarApps` ys)

{-
************************************************************************
*                                                                      *
\subsection{The main data types}
*                                                                      *
************************************************************************

These data types are the heart of the compiler
-}

-- | This is the data type that represents GHCs core intermediate language. Currently
-- GHC uses System FC <https://www.microsoft.com/en-us/research/publication/system-f-with-type-equality-coercions/> for this purpose,
-- which is closely related to the simpler and better known System F <http://en.wikipedia.org/wiki/System_F>.
--
-- We get from Haskell source to this Core language in a number of stages:
--
-- 1. The source code is parsed into an abstract syntax tree, which is represented
--    by the data type 'GHC.Hs.Expr.HsExpr' with the names being 'GHC.Types.Name.Reader.RdrNames'
--
-- 2. This syntax tree is /renamed/, which attaches a 'GHC.Types.Unique.Unique' to every 'GHC.Types.Name.Reader.RdrName'
--    (yielding a 'GHC.Types.Name.Name') to disambiguate identifiers which are lexically identical.
--    For example, this program:
--
-- @
--      f x = let f x = x + 1
--            in f (x - 2)
-- @
--
--    Would be renamed by having 'Unique's attached so it looked something like this:
--
-- @
--      f_1 x_2 = let f_3 x_4 = x_4 + 1
--                in f_3 (x_2 - 2)
-- @
--    But see Note [Shadowing in Core] below.
--
-- 3. The resulting syntax tree undergoes type checking (which also deals with instantiating
--    type class arguments) to yield a 'GHC.Hs.Expr.HsExpr' type that has 'GHC.Types.Id.Id' as it's names.
--
-- 4. Finally the syntax tree is /desugared/ from the expressive 'GHC.Hs.Expr.HsExpr' type into
--    this 'Expr' type, which has far fewer constructors and hence is easier to perform
--    optimization, analysis and code generation on.
--
-- The type parameter @b@ is for the type of binders in the expression tree.
-- It is usually instantiated to 'Var' (in 'CoreExpr', the commonly used type
-- alias). To see why `b` is useful, see 'TaggedExpr' and its use in
-- "GHC.Core.Opt.SetLevels".

-- If you edit this type, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
data Expr b
  = Var   Id
  -- ^ A (term-level, hence 'Id') variable occurrence,
  -- see Note [Variable occurrences in Core].
  --
  -- Refers to the 'Id' record of its binding site;
  -- if you change its 'GHC.Types.Id.idInfo' you probably want to change the
  -- 'GHC.Types.Id.idInfo' of the binding site as well.

  | Lit   Literal
  -- ^ A primitive literal. It has an unlifted type, except for 'LitRubbish',
  -- which may have a lifted type; see Note [Rubbish literals] in GHC.Types.Literal.
  --
  -- Haskell's number literals such as `0 :: Int` (where `Int` is a lifted data type)
  -- do /not/ have a representation as a Core 'Literal'; rather they get desugared
  -- to `I# 0#`, where `0#` is a Literal of type `Int#` (which has unlifted kind
  -- `TYPE IntRep`).
  --
  -- There are a few utility functions to create literals, for example
  -- 'mkIntLit', 'mkDoubleLit', 'mkCharLit', 'mkStringLit'.

  | App   (Expr b) (Arg b)
  -- ^ A unary application, often occurring in left-associated chains.
  --
  -- There are a few utility functions working on application chains;
  -- see 'collectArgs' and friends.
  --
  -- Args have fixed runtime representation;
  -- see Note [Representation polymorphism invariants].

  | Lam   b (Expr b)
  -- ^ A lambda, binding term arguments ('Id'), type or kind arguments ('TyVar')
  -- or coercion arguments ('CoVar').
  --
  -- Note that type and coercion binders are dependently quantified. E.g., in
  -- pretty-printed Core,
  --
  -- > f = \(@a) (@co :: a ~# Int) -> <expr> :: (<ty> a |> (... co))
  --
  -- Where you can pick out dependent quantifiers by the leading `@`.
  -- Here, `a` occurs in the kind of `co` (the next lambda binder) and in the
  -- type of `<expr>`, so both the kind of `co` /and/ the type of `<expr>`
  -- depend on `a`. Furthermore, the type of `<expr>` is cast via a
  -- coercion mentioning `co`.
  --
  -- Subject to Note [Shadowing in Core] for the lambda binder.
  -- Lambda binders have fixed runtime representation;
  -- see Note [Representation polymorphism invariants].
  --
  -- Use 'mkLams' to create multiple lambdas at once and 'wrapLamBody' to
  -- map over the body of a lambda without touching its binders (beware of
  -- name capture!).

  | Let   (Bind b) (Expr b)
  -- ^ A let binding. 'Bind' is either a single, 'NonRec'ursive binding or a
  -- list of mutually 'Rec'ursive bindings.
  -- Operationally, this corresponds to allocating a thunk for the things bound
  -- and then executing the sub-expression.
  --
  -- Almost exclusively used for value bindings, e.g., 'Id's, in which case be
  -- aware of the following invariants:
  --
  -- * Note [Core letrec invariant]
  -- * Note [Core let-can-float invariant]
  -- * Note [Shadowing in Core] of the let binders
  -- * Let binders have fixed runtime representation;
  --   see Note [Representation polymorphism invariants].
  --
  -- A very special kind of let binding is a /join point/, which can be detected
  -- with 'GHC.Types.Id.isJoinId' (or 'GHC.Types.Id.idJoinPointHood') or
  -- 'GHC.Core.Utils.isJoinBind'.
  -- Consult Note [Join points] for details.
  --
  -- In exception to \"exclusively\" above, we may bind a 'TyVar' or a 'CoVar'
  -- in a non-recursive 'Bind', see Note [Core type and coercion invariant].
  --
  -- See also utility functions 'mkLet', 'mkLets', 'mkLetNonRec', 'mkLetRec'.

  | Case  (Expr b) b Type [Alt b]
  -- ^ Represents a Case expression, doing one level of pattern-matching.
  -- Pretty-printed as
  --
  -- > case scrut of wild {
  -- >   __DEFAULT -> rhs1;
  -- >   (:) x xs  -> rhs2;
  -- > }
  --
  -- Operationally, the /scrutinee/ expression `scrut` is evaluated to weak
  -- head normal form. The value is bound to the /case binder/ `wild` and is then
  -- examined to do a one-level switch on the data constructor tag/literal to
  -- jump to one of the /alternatives/. (Nested matches in Haskell have been
  -- desugared to multiple Case matches in Core.)
  --
  -- The type is the cached return type of the whole case
  -- expression and hence matches that of the case alternatives,
  -- see Note [Why does Case have a 'Type' field?].
  -- The list of case alternatives is roughly represented as
  --
  -- > [ Alt DEFAULT [] rhs1, Alt (DataAlt (:)) [x, xs] rhs2 ]
  --
  -- Note that there is at most one catch-all `__DEFAULT` case and no overlap
  -- between other alternatives, so there is /no/ first-match semantics. The
  -- list is nevertheless kept in a canonical order (`__DEFAULT` first, then
  -- sorted); see Note [Case expression invariants].
  --
  -- See also
  --
  -- * Note [Case expression invariants]
  -- * Note [Empty case alternatives]
  -- * Note [Shadowing in Core] of the case binder
  -- * Case binders have fixed runtime representation;
  --   see Note [Representation polymorphism invariants].
  --
  -- Utility functions: 'GHC.Core.Utils.mkAltExpr',
  -- 'GHC.Core.Utils.mkDefaultCase', 'GHC.Core.Utils.mkSingleAltCase' and the
  -- various helper functions around case alternatives in "GHC.Core.Utils".

  | Cast  (Expr b) CoercionR
  -- ^ Cast an expression's type via a 'CoercionR' (the R denotes that it has a
  -- Representational role). Doing so has no effect at runtime, but it is
  -- crucial for justifying term-level transformations in the type system.
  --
  -- This is used to implement `newtype`s (a `newtype` constructor or
  -- destructor just becomes a 'Cast' in Core) and GADTs.

  | Tick  CoreTickish (Expr b)
  -- ^ Wraps various sorts of debug information around an expression, such as
  -- profiling SCCs, HPC ticks, and GHCi breakpoints.
  --
  -- We try to preserve meaning throughout transformations as best as possible.
  --
  -- There are quite a few utility functions that work on 'Ticks':
  -- 'collectArgsTicks', 'GHC.Core.Utils.stripTicksTop' and friends in
  -- "GHC.Core.Utils".

  | Type  Type
  -- ^ Signals leaving of the \"term level\" and injects a type expression.
  --
  -- Occurs only in argument position of an 'App' such as `id @Int (I# 42#)`
  -- (where there is a non-pretty-printed `Type ...` wrapped around the type
  -- expression `Int`) or (rarely) in the RHS of a 'Let' that binds a type
  -- variable, such as `let { a = @(Rep MyBigGenericRecord) } in ...`
  -- as in Note [Core type and coercion invariant].
  --
  -- If you want to turn a 'Var' into an argument and don't know whether it's a
  -- term-level 'Id', a type-level 'TyVar' or a 'CoVar', use 'varToCoreExpr'.

  | Coercion Coercion
  -- ^ Quite the same as the 'Type' constructor, but for introducing coercion
  -- arguments (which encode equalities between types).
  --
  -- Coercion arguments are morally values and should be treated as such (e.g.,
  -- somewhat close to tokens of type `()`) until they are erased in STG.

  | Pack Type Type (Expr b)
  -- ^ Existential type, erased witness type, and unchanged runtime payload.
  -- See Note [Lexical erased existential expressions].

  | Unpack b b (Expr b) (Expr b)
  -- ^ Type witness and payload binders scope over the body only.
  -- See Note [Lexical erased existential expressions].

  deriving Data

{- Note [Lexical erased existential expressions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Pack annotates the payload with ExistsTy flag a body and supplies a type witness
w of kind Type. The payload has type body[w/a]. Pack has precisely the
payload's representation and demand.

Unpack p opens an existential by binding a fresh type variable and a lazy
payload Id. The body is checked under both binders. Neither binder may occur
in its result type. The first binder has no runtime value. The second binder
aliases the payload and does not demand the package. Check usage through the
alias as for a non-recursive let (see Note [Multiplicity of let binders] in
GHC.Types.Var). The payload Id carries the source pattern's multiplicity so
it can also serve as a case binder. Its multiplicity is in scope outside the
opening.
This is draft proposal #473's alternative lexical Core.
-}

-- | Type synonym for expressions that occur in function argument positions.
-- Only 'Arg' should contain a 'Type' at top level, general 'Expr' should not
type Arg b = Expr b

-- | A case split alternative. Consists of the constructor leading to the alternative,
-- the variables bound from the constructor, and the expression to be executed given that binding.
-- The ordinary default alternative is @(DEFAULT, [], rhs)@. A checked native
-- index alias binds one virtual CoVar. See Note [Native index alias evidence]
-- in GHC.Core.Lint.

-- If you edit this type, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
data Alt b
    = Alt AltCon [b] (Expr b)
    deriving (Data)

-- | A case alternative constructor (i.e. pattern match)

-- If you edit this type, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
data AltCon
  = DataAlt DataCon   --  ^ A plain data constructor: @case e of { Foo x -> ... }@.
                      -- Invariant: the 'DataCon' is always from a @data@ type,
                      -- and never from a @newtype@ or a unary class.
                      -- See Note [DataAlt restrictions]

  | LitAlt  Literal   -- ^ A literal: @case e of { 1 -> ... }@
                      -- Invariant: always an *unlifted* literal
                      -- See Note [Literal alternatives]

  | DEFAULT           -- ^ Trivial alternative: @case e of { _ -> ... }@
   deriving (Eq, Data)

-- This instance is a bit shady. It can only be used to compare AltCons for
-- a single type constructor. Fortunately, it seems quite unlikely that we'll
-- ever need to compare AltCons for different type constructors.
-- The instance adheres to the order described in Note [Case expression invariants]
instance Ord AltCon where
  compare (DataAlt con1) (DataAlt con2) =
    assert (dataConTyCon con1 == dataConTyCon con2) $
    compare (dataConTag con1) (dataConTag con2)
  compare (DataAlt _) _ = GT
  compare _ (DataAlt _) = LT
  compare (LitAlt l1) (LitAlt l2) = compare l1 l2
  compare (LitAlt _) DEFAULT = GT
  compare DEFAULT DEFAULT = EQ
  compare DEFAULT _ = LT

-- | Binding, used for top level bindings in a module and local bindings in a @let@.

-- If you edit this type, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
data Bind b = NonRec b (Expr b)
            | Rec [(b, (Expr b))]
  deriving Data

-- | Helper function. You can use the result of 'mkBinds' with 'mkLets' for
-- instance.
--
--   * @'mkBinds' 'Recursive' binds@ makes a single mutually-recursive
--     bindings with all the rhs/lhs pairs in @binds@
--   * @'mkBinds' 'NonRecursive' binds@ makes one non-recursive binding
--     for each rhs/lhs pairs in @binds@
mkBinds :: RecFlag -> [(b, (Expr b))] -> [Bind b]
mkBinds Recursive binds = [Rec binds]
mkBinds NonRecursive binds = map (uncurry NonRec) binds

{-
Note [DataAlt restrictions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
The DataCon in a DataAlt is subject to three restrictions:

(DALT1) It is never from a newtype.

  Newtypes are always represented via coercions, never by pattern matching
  on their data constructor. We can still have a case expression over a
  newtype scrutinee if we are just doing an eval:

      case x of { DEFAULT -> e }

  but we must not match on the newtype constructor.

(DALT2) It is never from a `type data` declaration.

  The constructors of a `type data` declaration (see
  Note [Type data declarations] in GHC.Rename.Module) exist only at the
  type level and have no value-level representation. Nevertheless, it is
  possible to strictly evaluate a value whose type is a `type data`
  declaration. For example (from test type-data/should_compile/T2294b.hs):

      type data T a where
        A :: T Int

      f :: T a -> ()
      f !x = ()

  We want to generate the following Core for f:

      f = \(@a) (x :: T a) ->
          case x of { __DEFAULT -> () }

  Namely we do _not_ want to match on `A`, as it doesn't exist at the value
  level! See wrinkle (W2b) in Note [Type data declarations] in
  GHC.Rename.Module.

(DALT3) It is never from a unary class (#27071).

  Unary class constructors are erased at runtime: the dictionary IS the
  single method (or superclass), with no wrapper. Matching on the dictionary
  constructor is therefore illegal in Core; case expressions over unary
  class dictionaries must use DEFAULT. For example, given

      class C a where { op :: a -> a }

  a case on a C dictionary looks like:

      case d of bndr { DEFAULT -> ...bndr... }
  not:
      case d of { C:C op -> ...op... }    -- WRONG

  See (UCM13) in Note [Unary class magic] in GHC.Core.TyCon.

All three restrictions are checked by Core Lint, and they each give rise
to a special case in `GHC.Core.Utils.refineDefaultAlt`.

Note [Literal alternatives]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
Literal alternatives (LitAlt lit) are always for *un-lifted* literals.
We have one literal, a literal Integer, that is lifted, and we don't
allow in a LitAlt, because LitAlt cases don't do any evaluation. Also
(see #5603) if you say
    case 3 of
      IS x -> ...
      IP _ -> ...
      IN _ -> ...
(where IS, IP, IN are the constructors for Integer) we don't want the
simplifier calling findAlt with argument (LitAlt 3).  No no.  Integer
literals are an opaque encoding of an algebraic data type, not of
an unlifted literal, like all the others.

Also, we do not permit case analysis with literal patterns on floating-point
types. See #9238 and Note [Rules for floating-point comparisons] in
GHC.Core.Opt.ConstantFold for the rationale for this restriction.

-------------------------- GHC.Core INVARIANTS ---------------------------

Note [Variable occurrences in Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Variable /occurrences/ are never CoVars, though /bindings/ can be.
All CoVars appear in Coercions.

For example
  \(c :: Age~#Int) (d::Int). d |> (sym c)
Here 'c' is a CoVar, which is lambda-bound, but it /occurs/ in
a Coercion, (sym c).

Note [Shadowing in Core]
~~~~~~~~~~~~~~~~~~~~~~~~
You might wonder if there is an invariant that a Core expression has no
"shadowing".  For example, is this illegal?
     \x. \x. blah     -- x is shadowed

Answer:
* No!  Core does /not/ have a no-shadowing invariant;
  That is, we allow (\x. (x, \x. x))
  See the rest of this note

* But Core /does/ have a no-type-shadowing invariant;
  See Note [No type-shadowing in Core]

It would in many ways be easier to have a no-shadowing invariant.  And the
Simplifier does its best to clone variables that are shadowed.  But it is
extremely difficult to GUARANTEE it:

  * We use `GHC.Types.Id.mkTemplateLocal` to make up local binders, with uniques
    that are locally-unique (enough for the purpose) but not globally unique.
    It is convenient not to have to plumb a unique supply to these functions.

  * It is very difficult for the Simplifier to gurantee a no-shadowing result.
    See Note [Shadowing in the Simplifier] in GHC.Core.Opt.Simplify.Iteration.

  * See Note [Shadowing in CSE] in GHC.Core.Opt.CSE

  * See Note [Shadowing in SpecConstr] in GHC.Core.Opt.SpecContr

TL;DR: neither the simplifier nor any other pass GUARANTEES that shadowing is
avoided. Thus, all passes MUST work fine even in the presence of arbitrary
shadowing in their inputs.

So the Unique in a Var is not really unique at all.  Still, it's very useful to
give a constant-time equality/ordering for Vars, and to give a key that can be
used to make sets of Vars (VarSet), or mappings from Vars to other things
(VarEnv).  Moreover, if you do want to eliminate shadowing, you can give a new
Unique to an Id without changing its printable name, which makes debugging
easier.

Note [No type-shadowing in Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider applying `exprType` to this term:

       /\ a. \(x :: a). /\a. x

where we have genuine shadowing: both lambdas bind the same a.  Remember: every
occurrence of `x` is just a copy of the binder (x::a).

Now what does `exprType` return for that term?  It will return the incorrect type
        forall a. a -> forall a. a
whereas the correct type is:
        forall a. a -> forall b. a
where we rename the inner forall.

A similar problem occurs for types.  consider
   forall (a :: RuntimeRep). Int -> forall (x :: TYPE a).
                                    forall (a :: RuntimeRep). x
This is a well-kinded type, in an environment-based scheme.  But `typeKind`
will panic, because the kind of the body of a forall must not mention
the forall'd variable (and the inner forall's body appears to do so).

It might be possible to make `exprType` and `typeKind` more complicated, so that
they do renaming on the fly.  But instead we impose

INVARIANT (NoTypeShadowing):
  In every Core term (Expr) and core type (Type),
  the variable free in a binder's type must be in scope
  at every /occurrence/ of that variable.  In type-system terms:

        fv(t) are not bound in G2
        -------------------------
        G1, x:t, G2 |- x : t

How do we guarantee (NoTypeShadowing)?  The main thing that might
disturb it is /substitution/.  When substituting in a term or type we
need to ensure that the in-scope set includes:

* The /deep/ free vars of the range of the substitution
  E.g.  When substituting  [y :-> x::a->a] into
         /\a. ..y...
  we should have an InScopeSet that includes `a` so that we clone the `/\a`.

* The /deep/ free vars of the term/type in which we are substituting
  E.g when substituting [x :-> blah] into `e`, we must ensure that if we
  clone a binder in `e`, we don't accidentally choose a new binder that
  shadows a deep free var of `e`.

Note [Core letrec invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The Core letrec invariant:

  The right hand sides of all /top-level/ or /recursive/
  bindings must be of lifted type

See "Type#type_classification" in GHC.Core.Type
for the meaning of "lifted" vs. "unlifted".

For the non-top-level, non-recursive case see
Note [Core let-can-float invariant].

At top level, however, there are two exceptions to this rule:

(TL1) A top-level binding is allowed to bind primitive string literal,
      (which is unlifted).  See Note [Core top-level string literals].

(TL2) In Core, we generate a top-level binding for every non-newtype data
constructor worker or wrapper
      e.g.   data T = MkT Int
      we generate
             MkT :: Int -> T
             MkT = \x. MkT x
      (This binding looks recursive, but isn't; it defines a top-level, curried
      function whose body just allocates and returns the data constructor.)

      But if (a) the data constructor is nullary and (b) the data type is unlifted,
      this binding is unlifted.
      e.g.   data S :: UnliftedType where { S1 :: S, S2 :: S -> S }
      we generate
             S1 :: S   -- A top-level unlifted binding
             S1 = S1
      We allow this top-level unlifted binding to exist.

Note [Core let-can-float invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The let-can-float invariant:

    The right hand side of a /non-top-level/, /non-recursive/ binding
    may be of unlifted type, but only if
    the expression is ok-for-speculation
    or the 'Let' is for a join point.

    (For top-level or recursive lets see Note [Core letrec invariant].)

This means that the let can be floated around
without difficulty. For example, this is OK:

   y::Int# = x +# 1#

But this is not, as it may affect termination if the
expression is floated out:

   y::Int# = fac 4#

In this situation you should use @case@ rather than a @let@. The function
'GHC.Core.Utils.needsCaseBinding' can help you determine which to generate, or
alternatively use 'GHC.Core.Make.mkCoreLet' rather than this constructor directly,
which will generate a @case@ if necessary

The let-can-float invariant is initially enforced by mkCoreLet in GHC.Core.Make.

Historical Note [The let/app invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Before 2022 GHC used the "let/app invariant", which applied the let-can-float rules
to the argument of an application, as well as to the RHS of a let.  This made some
kind of sense, because 'let' can always be encoded as application:
   let x=rhs in b   =    (\x.b) rhs

But the let/app invariant got in the way of RULES; see #19313.  For example
  up :: Int# -> Int#
  {-# RULES "up/down" forall x. up (down x) = x #-}
The LHS of this rule doesn't satisfy the let/app invariant.

Indeed RULES is a big reason that GHC doesn't use ANF, where the argument of an
application is always a variable or a constant.  To allow RULES to work nicely
we need to allow lots of things in the arguments of a call.

TL;DR: we relaxed the let/app invariant to become the let-can-float invariant.

Note [Core top-level string literals]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
As an exception to the usual rule that top-level binders must be lifted,
we allow binding primitive string literals (of type Addr#) at the
top level. This allows us to share string literals earlier in the pipeline and
crucially allows other optimizations in the Core2Core pipeline to fire.
Consider,

  f n = let a::Addr# = "foo"#
        in \x -> blah

In order to be able to inline `f`, we would like to float `a` to the top.
Another option would be to inline `a`, but that would lead to duplicating string
literals, which we want to avoid. See #8472.

The solution is simply to allow top-level unlifted binders. We can't allow
arbitrary unlifted expression at the top-level though, unlifted binders cannot
be thunks, so we just allow string literals.

We allow the top-level primitive string literals to be wrapped in Ticks
in the same way they can be wrapped when nested in an expression.
CoreToSTG currently discards Ticks around top-level primitive string literals.
See #14779.

Also see Note [Compilation plan for top-level string literals].

Note [Compilation plan for top-level string literals]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Here is a summary on how top-level string literals are handled by various
parts of the compilation pipeline.

* In the source language, there is no way to bind a primitive string literal
  at the top level.

* In Core, we have a special rule that permits top-level Addr# bindings. See
  Note [Core top-level string literals]. Core-to-core passes may introduce
  new top-level string literals.

  See GHC.Core.Utils.exprIsTopLevelBindable, and exprIsTickedString

* In STG, top-level string literals are explicitly represented in the syntax
  tree.

* A top-level string literal may end up exported from a module. In this case,
  in the object file, the content of the exported literal is given a label with
  the _bytes suffix.

Note [NON-BOTTOM-DICTS invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It is a global invariant (not checkable by Lint) that

  Every dictionary-typed expression is non-bottom
  /except/: a unary class with a single field, either a single method,
            or a single superclass: see (NBD1).

These conditions are captured by GHC.Core.Type.isTerminatingType.

How are we so sure about this?  Dictionaries are built by GHC in only two ways:

* A dictionary function (DFun), arising from an instance declaration.
  DFuns do no computation: they always return a data constructor immediately.
  See DFunUnfolding in GHC.Core.  So the result of a call to a DFun is always
  non-bottom.

  Exception: unary dictionaries: see (NBD1) below.

  Plus: see the Very Nasty Wrinkle in Note [Speculative evaluation]
  in GHC.CoreToStg.Prep

* A superclass selection from some other dictionary. This is harder to guarantee:
  see Note [Recursive superclasses] and Note [Solving superclass constraints]
  in GHC.Tc.TyCl.Instance.

A bad Core-to-Core pass could invalidate this reasoning, but that's too bad.
It's still an invariant of Core programs generated by GHC from Haskell, and
Core-to-Core passes maintain it.

Why is it useful to know that dictionaries are non-bottom?

1. It justifies the use of `-XDictsStrict`;
   see `GHC.Core.Types.Demand.strictifyDictDmd`

2. It means that (eq_sel d) is ok-for-speculation and thus
     case (eq_sel d) of _ -> blah
   can be discarded by the Simplifier.  See these Notes:
   Note [exprOkForSpeculation and type classes] in GHC.Core.Utils
   Note[Speculative evaluation] in GHC.CoreToStg.Prep

Wrinkle (NBD1)
  A unary dictionary with a single method can be non-bottom:
     class UC a where { meth :: a -> a }
  because we could say
     instance UC Int where { meth = error "urk" }
  See Note [Unary class magic] in GHC.Core.TyCon

  A unary class has a single /superclass/ (rather than method) looks as if it
  will always terminate, because the superclass does:
    class C a => UC a where {}
  So we could try to be more clever, and say that a unary class constraint
  always terminates if has a single superclass.

  But maybe that is too clever!  Note [Recursive superclasses] and
  Note [Solving superclass constraints] are very subtle, so it seems safer to
  say that /all/ unary-class constraints might diverge.  Remember, almost all
  classes are non-unary, and thus definitely non-bottom.

Wrinkle (NBD2)
  A class declared in an hs-boot file is an AbstractTyCon inside the module
  loop:
      module Callee where { class UC (a :: Type) }                -- Callee.hs-boot
      module Callee where { class UC a where { ucm :: a -> a } }  -- Callee.hs
  isUnaryClassTyCon returns False for it, but compiling the real declaration
  may reveal a UnaryClassTyCon, whose dictionary is `ucm` and can be bottom.

  Speculating a superclass selection from such a dictionary crashes (#27704).
  So we must treat an AbstractTyCon as possibly unary.

Note [Case expression invariants]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Case expressions are one of the more complicated elements of the Core
language, and come with a number of invariants.  All of them should be
checked by Core Lint.

Native algebraic alternatives can bind one virtual coercion variable after
their ordinary fields. They require checked coverage and branch evidence. The
retained pipeline simplifies them; the ordinary optimizer does not. See
Note [Native algebraic branch evidence] in GHC.Core.Lint.

1. The list of alternatives may be empty;
   See Note [Empty case alternatives]

2. The 'DEFAULT' case alternative must be first in the list,
   if it occurs at all.  Checked in GHC.Core.Lint.checkCaseAlts.

3. The remaining cases are in order of (strictly) increasing
     tag  (for 'DataAlts') or
     lit  (for 'LitAlts').
   This makes finding the relevant constructor easy, and makes
   comparison easier too.   Checked in GHC.Core.Lint.checkCaseAlts.

4. The list of alternatives must be exhaustive. An /exhaustive/ case
   does not necessarily mention all constructors:

   @
        data Foo = Red | Green | Blue
        ... case x of
              Red   -> True
              other -> f (case x of
                              Green -> ...
                              Blue  -> ... ) ...
   @

   The inner case does not need a @Red@ alternative, because @x@
   can't be @Red@ at that program point.

   This is not checked by Core Lint -- it's very hard to do so.
   E.g. suppose that inner case was floated out, thus:
         let a = case x of
                   Green -> ...
                   Blue  -> ... )
         case x of
           Red   -> True
           other -> f a
   Now it's really hard to see that the Green/Blue case is
   exhaustive.  But it is.

   If you have a case-expression that really /isn't/ exhaustive,
   we may generate seg-faults.  Consider the Green/Blue case
   above.  Since there are only two branches we may generate
   code that tests for Green, and if not Green simply /assumes/
   Blue (since, if the case is exhaustive, that's all that
   remains).  Of course, if it's not Blue and we start fetching
   fields that should be in a Blue constructor, we may die
   horribly. See also Note [Core Lint guarantee] in GHC.Core.Lint.

5. Floating-point values must not be scrutinised against literals.
   See #9238 and Note [Rules for floating-point comparisons]
   in GHC.Core.Opt.ConstantFold for rationale.  Checked in lintCaseExpr;
   see the call to isFloatingPrimTy.

6. The 'ty' field of (Case scrut bndr ty alts) is the type of the
   /entire/ case expression.  Checked in lintAltExpr.
   See also Note [Why does Case have a 'Type' field?].

7. The type of the scrutinee must be the same as the type
   of the case binder, obviously.  Checked in lintCaseExpr.

8. The multiplicity of the binders in constructor patterns must be the
   multiplicity of the corresponding field /scaled by the multiplicity of the
   case binder/. Checked in lintCoreAlt.

Note [Why does Case have a 'Type' field?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The obvious alternative is
   exprType (Case scrut bndr alts)
     | (_,_,rhs1):_ <- alts
     = exprType rhs1

But caching the type in the Case constructor
  exprType (Case scrut bndr ty alts) = ty
is better for at least three reasons:

* It works when there are no alternatives (see case invariant 1 above)

* It might be faster in deeply-nested situations.

* It might not be quite the same as (exprType rhs) for one
  of the RHSs in alts. Consider a phantom type synonym
       type S a = Int
   and we want to form the case expression
        case x of { K (a::*) -> (e :: S a) }
   Then exprType of the RHS is (S a), but we cannot make that be
   the 'ty' in the Case constructor because 'a' is simply not in
   scope there. Instead we must expand the synonym to Int before
   putting it in the Case constructor.  See GHC.Core.Utils.mkSingleAltCase.

   So we'd have to do synonym expansion in exprType which would
   be inefficient.

* The type stored in the case is checked with lintInTy. This checks
  (among other things) that it does not mention any variables that are
  not in scope. If we did not have the type there, it would be a bit
  harder for Core Lint to reject case blah of Ex x -> x where
      data Ex = forall a. Ex a.

Note [Core type and coercion invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We allow a /non-recursive/, /non-top-level/ let to bind type and
coercion variables.  These can be very convenient for postponing type
substitutions until the next run of the simplifier.

* A type variable binding must have a RHS of (Type ty)

* A coercion variable binding must have a RHS of (Coercion co)

  It is possible to have terms that return a coercion, but we use
  case-binding for those; e.g.
     case (eq_sel d) of (co :: a ~# b) -> blah
  where eq_sel :: (a~b) -> (a~#b)

  Or even
      case (df @Int) of (co :: a ~# b) -> blah
  Which is very exotic, and I think never encountered; but see
  Note [Equality superclasses in quantified constraints]
  in GHC.Tc.Solver.Dict

Note [Representation polymorphism invariants]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC allows us to abstract over calling conventions using **representation polymorphism**.
For example, we have:

  ($) :: forall (r :: RuntimeRep) (a :: Type) (b :: TYPE r). (a -> b) -> a -> b

In this example, the type `b` is representation-polymorphic: it has kind `TYPE r`,
where the type variable `r :: RuntimeRep` abstracts over the runtime representation
of values of type `b`.

To ensure that programs containing representation-polymorphism remain compilable,
we enforce the following representation-polymorphism invariants:

The paper "Levity Polymorphism" [PLDI'17] states the first two invariants:

  I1. The type of a bound variable must have a fixed runtime representation
      (except for join points: See Note [Invariants on join points])
  I2. The type of a function argument must have a fixed runtime representation.

Example of I1:

  \(r::RuntimeRep). \(a::TYPE r). \(x::a). e

    This contravenes I1 because x's type has kind (TYPE r), which has 'r' free.
    We thus wouldn't know how to compile this lambda abstraction.

Example of I2:

  f (undefined :: (a :: TYPE r))

    This contravenes I2: we are applying the function `f` to a value
    with an unknown runtime representation.

Note that these two invariants require us to check other types than just the
types of bound variables and types of function arguments, due to transformations
that GHC performs. For example, the definition

  myCoerce :: forall {r} (a :: TYPE r) (b :: TYPE r). Coercible a b => a -> b
  myCoerce = coerce

is invalid, because `coerce` has no binding (see GHC.Types.Id.Make.coerceId).
So, before code-generation, GHC saturates the RHS of 'myCoerce' by performing
an eta-expansion (see GHC.CoreToStg.Prep.maybeSaturate):

  myCoerce = \ (x :: TYPE r) -> coerce x

However, this transformation would be invalid, because now the binding of x
in the lambda abstraction would violate I1.

See Note [Representation-polymorphism checking built-ins] in GHC.Tc.Utils.Concrete
and Note [Linting representation-polymorphic builtins] in GHC.Core.Lint for
more details.

Note that we currently require something slightly stronger than a fixed runtime
representation: we check whether bound variables and function arguments have a
/fixed RuntimeRep/ in the sense of Note [Fixed RuntimeRep] in GHC.Tc.Utils.Concrete.
See Note [Representation polymorphism checking] in GHC.Tc.Utils.Concrete
for an overview of how we enforce these invariants in the typechecker.

Note [Empty case alternatives]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The alternatives of a case expression should be exhaustive.  But
this exhaustive list can be empty!

* A case expression can have empty alternatives if (and only if) the
  scrutinee is bound to raise an exception or diverge. When do we know
  this?  See Note [Bottoming expressions] in GHC.Core.Utils.

* The possibility of empty alternatives is one reason we need a type on
  the case expression: if the alternatives are empty we can't get the
  type from the alternatives!

* In the case of empty types (see Note [Bottoming expressions]), say
    data T
  we do NOT want to replace
    case (x::T) of Bool {}   -->   error Bool "Inaccessible case"
  because x might raise an exception, and *that*'s what we want to see!
  (#6067 is an example.) To preserve semantics we'd have to say
     x `seq` error Bool "Inaccessible case"
  but the 'seq' is just such a case, so we are back to square 1.

* We can use the empty-alternative construct to coerce error values from
  one type to another.  For example

    f :: Int -> Int
    f n = error "urk"

    g :: Int -> (# Char, Bool #)
    g x = case f x of { 0 -> ..., n -> ... }

  Then if we inline f in g's RHS we get
    case (error Int "urk") of (# Char, Bool #) { ... }
  and we can discard the alternatives since the scrutinee is bottom to give
    case (error Int "urk") of (# Char, Bool #) {}

  This is nicer than using an unsafe coerce between Int ~ (# Char,Bool #),
  if for no other reason that we don't need to instantiate the (~) at an
  unboxed type.

* We treat a case expression with empty alternatives as trivial iff
  its scrutinee is (see GHC.Core.Utils.exprIsTrivial).  This is actually
  important; see Note [Empty case is trivial] in GHC.Core.Utils

* We lower empty cases in GHC.CoreToStg.coreToStgExpr to an eval on the
  scrutinee.

Historical Note: We used to lower EmptyCase in CorePrep by way of an
unsafeCoercion on the scrutinee, but that yielded panics in CodeGen when
we were beginning to eta expand in arguments, plus required to mess with
heterogenously-kinded coercions. It's simpler to stick to it just a bit longer.

Note [Join points]
~~~~~~~~~~~~~~~~~~
In Core, a *join point* is a specially tagged function whose only occurrences
are saturated tail calls. A tail call can appear in these places:

  1. In the branches (not the scrutinee) of a case
  2. Underneath a let (value or join point)
  3. Inside another join point

We write a join-point declaration as
  join j @a @b x y = e1 in e2,
like a let binding but with "join" instead (or "join rec" for "let rec"). Note
that we put the parameters before the = rather than using lambdas; this is
because it's relevant how many parameters the join point takes *as a join
point.* This number is called the *join arity,* distinct from arity because it
counts types as well as values. Note that a join point may return a lambda! So
  join j x = x + 1
is different from
  join j = \x -> x + 1
The former has join arity 1, while the latter has join arity 0.

The identifier for a join point is called a join id or a *label.* An invocation
is called a *jump.* We write a jump using the jump keyword:

  jump j 3

The words *label* and *jump* are evocative of assembly code (or Cmm) for a
reason: join points are indeed compiled as labeled blocks, and jumps become
actual jumps (plus argument passing and stack adjustment). There is no closure
allocated and only a fraction of the function-call overhead. Hence we would
like as many functions as possible to become join points (see OccurAnal) and
the type rules for join points ensure we preserve the properties that make them
efficient.

In the actual AST, a join point is indicated by the IdDetails of the binder: a
local value binding gets 'VanillaId' but a join point gets a 'JoinId' with its
join arity.

For more details, see the paper:

  Luke Maurer, Paul Downen, Zena Ariola, and Simon Peyton Jones. "Compiling
  without continuations." Submitted to PLDI'17.

  https://www.microsoft.com/en-us/research/publication/compiling-without-continuations/

Note [Invariants on join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Join points must follow these invariants:

  1. All occurrences must be tail calls. Each of these tail calls must pass the
     same number of arguments, counting both types and values; we call this the
     "join arity" (to distinguish from regular arity, which only counts values).

     See Note [Join points are less general than the paper]

  2. For join arity n, the right-hand side must begin with at least n lambdas.
     No ticks, no casts, just lambdas!  C.f. GHC.Core.Utils.joinRhsArity.

     2a. Moreover, this same constraint applies to any unfolding of
         the binder.  Reason: if we want to push a continuation into
         the RHS we must push it into the unfolding as well.

     2b. The Arity (in the IdInfo) of a join point varies independently of the
         join-arity. For example, we could have
             j x = case x of { T -> \y.y; F -> \y.3 }
         Its join-arity is 1, but its idArity is 2; and we do not eta-expand
         join points: see Note [Do not eta-expand join points] in
                          GHC.Core.Opt.Simplify.Utils.

         Allowing the idArity to be bigger than the join-arity is
         important in arityType; see GHC.Core.Opt.Arity
         Note [Arity for recursive join bindings]

         Historical note: see #17294.

  3. If the binding is recursive, then all other bindings in the recursive group
     must also be join points.

  4. The binding's type must not be polymorphic in its return type (as defined
     in Note [The polymorphism rule of join points]).

However, join points have simpler invariants in other ways

  5. A join point can have an unboxed type without the RHS being
     ok-for-speculation (i.e. drop the let-can-float invariant)
     e.g.  let j :: Int# = factorial x in ...

  6. The RHS of join point is not required to have a fixed runtime representation,
     e.g.  let j :: r :: TYPE l = fail (##) in ...
     This happened in an intermediate program #13394

Examples:

  join j1  x = 1 + x in jump j (jump j x)  -- Fails 1: non-tail call
  join j1' x = 1 + x in if even a
                          then jump j1 a
                          else jump j1 a b -- Fails 1: inconsistent calls
  join j2  x = flip (+) x in j2 1 2        -- Fails 2: not enough lambdas
  join j2' x = \y -> x + y in j3 1         -- Passes: extra lams ok
  join j @a (x :: a) = x                   -- Fails 4: polymorphic in ret type

Invariant 1 applies to left-hand sides of rewrite rules, so a rule for a join
point must have an exact call as its LHS.

Strictly speaking, invariant 3 is redundant, since a call from inside a lazy
binding isn't a tail call. Since a let-bound value can't invoke a free join
point, then, they can't be mutually recursive. (A Core binding group *can*
include spurious extra bindings if the occurrence analyser hasn't run, so
invariant 3 does still need to be checked.) For the rigorous definition of
"tail call", see Section 3 of the paper (Note [Join points]).

Invariant 4 is subtle; see Note [The polymorphism rule of join points].

Invariant 6 is to enable code like this:

  f = \(r :: RuntimeRep) (a :: TYPE r) (x :: T).
      join j :: a
           j = error @r @a "bloop"
      in case x of
           A -> j
           B -> j
           C -> error @r @a "blurp"

Core Lint will check these invariants, anticipating that any binder whose
OccInfo is marked AlwaysTailCalled will become a join point as soon as the
simplifier (or simpleOptPgm) runs.

Note [Join points are less general than the paper]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the paper "Compiling without continuations", this expression is
perfectly valid:

    join { j = \_ -> e }
    in (case blah of       )
       (  True  -> j void# ) arg
       (  False -> blah    )

assuming 'j' has arity 1.   Here the call to 'j' does not look like a
tail call, but actually everything is fine. See Section 3, "Managing \Delta"
in the paper.

In GHC, however, we adopt a slightly more restrictive subset, in which
join point calls must be tail calls.  I think we /could/ loosen it up, but
in fact the simplifier ensures that we always get tail calls, and it makes
the back end a bit easier I think.  Generally, just less to think about;
nothing deeper than that.

Note [The type of a join point]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A join point has the same type it would have as a function. That is, if it takes
an Int and a Bool and its body produces a String, its type is `Int -> Bool ->
String`. Natural as this may seem, it can be awkward. A join point shouldn't be
thought to "return" in the same sense a function does---a jump is one-way. This
is crucial for understanding how case-of-case interacts with join points:

  case (join
          j :: Int -> Bool -> String
          j x y = ...
        in
          jump j z w) of
    "" -> True
    _  -> False

The simplifier will pull the case into the join point (see Note [Join points
and case-of-case] in GHC.Core.Opt.Simplify):

  join
    j :: Int -> Bool -> Bool -- changed!
    j x y = case ... of "" -> True
                        _  -> False
  in
    jump j z w

The body of the join point now returns a Bool, so the label `j` has to
have its type updated accordingly, which is done by
GHC.Core.Opt.Simplify.Env.adjustJoinPointType. Inconvenient though
this may be, it has the advantage that 'GHC.Core.Utils.exprType' can
still return a type for any expression, including a jump.

Relationship to the paper

This plan differs from the paper (see Note [Invariants on join
points]). In the paper, we instead give j the type `Int -> Bool ->
forall a. a`. Then each jump carries the "return type" as a parameter,
exactly the way other non-returning functions like `error` work:

  case (join
          j :: Int -> Bool -> forall a. a
          j x y = ...
        in
          jump j z w @String) of
    "" -> True
    _  -> False

Now we can move the case inward and we only have to change the jump:

  join
    j :: Int -> Bool -> forall a. a
    j x y = case ... of "" -> True
                        _  -> False
  in
    jump j z w @Bool

(Core Lint would still check that the body of the join point has the right type;
that type would simply not be reflected in the join id.)

Note [The polymorphism rule of join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Invariant 4 of Note [Invariants on join points] forbids a join point to be
polymorphic in its return type. That is, if its type is

  forall a1 ... ak. t1 -> ... -> tn -> r

where its join arity is k+n, none of the type parameters ai may occur free in r.

In some way, this falls out of the fact that given

  join
     j @a1 ... @ak x1 ... xn = e1
  in e2

then all calls to `j` are in tail-call positions of `e`, and expressions in
tail-call positions in `e` have the same type as `e`.
Therefore the type of `e1` -- the return type of the join point -- must be the
same as the type of e2.
Since the type variables aren't bound in `e2`, its type can't include them, and
thus neither can the type of `e1`.

This unfortunately prevents the `go` in the following code from being a
join-point:

  iter :: forall a. Int -> (a -> a) -> a -> a
  iter @a n f x = go @a n f x
    where
      go :: forall a. Int -> (a -> a) -> a -> a
      go @a 0 _ x = x
      go @a n f x = go @a (n-1) f (f x)

In this case, a static argument transformation would fix that (see
ticket #14620):

  iter :: forall a. Int -> (a -> a) -> a -> a
  iter @a n f x = go' @a n f x
    where
      go' :: Int -> (a -> a) -> a -> a
      go' 0 _ x = x
      go' n f x = go' (n-1) f (f x)

In general, loopification could be employed to do that (see #14068.)

Can we simply drop the requirement, and allow `go` to be a join-point? We
could, and it would work. But we could not longer apply the case-of-join-point
transformation universally. This transformation would do:

  case (join go @a n f x = case n of 0 -> x
                                     n -> go @a (n-1) f (f x)
        in go @Bool n neg True) of
    True -> e1; False -> e2

 ===>

  join go @a n f x = case n of 0 -> case x of True -> e1; False -> e2
                               n -> go @a (n-1) f (f x)
  in go @Bool n neg True

but that is ill-typed, as `x` is type `a`, not `Bool`.


This also justifies why we do not consider the `e` in `e |> co` to be in
tail position: A cast changes the type, but the type must be the same. But
operationally, casts are vacuous, so this is a bit unfortunate! See #14610 for
ideas how to fix this.

Note [Join points, casts, and ticks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Point (1) of Note [Invariants on join points] says that a join point
must always be tail called.  But what precisely does "tail called" mean
in the presence of (a) casts and (b) ticks?

Example (CAST)
  let j x = rhs in
  case y of { True -> j 1 |> co; False -> j 2 }

Example (TICK)
  let j x = rhs in
  case y of { True -> <tick t> (j 1); False -> j 2 }

Answer: in Core:

  (JCT1) A tail call cannot be under a cast.

    Thus, in (CAST), `j` is not a join point.

  (JCT2) A tail call cannot be under a cost-centre-scoped tick.

    Thus, in  (TICK), `j` is a join point only if tick `t` has soft scope
    (as per Note [Scoping ticks and counting ticks] in GHC.Tickish).

The Big Reason for these choices is that the Simplifier moves the continuation
into the RHS of a join point, as explained in Note [Join points and case-of-case]
in GHC.Core.Opt.Simplify.Iteration:

   K[ join j x = rhs in body ]  -->  join j x = K[rhs] in K[body]

and K then evaporates when it encounters the tail call:

   K[jump j v]  -->  jump j v

These transformations:
  * Are ill-typed if the tail is under a cast, hence (JCT1)
  * Change cost semantics if the tick has cost-centre scope, hence (JCT2)

The occurrence analyser is careful not to treat an occurrence as a tail call if
it falls under (JCT1) or (JCT2), by using 'markAllNonTail'.

However, during /code generation/ the key thing about a join point is that
  * The binding does no allocation
  * A tail call can be implemented by "adjust stack pointer and jump".

This code-gen strategy works fine even if the "tail call" occurs under
/arbitrary/ ticks and casts.  Hence:

(JCT3) In CorePrep, the occurrence analyser is called with a special flag that
   /does/ treat `j` as tail-called in Example (CAST) and Example (TICK).
   Core Prep then uses 'joinPointBinding_maybe', which turns always-tail-called
   let bindings into join points, thus recovering join-point-hood.

See also Note [Linting join points with casts or ticks] in GHC.Core.Lint.

Examples
========

  Join point jumps under ticks (#14242, #26157, #26642, #26693)
  ============================
  In #26693 we had:

    join { j :: Bool -> Int -> IO (); j _ = guts }
    in case b of
      False -> scc<foo> jump j True
      True  ->          jump j False

  If we try to push the application to an argument 'arg :: Int' into this
  expression, we first get:

    join { j :: Bool -> IO (); j _ = guts arg ] }
    in case b of
      False -> (scc<foo> jump j True) arg
      True  ->           jump j False arg

  We then rely on 'trimJoinCont' to remove the argument. In this case, this fails
  for the first branch, because 'trimJoinCont' doesn't look through profiling
  ticks. Were we to address this, it's still not clear what code we would want to
  end up with, as we don't want to misattribute profiling costs.
  We could plausibly transform to the following:

    join { j :: Bool -> IO (); j scc_or_null _ = (setSCC# scc_or_null guts) arg ] }
    in case b of
      False -> jump j <foo> True
      True  -> jump j null  False

  where `setSCC#` is a new primop that would set the current cost centre pointer
  (or no-op if the given pointer is null). However:
    - this primop doesn't exist today,
    - it requires adding an argument to the join point (hence changing its arity)

  Note that soft scope ticks are floated out by the simplifier (see the
  'tickishHasSoftScope' guard in 'GHC.Core.Opt.Simplify.Iteration.simplTick'),
  so don't suffer from the same problem.

  Join point jumps under casts (#14610, #21716, #26422)
  ============================
  Consider:

    newtype Age = MkAge Int   -- axAge :: Age ~ Int
    f :: Int -> ...

    f (join j :: Bool -> Age
            j x = (rhs1 :: Age)
       in case v of
           Just x  -> ((j x) |> axAge) :: Int
           Nothing -> rhs2)

  If we try to use the case of case transformation to push 'f' inwards, we would
  get:

     join j' x = f (rhs1 :: Age)
     in case v of
        Just x  -> (j' x |> axAge)
        Nothing -> f rhs2

  which is utterly bogus, as we are now passing an argument of type 'Age' to
  'f', which expects an 'Int'.

  The alternative would be to implement a transformation of the form

      join { j x = blah }
      in case e of
        False -> j True  |> co1
        True  -> j False |> co2

    ====>

      join { j x co = blah |> co }
      in case e of
        False -> j True  co1
        True  -> j False co2

  by adding a coercion argument to the join point. We don't do this currently.


Note [Strict fields in Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In Core, evaluating a data constructor worker evaluates its strict fields.

In other words, let's say we have the following data type

  data T a b = MkT !a b

Now if `xs` reduces to `error "boom"`, then `MkT xs b` will throw that error.
Consequently, it is sound to seq the field before the call to the constructor,
e.g., with `case xs of xs' { __DEFAULT -> MkT xs' b }`.
Let's call this transformation "field eval insertion".

Note in particular that the data constructor application `MkT xs b` above is
*not* a value, unless `xs` is!

This has pervasive effect on the Core pipeline:

(SFC1) `exprIsHNF`/`exprIsConLike`/`exprOkForSpeculation` need to assert that the
    strict arguments of a DataCon worker are values/ok-for-spec themselves.

(SFC2) `exprIsConApp_maybe` inserts field evals in the `FloatBind`s it returns, so
    that the Simplifier, Constant-folding, the pattern-match checker, etc. all
    see the inserted field evals when they match on strict workers.

    For example,
      exprIsConApp_maybe (MkT e1 e2)
        = Just ([FloatCase e1 x], MkT, [x,e2])
    Meaning that (MkT e1 e2) is indeed a data constructor application, but if
    you want to decompose it (which is the purpose of exprIsConApp_maybe) you
    must evaluate e1 first.
    In case of case-of-known constructor, we get the rewrite
      case MkT e1 e2 of MkT xs' b' -> b'
      ==>
      case e1 of xs' { __DEFAULT -> e2 }
    which crucially retains the eval on e1.

(SFC3) The demand signature of a data constructor is strict in strict field
    position and lazy in non-strict fields. Likewise the demand *transformer*
    of a DataCon worker can stricten up demands on strict field args.
    See Note [Demand transformer for data constructors].

(SFC4) In the absence of `-fpedantic-bottoms`, it is still possible that some seqs
    are ultimately dropped or delayed due to eta-expansion.
    See Note [Dealing with bottom].

Strict field semantics is exploited and lowered in STG during EPT enforcement;
see Note [EPT enforcement lowers strict constructor worker semantics] for the
connection.

It might be tempting to think that strict fields could be implemented in terms
of unlifted fields. However, unlifted fields behave differently when the data
constructor is partially applied; see Note [exprIsHNF for function applications]
for an example.

Historical Note:
The delightfully simple description of strict field semantics is the result of
a long saga (#20749, the bits about strict data constructors in #21497, #22475),
where we tried a more lenient (but actually not) semantics first that would
allow both strict and lazy implementations of DataCon workers. This was favoured
because the "pervasive effect" throughout the compiler was deemed too large
(when it really turned out to be quite modest).
Alas, this semantics would require us to implement `exprIsHNF` in *exactly* the
same way as above, otherwise the analysis would not be conservative wrt. the
lenient semantics (which includes the strict one). It is also much harder to
explain and maintain, as it turned out.

Note [Core binder IdInfo invariants]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We allow the following IdInfo on different sorts of Core binders.
See the fields in GHC.Types.Id.Info.IdInfo:

We classify binders into
  * let-binders                    let x=rhs in body
  * lambda binders                 (\x. e)
  * case binders                   case e of x { ... }
  * case-alternative binders       case e of _ { K x y -> ... }

                         Let     Lambda   Case/case-alt
    ---------------------------------------------
    Occurrence           Yes     Yes      Yes

    InlinePrag           Yes     No       No
    Strictness (DmdSig)  Yes     No       No
    CPR info (CprSig)    Yes     No       No
    CAF                  Yes     No       No
    Arity                Yes     No       No
    Call-arity           Yes     No       No
    Rules (RuleInfo)     Yes     No       No
    Unfolding            Yes     No(CBI1) evaldUnfolding only (CBI2)
    Demand info          Yes     Yes      Yes
    One-shot             No      Yes      No
    ------------------------------------------------

The predicate `GHC.Types.Id.lamBndrInfoOK` checks the Lambda and Case columns
of this table (except one-shot info), and Core Lint applies it to every
non-let binder (`lintIdBndr`).

Generally, lambda binders have only IdInfo that describes their /use/
(e.g. occ-info, demand info) not their /definition/.   See esp (CBI1).

Case and case-alternative binders are similar because again they lack a definition,
and because they can /become/ a lambda binder when `mkDupableAlt` abstracts over them.

Places that must take care to maintain these invariants (#27965):

* There are a number of places in the desugarer that take a let-binder, possibly
  with pragmas etc, and turns it into a strict `case` expression, whose
  case-bindershould not have this IdInfo. They all go via the auxiliary function
  `GHC.Core.Utils.mkCaseFromLet` which in turn calls
  `GHC.Types.Id.mkCaseBndrFromLetBndr`; or they call the latter directly.

* The Simplifier, when it uses a StrictBind continuation for a strict
  let-binding  let x = rhs in body. When duplicating `StrictBind`,
  `mkDupableContWithDmds` may turn `x` into the lambda binder of a join
  point, so it uses `mkLamBndrFromLetBndr` to do so.
  See (SB3) in Note [StrictBind] in GHC.Core.Opt.Simplify.Iteration.


(CBI1) Based on #17530 and #21496 we never attach unfoldings of any kind to lambda
       binders, not even `evaldUnfolding`.

       It's just too easy for the call site to change and invalidate the unfolding.
       E.g. the caller of the lambda drops a seq (e.g. because the lambda is strict
       in its binder) which in turn makes the OtherCon[] unfolding a lie.  So
       unfoldings on lambda binders can never really be trusted when on lambda
       binders if there is the chance of the call site to change. So it's easiest to
       just never attach any to lambda binders to begin with, as well as stripping
       them off if we e.g. float out an expression while abstracting over some
       arguments.

(CBI2) See Note [Evaluated-ness on case binders]

(CBI3) Note that /occurrences/ may have IdInfo that is not present on the binder.
   Notably, consider  case e of r { Just x -> ..r...; Nothing -> ...r... }
   The occurrence of `r` in the (Just x) branch will have an unfolding `Just x`,
   and similarly in the `Nothing` branch.  But the /binder/ of `r` has only
   `evaldUnfolding` See Note [Evaluated-ness on case binders]

Note [Evaluated-ness on case binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The binding site of an Id in a case expression (case-binder or case alternative) may
carry an `OtherCon []` (aka `evaldUnfolding`).  meaning "this variable is certainly
evaluated".  Specifically:

* Case binders are always evaluated.  `GHC.Core.Opt.Simplify.Iteration.simplAlts` and
  CorePrep add `evaldUnfolding` to every case binder.

* Case-alternative binders for strict constructor fields
      data T = MkT !Int Int
      case x of MkT y z -> ...
  `y` gets an evaldUnfolding.

  This is done by `GHC.Core.Utils.dataConRepFSInstPat` (used by the interface-file loader,
  among others), `GHC.Core.SimpleOpt`, the Simplifier (`adjustFieldsIdInfo`), and
  worker/wrapper (for the argument and CPR result binders it makes;
  see Note [Record evaluated-ness in worker/wrapper] in GHC.Core.Opt.WorkWrap.Utils).

Why is this information on the /binder/?  Within the Simplifier it is not
needed: in each case alternative the Simplifier adds a more precise unfolding
for the case binder (and evaluated-ness for strict-field binders) to its
in-scope set, and refreshes every occurrence from that.  But many other passes
rebuild variable occurrences /from the binder/: substitution-based passes
(SimpleOpt, Specialise, SpecConstr, CSE), SetLevels/FloatOut, the binder swap in
the occurrence analyser, CoreTidy, and CorePrep.  After such a pass, an
occurrence knows that the variable is evaluated only if the binder does.

That knowledge is used, mainly via `exprIsHNF`/`varIsHNF` (not by
`exprOkForSpeculation`; see Note [exprOkForSpeculation and evaluated variables]
in GHC.Core.Utils), by:

* CorePrep: deciding whether a let-binding is a value (allocate directly) or
  a thunk, e.g. `let x = Box y` where `y` is a strict field.
  See Note [Pin evaluatedness on floats] in GHC.CoreToStg.Prep.  CorePrep runs
  just after CoreTidy, which propagates binder IdInfo to occurrences.

* SetLevels/FloatOut: floating single-alternative cases out of loops, when the
  scrutinee is evaluated; see Note [Floating single-alternative cases] in
  GHC.Core.Opt.SetLevels.  Also the call-by-value marks given to abstracted
  variables (`GHC.Types.Id.transferPolyIdInfo`).

* Worker/wrapper: `move_transit_vars` avoids an unboxed 1-tuple for a single
  evaluated transit variable (test T18109); and the CPR result binders of the
  wrapper remain evaluated (tests T13077a, #13027).  The latter matters because
  unboxed-tuple alternatives take a fast path in the Simplifier's
  `adjustFieldsIdInfo`, and so get evaluated-ness only from the binder.

* SimpleOpt: eliminating a case on an evaluated variable, and `mkFieldSeqFloats`.

* Minor heuristic uses: FloatIn (the late FloatIn runs after FloatOut and CSE
  with no Simplifier in between) and occurrences created by CSE or the binder
  swap, until the next Simplifier run.

Core Lint does /not/ depend on this information.  Nor does anything in STG or
tag inference.

Removing the information from the binders would require these passes to track
evaluated-ness in an environment instead (as SpecConstr already does with its
ValueEnv), which they currently don't.  So we allow an OtherCon unfolding (and
only that) on case binders and case-alternative binders:
see the table in Note [Core binder IdInfo invariants]



************************************************************************
*                                                                      *
            In/Out type synonyms
*                                                                      *
********************************************************************* -}

{- Many passes apply a substitution, and it's very handy to have type
   synonyms to remind us whether or not the substitution has been applied -}

-- Pre-cloning or substitution
type InBndr     = CoreBndr
type InType     = Type
type InKind     = Kind
type InBind     = CoreBind
type InExpr     = CoreExpr
type InAlt      = CoreAlt
type InArg      = CoreArg
type InCoercion = Coercion

-- Post-cloning or substitution
type OutBndr      = CoreBndr
type OutType      = Type
type OutKind      = Kind
type OutCoercion  = Coercion
type OutCoercionR = CoercionR
type OutBind      = CoreBind
type OutExpr      = CoreExpr
type OutAlt       = CoreAlt
type OutArg       = CoreArg
type MOutCoercion = MCoercion


{-
************************************************************************
*                                                                      *
                Orphans
*                                                                      *
************************************************************************
-}

-- | Is this instance an orphan?  If it is not an orphan, contains an 'OccName'
-- witnessing the instance's non-orphanhood.
-- See Note [Orphans]
data IsOrphan
  = IsOrphan
  | NotOrphan !OccName -- The OccName 'n' witnesses the instance's non-orphanhood
                      -- In that case, the instance is fingerprinted as part
                      -- of the definition of 'n's definition
    deriving Data

-- | Returns true if 'IsOrphan' is orphan.
isOrphan :: IsOrphan -> Bool
isOrphan IsOrphan = True
isOrphan _ = False

-- | Returns true if 'IsOrphan' is not an orphan.
notOrphan :: IsOrphan -> Bool
notOrphan NotOrphan{} = True
notOrphan _ = False

chooseOrphanAnchor :: NameSet -> IsOrphan
-- Something (rule, instance) is relate to all the Names in this
-- list. Choose one of them to be an "anchor" for the orphan.  We make
-- the choice deterministic to avoid gratuitous changes in the ABI
-- hash (#4012).  Specifically, use lexicographic comparison of
-- OccName rather than comparing Uniques
--
-- NB: 'minimum' use Ord, and (Ord OccName) works lexicographically
--
chooseOrphanAnchor local_names = case nonEmpty $ nonDetEltsUniqSet local_names of
    Nothing -> IsOrphan
    Just local_names -> NotOrphan (minimum (NE.map nameOccName local_names))
    -- It's OK to use nonDetEltsUFM here, see comments above

instance Binary IsOrphan where
    put_ bh IsOrphan = putByte bh 0
    put_ bh (NotOrphan n) = do
        putByte bh 1
        put_ bh n
    get bh = do
        h <- getByte bh
        case h of
            0 -> return IsOrphan
            _ -> do
                n <- get bh
                return $ NotOrphan n

instance NFData IsOrphan where
  rnf IsOrphan = ()
  rnf (NotOrphan n) = rnf n

{-
Note [Orphans]
~~~~~~~~~~~~~~
Class instances, rules, and family instances are divided into orphans
and non-orphans.  Roughly speaking, an instance/rule is an orphan if
its left hand side mentions nothing defined in this module.  Orphan-hood
has two major consequences

 * A module that contains orphans is called an "orphan module".  If
   the module being compiled depends (transitively) on an orphan
   module M, then M.hi is read in regardless of whether M is otherwise
   needed. This is to ensure that we don't miss any instance decls in
   M.  But it's painful, because it means we need to keep track of all
   the orphan modules below us.

 * The "visible orphan modules" are all the orphan module in the transitive
   closure of the imports of this module.

 * During instance lookup, we filter orphan instances depending on
   whether or not the instance is in a visible orphan module.

 * A non-orphan is not finger-printed separately.  Instead, for
   fingerprinting purposes it is treated as part of the entity it
   mentions on the LHS.  For example
      data T = T1 | T2
      instance Eq T where ....
   The instance (Eq T) is incorporated as part of T's fingerprint.

   In contrast, orphans are all fingerprinted together in the
   mi_orph_hash field of the ModIface.

   See GHC.Iface.Recomp.addFingerprints.

Orphan-hood is computed
  * For class instances:
    when we make a ClsInst in GHC.Core.InstEnv.mkLocalClsInst
      (because it is needed during instance lookup)
    See Note [When exactly is an instance decl an orphan?]
        in GHC.Core.InstEnv

  * For rules
    when we generate a CoreRule (GHC.Core.Rules.mkRule)

  * For family instances:
    when we generate an IfaceFamInst (GHC.Iface.Make.instanceToIfaceInst)

Orphan-hood is persisted into interface files, in ClsInst, FamInst,
and CoreRules.

-}

{-
************************************************************************
*                                                                      *
\subsection{Rewrite rules}
*                                                                      *
************************************************************************

The CoreRule type and its friends are dealt with mainly in GHC.Core.Rules, but
GHC.Core.FVs, GHC.Core.Subst, GHC.Core.Ppr, GHC.Core.Tidy also inspect the
representation.
-}


-- | A 'CoreRule' is:
--
-- * \"Local\" if the function it is a rule for is defined in the
--   same module as the rule itself.
--
-- * \"Orphan\" if nothing on the LHS is defined in the same module
--   as the rule itself
data CoreRule
  = Rule {
        ru_name :: RuleName,            -- ^ Name of the rule, for communication with the user
        ru_act  :: ActivationGhc,    -- ^ When the rule is active

        -- Rough-matching stuff
        -- see comments with InstEnv.ClsInst( is_cls, is_rough )
        ru_fn    :: !Name,               -- ^ Name of the 'GHC.Types.Id.Id' at the head of this rule
        ru_rough :: [Maybe Name],       -- ^ Name at the head of each argument to the left hand side

        -- Proper-matching stuff
        -- see comments with InstEnv.ClsInst( is_tvs, is_tys )
        ru_bndrs :: [CoreBndr],         -- ^ Variables quantified over
        ru_args  :: [CoreExpr],         -- ^ Left hand side arguments

        -- And the right-hand side
        ru_rhs   :: CoreExpr,           -- ^ Right hand side of the rule
                                        -- Occurrence info is guaranteed correct
                                        -- See Note [OccInfo in unfoldings and rules]

        -- Locality
        ru_auto :: Bool,   -- ^ @True@  <=> this rule is auto-generated
                           --               (notably by Specialise or SpecConstr)
                           --   @False@ <=> generated at the user's behest
                           -- See Note [Trimming auto-rules] in "GHC.Iface.Tidy"
                           -- for the sole purpose of this field.

        ru_origin :: !Module,   -- ^ 'Module' the rule was defined in, used
                                -- to test if we should see an orphan rule.

        ru_orphan :: !IsOrphan, -- ^ Whether or not the rule is an orphan.

        ru_local :: Bool        -- ^ @True@ iff the fn at the head of the rule is
                                -- defined in the same module as the rule
                                -- and is not an implicit 'Id' (like a record selector,
                                -- class operation, or data constructor).  This
                                -- is different from 'ru_orphan', where a rule
                                -- can avoid being an orphan if *any* Name in
                                -- LHS of the rule was defined in the same
                                -- module as the rule.
    }

  -- | Built-in rules are used for constant folding
  -- and suchlike.  They have no free variables.
  -- A built-in rule is always visible (there is no such thing as
  -- an orphan built-in rule.)
  | BuiltinRule {
        ru_name  :: RuleName,            -- ^ As above
        ru_key   :: KnownKey,     -- ^ Identifies the function
                                         -- Not its Name because BuiltInRules are constants
                                         -- and GHC doesn't know the defining module
                                         -- See Note [Overview of known entities]
        ru_nargs :: Int,        -- ^ Number of arguments that 'ru_try' consumes,
                                -- if it fires, including type arguments
        ru_try   :: RuleFun
                -- ^ This function does the rewrite.  It given too many
                -- arguments, it simply discards them; the returned 'CoreExpr'
                -- is just the rewrite of function applied to the first 'ru_nargs' args
    }
                -- See Note [Extra args in the target] in GHC.Core.Rules

type RuleFun = RuleOpts -> InScopeEnv
               -> Id -> [CoreExpr]   -- Function applied to these arguments
               -> Maybe RuleMatch

data RuleMatch -- See Note [data RuleMatch]
  = RM { rm_rule   :: CoreRule
       , rm_rhs    :: CoreExpr      -- Rhs of the rule
       , rm_args   :: [CoreExpr]    -- The args of the RHS
       , rm_floats :: FloatBinds    -- Floated let-bindings
                                    -- See Note [Matching lets]
       }

{- Note [data RuleMatch]
~~~~~~~~~~~~~~~~~~~~~~~
A `RuleMatch` returns the result of a successful attempt to match a RULE
against a target.  For example, suppose we have
     RULE forall x,y. f (Just (y,x)) = g x y True
and we match it againt a target
     f (let v = ev in Just (ey, ex)) ez
Then we get the RuleMatch
     RM { rm_rule   = r
        , rm_rhs    = \xy. g x y True
        , rm_args   = [ex, ey]
        , rm_floats = Let v=ev }

Note that:

* The `rm_rule` is the `CoreRule` that matched.
* The `rm_rhs` comes entirely from the RULE
* The `rm_args` are fragments of the original target.
* The `rm_floats` are bindings in the target that got floated out
* The leftover `ez` is not returned; the caller is responsible for
  counting (ruleArity r) arguments.  See Note [Extra args in the target]
-}


-- | The 'InScopeSet' in the 'InScopeEnv' is a /superset/ of variables that are
-- currently in scope. See Note [The InScopeSet invariant].
data InScopeEnv = ISE InScopeSet IdUnfoldingFun

type IdUnfoldingFun = Id -> Unfolding
-- A function that embodies how to unfold an Id if you need
-- to do that in the Rule.  The reason we need to pass this info in
-- is that whether an Id is unfoldable depends on the simplifier phase

isBuiltinRule :: CoreRule -> Bool
isBuiltinRule (BuiltinRule {}) = True
isBuiltinRule _                = False

isAutoRule :: CoreRule -> Bool
isAutoRule (BuiltinRule {}) = False
isAutoRule (Rule { ru_auto = is_auto }) = is_auto

-- | The number of arguments the function must be applied
-- to before the rule can match on it
ruleArity :: CoreRule -> FullArgCount
ruleArity (BuiltinRule {ru_nargs = n}) = n
ruleArity (Rule {ru_args = args})      = length args

ruleName :: CoreRule -> RuleName
ruleName = ru_name

ruleModule :: CoreRule -> Maybe Module
ruleModule Rule { ru_origin } = Just ru_origin
ruleModule BuiltinRule {} = Nothing

ruleActivation :: CoreRule -> ActivationGhc
ruleActivation (BuiltinRule { })       = AlwaysActive
ruleActivation (Rule { ru_act = act }) = act

isLocalRule :: CoreRule -> Bool
isLocalRule (BuiltinRule {})               = False
isLocalRule (Rule { ru_local = is_local }) = is_local

-- | The 'Unique' of the function at the head of the rule left hand side
ruleKey :: CoreRule -> Unique
ruleKey (Rule { ru_fn = name })        = nameUnique name
ruleKey (BuiltinRule { ru_key = key }) = key

-- | Set the 'Name' of the 'GHC.Types.Id.Id' at the head of the rule left hand side
setRuleIdName :: Name -> CoreRule -> CoreRule
setRuleIdName nm rule
  = case rule of
      Rule {}        -> rule { ru_fn = nm }
      BuiltinRule {} -> rule { ru_key = nameUnique nm }

{-
************************************************************************
*                                                                      *
                Floats
*                                                                      *
************************************************************************
-}

type FloatBinds = OrdList FloatBind

emptyFloatBinds :: FloatBinds
emptyFloatBinds = nilOL

isEmptyFloatBinds :: FloatBinds -> Bool
isEmptyFloatBinds = isNilOL

data FloatBind
  = FloatLet  CoreBind
  | FloatCase CoreExpr CoreBndr AltCon [CoreBndr]
      -- case e of y { C ys -> ... }
      -- See Note [Floating single-alternative cases] in GHC.Core.Opt.SetLevels
  | FloatTick CoreTickish

floatsBinders :: FloatBinds -> [Var]
floatsBinders fs = foldr ((++) . floatBinders) [] fs

floatBinders :: FloatBind -> [Var]
floatBinders (FloatLet bnd)       = bindersOf bnd
floatBinders (FloatCase _ b _ bs) = b:bs
floatBinders (FloatTick {})       = []

{-
************************************************************************
*                                                                      *
                Unfoldings
*                                                                      *
************************************************************************

The @Unfolding@ type is declared here to avoid numerous loops

-}

-- | Records the /unfolding/ of an identifier, which is approximately the form the
-- identifier would have if we substituted its definition in for the identifier.
-- This type should be treated as abstract everywhere except in "GHC.Core.Unfold"
data Unfolding
  = NoUnfolding        -- ^ We have no information about the unfolding.

  | BootUnfolding      -- ^ We have no information about the unfolding, because
                       -- this 'Id' came from an @hi-boot@ file.
                       -- See Note [Inlining and hs-boot files] in "GHC.CoreToIface"
                       -- for what this is used for.

  | OtherCon [AltCon]  -- ^ It ain't one of these constructors.
                       -- @OtherCon xs@ also indicates that something has been evaluated
                       -- and hence there's no point in re-evaluating it.
                       -- @OtherCon []@ is used even for non-data-type values
                       -- to indicated evaluated-ness.  Notably:
                       --
                       -- > data C = C !(Int -> Int)
                       -- > case x of { C f -> ... }
                       --
                       -- Here, @f@ gets an @OtherCon []@ unfolding.

  | DFunUnfolding {     -- The Unfolding of a DFunId
                        -- See Note [DFun unfoldings]
                        --     df = /\a1..am. \d1..dn. MkD t1 .. tk
                        --                                 (op1 a1..am d1..dn)
                        --                                 (op2 a1..am d1..dn)
        df_bndrs :: [Var],      -- The bound variables [a1..m],[d1..dn]
        df_con   :: DataCon,    -- The dictionary data constructor (never a newtype datacon)
        df_args  :: [CoreExpr]  -- Args of the data con: types, superclasses and methods,
    }                           -- in positional order

  | CoreUnfolding { -- An unfolding for an Id with no pragma,
                    -- or perhaps a NOINLINE pragma
                    -- (For NOINLINE, the phase, if any, is in the
                    -- InlinePragInfo for this Id.)
        uf_tmpl     :: CoreExpr,         -- The unfolding itself (aka "template")
                                         -- Always occ-analysed;
                                         -- See Note [OccInfo in unfoldings and rules]

        uf_src      :: UnfoldingSource,  -- Where the unfolding came from
        uf_is_top   :: Bool,             -- True <=> top level binding
        uf_cache    :: UnfoldingCache,   -- Cache of flags computable from the expr
                                         -- See Note [Tying the 'CoreUnfolding' knot]
        uf_guidance :: UnfoldingGuidance -- Tells about the *size* of the template.
    }
  -- ^ An unfolding with redundant cached information. Parameters:
  --
  --  uf_tmpl: Template used to perform unfolding;
  --           NB: Occurrence info is guaranteed correct:
  --               see Note [OccInfo in unfoldings and rules]
  --
  --  uf_is_top: Is this a top level binding?
  --
  --  uf_is_value: 'exprIsHNF' template (cached); it is ok to discard a 'seq' on
  --     this variable
  --
  --  uf_is_work_free:  Does this waste only a little work if we expand it inside an inlining?
  --     Basically this is a cached version of 'exprIsWorkFree'
  --
  --  uf_guidance:  Tells us about the /size/ of the unfolding template


-- | Properties of a 'CoreUnfolding' that could be computed on-demand from its template.
-- See Note [UnfoldingCache]
data UnfoldingCache
  = UnfoldingCache {
        uf_is_value   :: !Bool,         -- exprIsHNF template (cached); it is ok to discard
                                        --      a `seq` on this variable
        uf_is_conlike :: !Bool,         -- True <=> applicn of constructor or CONLIKE function
                                        --      Cached version of exprIsConLike
        uf_is_work_free :: !Bool,       -- True <=> doesn't waste (much) work to expand
                                        --          inside an inlining
                                        --      Cached version of exprIsCheap
        uf_expandable :: !Bool          -- True <=> can expand in RULE matching
                                        --      Cached version of exprIsExpandable
    }
  deriving (Eq)

-- | 'UnfoldingGuidance' says when unfolding should take place
data UnfoldingGuidance
  = UnfWhen {   -- Inline without thinking about the *size* of the uf_tmpl
                -- Used (a) for small *and* cheap unfoldings
                --      (b) for INLINE functions
                -- See Note [INLINE for small functions] in GHC.Core.Unfold
      ug_arity    :: Arity,     -- Number of value arguments expected

      ug_unsat_ok  :: Bool,     -- True <=> ok to inline even if unsaturated
      ug_boring_ok :: Bool      -- True <=> ok to inline even if the context is boring
                -- So True,True means "always"
    }

  | UnfIfGoodArgs {     -- Arose from a normal Id; the info here is the
                        -- result of a simple analysis of the RHS

      ug_args ::  [Int],  -- Discount if the argument is evaluated.
                          -- (i.e., a simplification will definitely
                          -- be possible).  One elt of the list per *value* arg.

      ug_size :: Int,     -- The "size" of the unfolding.

      ug_res :: Int       -- Scrutinee discount: the discount to subtract if the thing is in
    }                     -- a context (case (thing args) of ...),
                          -- (where there are the right number of arguments.)

  | UnfNever        -- The RHS is big, so don't inline it
  deriving (Eq)

{- Note [UnfoldingCache]
~~~~~~~~~~~~~~~~~~~~~~~~
The UnfoldingCache field of an Unfolding holds four (strict) booleans,
all derived from the uf_tmpl field of the unfolding.

* We serialise the UnfoldingCache to and from interface files, for
  reasons described in  Note [Tying the 'CoreUnfolding' knot] in
  GHC.IfaceToCore

* Because it is a strict data type, we must be careful not to
  pattern-match on it until we actually want its values.  E.g
  GHC.Core.Unfold.callSiteInline/tryUnfolding are careful not to force
  it unnecessarily.  Just saves a bit of work.

* When `seq`ing Core to eliminate space leaks, to suffices to `seq` on
  the cache, but not its fields, because it is strict in all fields.

Note [Historical note: unfoldings for wrappers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We used to have a nice clever scheme in interface files for
wrappers. A wrapper's unfolding can be reconstructed from its worker's
id and its strictness. This decreased .hi file size (sometimes
significantly, for modules like GHC.Classes with many high-arity w/w
splits) and had a slight corresponding effect on compile times.

However, when we added the second demand analysis, this scheme lead to
some Core lint errors. The second analysis could change the strictness
signatures, which sometimes resulted in a wrapper's regenerated
unfolding applying the wrapper to too many arguments.

Instead of repairing the clever .hi scheme, we abandoned it in favor
of simplicity. The .hi sizes are usually insignificant (excluding the
+1M for base libraries), and compile time barely increases (~+1% for
nofib). The nicer upshot is that the UnfoldingSource no longer mentions
an Id, so, eg, substitutions need not traverse them.


Note [DFun unfoldings]
~~~~~~~~~~~~~~~~~~~~~~
The Arity in a DFunUnfolding is total number of args (type and value)
that the DFun needs to produce a dictionary.  That's not necessarily
related to the ordinary arity of the dfun Id, esp if the class has
one method, so the dictionary is represented by a newtype.  Example

     class C a where { op :: a -> Int }
     instance C a -> C [a] where op xs = op (head xs)

The instance translates to

     $dfCList :: forall a. C a => C [a]  -- Arity 2!
     $dfCList = /\a.\d. $copList {a} d |> co

     $copList :: forall a. C a => [a] -> Int  -- Arity 2!
     $copList = /\a.\d.\xs. op {a} d (head xs)

Now we might encounter (op (dfCList {ty} d) a1 a2)
and we want the (op (dfList {ty} d)) rule to fire, because $dfCList
has all its arguments, even though its (value) arity is 2.  That's
why we record the number of expected arguments in the DFunUnfolding.

Note that although it's an Arity, it's most convenient for it to give
the *total* number of arguments, both type and value.  See the use
site in exprIsConApp_maybe.
-}

-- Constants for the UnfWhen constructor
needSaturated, unSaturatedOk :: Bool
needSaturated = False
unSaturatedOk = True

boringCxtNotOk, boringCxtOk :: Bool
boringCxtOk    = True
boringCxtNotOk = False

------------------------------------------------
noUnfolding :: Unfolding
-- ^ There is no known 'Unfolding'
evaldUnfolding :: Unfolding
-- ^ This unfolding marks the associated thing as being evaluated

noUnfolding    = NoUnfolding
evaldUnfolding = OtherCon []

-- | There is no known 'Unfolding', because this came from an
-- hi-boot file.
bootUnfolding :: Unfolding
bootUnfolding = BootUnfolding

mkOtherCon :: [AltCon] -> Unfolding
mkOtherCon = OtherCon

-- | Retrieves the template of an unfolding if possible
-- maybeUnfoldingTemplate is used mainly when specialising, and we do
-- want to specialise DFuns, so it's important to return a template
-- for DFunUnfoldings
maybeUnfoldingTemplate :: Unfolding -> Maybe CoreExpr
maybeUnfoldingTemplate (CoreUnfolding { uf_tmpl = expr })
  = Just expr
maybeUnfoldingTemplate (DFunUnfolding { df_bndrs = bndrs, df_con = con, df_args = args })
  = Just (mkLams bndrs (mkApps (Var (dataConWorkId con)) args))
maybeUnfoldingTemplate _
  = Nothing

-- | The constructors that the unfolding could never be:
-- returns @[]@ if no information is available
otherCons :: Unfolding -> [AltCon]
otherCons (OtherCon cons) = cons
otherCons _               = []

-- | Determines if it is certainly the case that the unfolding will
-- yield a value (something in HNF): returns @False@ if unsure
isValueUnfolding :: Unfolding -> Bool
        -- Returns False for OtherCon
isValueUnfolding (CoreUnfolding { uf_cache = cache }) = uf_is_value cache
isValueUnfolding (DFunUnfolding {})                   = True
isValueUnfolding _                                    = False

-- | Determines if it possibly the case that the unfolding will
-- yield a value. Unlike 'isValueUnfolding' it returns @True@
-- for 'OtherCon'
isEvaldUnfolding :: Unfolding -> Bool
        -- Returns True for OtherCon
isEvaldUnfolding (OtherCon _)                         = True
isEvaldUnfolding (DFunUnfolding {})                   = True
isEvaldUnfolding (CoreUnfolding { uf_cache = cache }) = uf_is_value cache
isEvaldUnfolding _                                    = False

-- | @True@ if the unfolding is a constructor application, the application
-- of a CONLIKE function or 'OtherCon'
isConLikeUnfolding :: Unfolding -> Bool
isConLikeUnfolding (CoreUnfolding { uf_cache = cache }) = uf_is_conlike cache
isConLikeUnfolding _                                    = False

-- | Is the thing we will unfold into certainly cheap?
isCheapUnfolding :: Unfolding -> Bool
isCheapUnfolding (CoreUnfolding { uf_cache = cache }) = uf_is_work_free cache
isCheapUnfolding _                                    = False

isExpandableUnfolding :: Unfolding -> Bool
isExpandableUnfolding (CoreUnfolding { uf_cache = cache }) = uf_expandable cache
isExpandableUnfolding _                                    = False

expandUnfolding_maybe :: Unfolding -> Maybe CoreExpr
-- Expand an expandable unfolding; this is used in rule matching
--   See Note [Expanding variables] in GHC.Core.Rules
-- The key point here is that CONLIKE things can be expanded
-- Only mode-aware optimizer paths can unfold optional retained templates.
-- See Note [Retained user unfoldings across modules] in GHC.Iface.Tidy.
expandUnfolding_maybe CoreUnfolding { uf_src = RetainedUserSrc } = Nothing
expandUnfolding_maybe (CoreUnfolding { uf_cache = cache, uf_tmpl = rhs })
  | uf_expandable cache
    = Just rhs
expandUnfolding_maybe _ = Nothing

-- Expand an unfolding, ignoring if it is expandable or not
expandUnfolding_always :: Unfolding -> Maybe CoreExpr
expandUnfolding_always CoreUnfolding { uf_src = RetainedUserSrc } = Nothing
expandUnfolding_always (CoreUnfolding { uf_tmpl = rhs }) = Just rhs
expandUnfolding_always _ = Nothing

isCompulsoryUnfolding :: Unfolding -> Bool
isCompulsoryUnfolding (CoreUnfolding { uf_src = src }) = isCompulsorySource src
isCompulsoryUnfolding _                                = False

isStableUnfolding :: Unfolding -> Bool
-- True of unfoldings that should not be overwritten
-- by a CoreUnfolding for the RHS of a let-binding
isStableUnfolding (CoreUnfolding { uf_src = src }) = isStableSource src
isStableUnfolding (DFunUnfolding {})               = True
isStableUnfolding _                                = False

isStableUserUnfolding :: Unfolding -> Bool
-- True of unfoldings that arise from an INLINE or INLINEABLE pragma
isStableUserUnfolding (CoreUnfolding { uf_src = src }) = isStableUserSource src
isStableUserUnfolding _                                = False

-- | Does the optional template require the retained optimizer?
isRetainedUserUnfolding :: Unfolding -> Bool
isRetainedUserUnfolding CoreUnfolding { uf_src = RetainedUserSrc } = True
isRetainedUserUnfolding _ = False

isStableSystemUnfolding :: Unfolding -> Bool
-- True of unfoldings that arise from an INLINE or INLINEABLE pragma
isStableSystemUnfolding (CoreUnfolding { uf_src = src }) = isStableSystemSource src
isStableSystemUnfolding _                                = False

isInlineUnfolding :: Unfolding -> Bool
-- ^ True of a /stable/ unfolding that is
--   (a) always inlined; that is, with an `UnfWhen` guidance, or
--   (b) a DFunUnfolding which never needs to be inlined
isInlineUnfolding (CoreUnfolding { uf_src = src, uf_guidance = guidance })
  | isStableSource src
  , UnfWhen {} <- guidance
  = True

isInlineUnfolding (DFunUnfolding {})
  = True

-- Default case
isInlineUnfolding _ = False


-- | Only returns False if there is no unfolding information available at all
hasSomeUnfolding :: Unfolding -> Bool
hasSomeUnfolding NoUnfolding   = False
hasSomeUnfolding BootUnfolding = False
hasSomeUnfolding _             = True

isBootUnfolding :: Unfolding -> Bool
isBootUnfolding BootUnfolding = True
isBootUnfolding _             = False

neverUnfoldGuidance :: UnfoldingGuidance -> Bool
neverUnfoldGuidance UnfNever = True
neverUnfoldGuidance _        = False

hasCoreUnfolding :: Unfolding -> Bool
-- An unfolding "has Core" if it contains a Core expression, which
-- may mention free variables. See Note [Fragile unfoldings]
hasCoreUnfolding (CoreUnfolding {}) = True
hasCoreUnfolding (DFunUnfolding {}) = True
hasCoreUnfolding _                  = False
  -- NoUnfolding, BootUnfolding, OtherCon have no Core

canUnfold :: Unfolding -> Bool
canUnfold (CoreUnfolding { uf_guidance = g }) = not (neverUnfoldGuidance g)
canUnfold _                                   = False

isBetterUnfoldingThan :: Unfolding -> Unfolding -> Bool
-- See Note [Better unfolding]
isBetterUnfoldingThan NoUnfolding   _ = False
isBetterUnfoldingThan BootUnfolding _ = False

isBetterUnfoldingThan (CoreUnfolding {uf_cache = uc1}) unf2
  = case unf2 of
      CoreUnfolding {uf_cache = uc2} -> uf_is_value uc1 && not (uf_is_value uc2)
      OtherCon _                     -> uf_is_value uc1
      _                              -> True
         -- Default case: CoreUnfolding better than NoUnfolding etc
         -- Better than DFunUnfolding? I don't care.

isBetterUnfoldingThan (DFunUnfolding {}) unf2
  | DFunUnfolding {} <- unf2 = False
  | otherwise                = True

isBetterUnfoldingThan (OtherCon cs1) unf2
  = case unf2 of
      CoreUnfolding {uf_cache = uc}             -- If unf1 is OtherCon and unf2 is
                       -> not (uf_is_value uc)  -- just a thunk, unf1 is better

      OtherCon cs2     -> not (null cs1) && null cs2  -- A bit crude
      DFunUnfolding {} -> False
      NoUnfolding      -> True
      BootUnfolding    -> True

{- Note [Fragile unfoldings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An unfolding is "fragile" if it mentions free variables (and hence would
need substitution) or might be affected by optimisation.  The non-fragile
ones are

   NoUnfolding, BootUnfolding

   OtherCon {}    If we know this binder (say a lambda binder) will be
                  bound to an evaluated thing, we want to retain that
                  info in simpleOptExpr; see #13077.

We consider even a StableUnfolding as fragile, because it needs substitution.

Note [Better unfolding]
~~~~~~~~~~~~~~~~~~~~~~~
(unf1 `isBetterUnfoldingThan` unf2) is used when we have
    let x = <rhs> in   -- unf2
    let $j y = ...x...
    in case x of
          K a -> ...$j v....

At the /call site/ of $j, `x` has a better unfolding than it does at the
/defnition site/ of $j; so we are keener to inline $j.  See
Note [Inlining join points] in GHC.Core.Opt.Simplify.Inline for discussion.

The notion of "better" is encapsulated here.

Note [Stable unfoldings]
~~~~~~~~~~~~~~~~~~~~~~~~
When you say
      {-# INLINE f #-}
      f x = <rhs>
you intend that calls (f e) are replaced by <rhs>[e/x] So we
should capture (\x.<rhs>) in the Unfolding of 'f', and never meddle
with it.  Meanwhile, we can optimise <rhs> to our heart's content,
leaving the original unfolding intact in Unfolding of 'f'. For example
        all xs = foldr (&&) True xs
        any p = all . map p  {-# INLINE any #-}
We optimise any's RHS fully, but leave the stable unfolding for `any`
saying "all . map p", which deforests well at the call site.

So INLINE pragma gives rise to a stable unfolding, which captures the
original RHS.

Moreover, it's only used when 'f' is applied to the
specified number of arguments; that is, the number of argument on
the LHS of the '=' sign in the original source definition.
For example, (.) is now defined in the libraries like this
   {-# INLINE (.) #-}
   (.) f g = \x -> f (g x)
so that it'll inline when applied to two arguments. If 'x' appeared
on the left, thus
   (.) f g x = f (g x)
it'd only inline when applied to three arguments.  This slightly-experimental
change was requested by Roman, but it seems to make sense.

Note [OccInfo in unfoldings and rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In unfoldings and rules, we guarantee that the template is occ-analysed, so
that the occurrence info on the binders is correct. That way, when the
Simplifier inlines an unfolding, it doesn't need to occ-analyse it first.
(The Simplifier is designed to simplify occ-analysed expressions.)

Given this decision it's vital that we do *always* do it.

* If we don't, we may get more simplifier iterations than necessary,
  because once-occ info isn't there

* More seriously, we may get an infinite loop if there's a Rec without a
  loop breaker marked.

* Or we may get code that mentions variables not in scope: #22761
  e.g. Suppose we have a stable unfolding : \y. let z = p+1 in 3
  Then the pre-simplifier occ-anal will occ-anal the unfolding
  (redundantly perhaps, but we need its free vars); this will not report
  the use of `p`; so p's binding will be discarded, and yet `p` is still
  mentioned.

  Better to occ-anal the unfolding at birth, which will drop the
  z-binding as dead code.  (Remember, it's the occurrence analyser that
  drops dead code.)

* Another example is #8892:
    \x -> letrec { f = ...g...; g* = f } in body
  where g* is (for some strange reason) the loop breaker.  If we don't
  occ-anal it when reading it in, we won't mark g as a loop breaker, and we
  may inline g entirely in body, dropping its binding, and leaving the
  occurrence in f out of scope. This happened in #8892, where the unfolding
  in question was a DFun unfolding.

Wrinkles

(OUR1) For a RULE (as opposed to an unfolding), say,
          RULE "foo" forall x y z. f (x,y,z) = x+y
  we occ-analyse the binder wrt the RHS /only/, not the LHS.  So we'll mark
  x,y as used-once, and z as dead:
          RULE "foo" forall x[Once] y[Once] z[Dead]. f (x,y,z) = x+y

  This is good when we apply the rule: we transform the call thus:
      f (e1, e2, e3)   -->    (\xyz. x+y) e1 e2 e3
  Now we immediately do beta-reduction and drop the z=e3 binding.  Note
  that it's irrelevant (for this purpose) that `z` is used on the LHS!


************************************************************************
*                                                                      *
                  AltCon
*                                                                      *
************************************************************************
-}

-- The Ord is needed for the FiniteMap used in the lookForConstructor
-- in GHC.Core.Opt.Simplify.Env.  If you declared that lookForConstructor
-- *ignores* constructor-applications with LitArg args, then you could get rid
-- of this Ord.

instance Outputable AltCon where
  ppr (DataAlt dc) = ppr dc
  ppr (LitAlt lit) = ppr lit
  ppr DEFAULT      = text "__DEFAULT"

cmpAlt :: Alt a -> Alt a -> Ordering
cmpAlt (Alt con1 _ _) (Alt con2 _ _) = con1 `cmpAltCon` con2

ltAlt :: Alt a -> Alt a -> Bool
ltAlt a1 a2 = (a1 `cmpAlt` a2) == LT

cmpAltCon :: AltCon -> AltCon -> Ordering
-- ^ Compares 'AltCon's within a single list of alternatives
-- DEFAULT comes out smallest, so that sorting by AltCon puts
-- alternatives in the order required: see Note [Case expression invariants]
cmpAltCon DEFAULT      DEFAULT     = EQ
cmpAltCon DEFAULT      _           = LT

cmpAltCon (DataAlt d1) (DataAlt d2) = dataConTag d1 `compare` dataConTag d2
cmpAltCon (DataAlt _)  DEFAULT      = GT
cmpAltCon (LitAlt  l1) (LitAlt  l2) = l1 `compare` l2
cmpAltCon (LitAlt _)   DEFAULT      = GT

cmpAltCon con1 con2 = pprPanic "cmpAltCon" (ppr con1 $$ ppr con2)

data CaseLevity
  = CaseUnlifted
  | CaseLifted
  deriving (Eq)

altCon :: Alt a -> AltCon
altCon (Alt con _ _) = con

-- | Try to determine the levity of a case-expression (unlifted, lifted) from
-- its alternatives
altsLevity :: [Alt a] -> Maybe CaseLevity
altsLevity = alts_levity . fmap altCon
  where
    alts_levity = \case
      []              -> Nothing
      (DEFAULT:xs)    -> alts_levity xs
      (LitAlt {}:_)   -> Just CaseUnlifted
      (DataAlt {}:_)  -> Just CaseLifted

{-
************************************************************************
*                                                                      *
\subsection{Useful synonyms}
*                                                                      *
************************************************************************

Note [CoreProgram]
~~~~~~~~~~~~~~~~~~
The top level bindings of a program, a CoreProgram, are represented as
a list of CoreBind

 * Later bindings in the list can refer to earlier ones, but not vice
   versa.  So this is OK
      NonRec { x = 4 }
      Rec { p = ...q...x...
          ; q = ...p...x }
      Rec { f = ...p..x..f.. }
      NonRec { g = ..f..q...x.. }
   But it would NOT be ok for 'f' to refer to 'g'.

 * The occurrence analyser does strongly-connected component analysis
   on each Rec binding, and splits it into a sequence of smaller
   bindings where possible.  So the program typically starts life as a
   single giant Rec, which is then dependency-analysed into smaller
   chunks.
-}

-- If you edit this type, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
type CoreProgram = [CoreBind]   -- See Note [CoreProgram]

-- | The common case for the type of binders and variables when
-- we are manipulating the Core language within GHC
type CoreBndr = Var
-- | Expressions where binders are 'CoreBndr's
type CoreExpr = Expr CoreBndr
-- | Argument expressions where binders are 'CoreBndr's
type CoreArg  = Arg  CoreBndr
-- | Binding groups where binders are 'CoreBndr's
type CoreBind = Bind CoreBndr
-- | Case alternatives where binders are 'CoreBndr's
type CoreAlt  = Alt  CoreBndr

{-
************************************************************************
*                                                                      *
\subsection{Tagging}
*                                                                      *
************************************************************************
-}

-- | Binders are /tagged/ with a t
data TaggedBndr t = TB CoreBndr t       -- TB for "tagged binder"

type TaggedBind t = Bind (TaggedBndr t)
type TaggedExpr t = Expr (TaggedBndr t)
type TaggedArg  t = Arg  (TaggedBndr t)
type TaggedAlt  t = Alt  (TaggedBndr t)

instance Outputable b => Outputable (TaggedBndr b) where
  ppr (TB b l) = char '<' <> ppr b <> comma <> ppr l <> char '>'

deTagExpr :: TaggedExpr t -> CoreExpr
deTagExpr (Var v)                   = Var v
deTagExpr (Lit l)                   = Lit l
deTagExpr (Type ty)                 = Type ty
deTagExpr (Coercion co)             = Coercion co
deTagExpr (App e1 e2)               = App (deTagExpr e1) (deTagExpr e2)
deTagExpr (Lam (TB b _) e)          = Lam b (deTagExpr e)
deTagExpr (Let bind body)           = Let (deTagBind bind) (deTagExpr body)
deTagExpr (Case e (TB b _) ty alts) = Case (deTagExpr e) b ty (map deTagAlt alts)
deTagExpr (Tick t e)                = Tick t (deTagExpr e)
deTagExpr (Cast e co)               = Cast (deTagExpr e) co
deTagExpr (Pack schema witness e)   = Pack schema witness (deTagExpr e)
deTagExpr (Unpack (TB w _) (TB p _) e body)
                                    = Unpack w p (deTagExpr e) (deTagExpr body)

deTagBind :: TaggedBind t -> CoreBind
deTagBind (NonRec (TB b _) rhs) = NonRec b (deTagExpr rhs)
deTagBind (Rec prs)             = Rec [(b, deTagExpr rhs) | (TB b _, rhs) <- prs]

deTagAlt :: TaggedAlt t -> CoreAlt
deTagAlt (Alt con bndrs rhs) = Alt con [b | TB b _ <- bndrs] (deTagExpr rhs)

{-
************************************************************************
*                                                                      *
\subsection{Core-constructing functions with checking}
*                                                                      *
************************************************************************
-}

-- | Apply a list of argument expressions to a function expression in a nested fashion. Prefer to
-- use 'GHC.Core.Make.mkCoreApps' if possible
mkApps    :: Expr b -> [Arg b]  -> Expr b
-- | Apply a list of type argument expressions to a function expression in a nested fashion
mkTyApps  :: Expr b -> [Type]   -> Expr b
-- | Apply a list of coercion argument expressions to a function expression in a nested fashion
mkCoApps  :: Expr b -> [Coercion] -> Expr b
-- | Apply a list of type or value variables to a function expression in a nested fashion
mkVarApps :: Expr b -> [Var] -> Expr b
-- | Apply a list of argument expressions to a data constructor in a nested fashion. Prefer to
-- use 'GHC.Core.Make.mkCoreConApps' if possible
mkConApp      :: DataCon -> [Arg b] -> Expr b

mkApps    f args = foldl' App                       f args
mkCoApps  f args = foldl' (\ e a -> App e (Coercion a)) f args
mkVarApps f vars = foldl' (\ e a -> App e (varToCoreExpr a)) f vars
mkConApp con args = mkApps (Var (dataConWorkId con)) args

mkTyApps  f args = foldl' (\ e a -> App e (mkTyArg a)) f args

mkConApp2 :: DataCon -> [Type] -> [Var] -> Expr b
mkConApp2 con tys arg_ids = Var (dataConWorkId con)
                            `mkApps` map Type tys
                            `mkApps` map varToCoreExpr arg_ids

mkTyArg :: Type -> Expr b
mkTyArg ty
  | Just co <- isCoercionTy_maybe ty = Coercion co
  | otherwise                        = Type ty

-- | Create a machine integer literal expression of type @Int#@ from an @Integer@.
-- If you want an expression of type @Int@ use 'GHC.Core.Make.mkIntExpr'
mkIntLit :: Platform -> Integer -> Expr b
mkIntLit platform n = Lit (mkLitInt platform n)

-- | Create a machine integer literal expression of type @Int#@ from an
-- @Integer@, wrapping if necessary.
-- If you want an expression of type @Int@ use 'GHC.Core.Make.mkIntExpr'
mkIntLitWrap :: Platform -> Integer -> Expr b
mkIntLitWrap platform n = Lit (mkLitIntWrap platform n)

-- | Create a machine word literal expression of type  @Word#@ from an @Integer@.
-- If you want an expression of type @Word@ use 'GHC.Core.Make.mkWordExpr'
mkWordLit :: Platform -> Integer -> Expr b
mkWordLit platform w = Lit (mkLitWord platform w)

-- | Create a machine word literal expression of type  @Word#@ from an
-- @Integer@, wrapping if necessary.
-- If you want an expression of type @Word@ use 'GHC.Core.Make.mkWordExpr'
mkWordLitWrap :: Platform -> Integer -> Expr b
mkWordLitWrap platform w = Lit (mkLitWordWrap platform w)

mkWord8Lit :: Integer -> Expr b
mkWord8Lit    w = Lit (mkLitWord8 w)

mkWord32LitWord32 :: Word32 -> Expr b
mkWord32LitWord32 w = Lit (mkLitWord32 (toInteger w))

mkWord64LitWord64 :: Word64 -> Expr b
mkWord64LitWord64 w = Lit (mkLitWord64 (toInteger w))

mkInt64LitInt64 :: Int64 -> Expr b
mkInt64LitInt64 w = Lit (mkLitInt64 (toInteger w))

-- | Create a machine character literal expression of type @Char#@.
-- If you want an expression of type @Char@ use 'GHC.Core.Make.mkCharExpr'
mkCharLit :: Char -> Expr b
-- | Create a machine string literal expression of type @Addr#@.
-- If you want an expression of type @String@ use 'GHC.Core.Make.mkStringExpr'
mkStringLit :: String -> Expr b

mkCharLit   c = Lit (mkLitChar c)
mkStringLit s = Lit (mkLitString s)

-- | Create a machine single precision literal expression of type @Float#@ from a @Rational@.
-- If you want an expression of type @Float@ use 'GHC.Core.Make.mkFloatExpr'
mkFloatLit :: Rational -> Expr b
mkFloatLit f = Lit (mkLitFloat f)

-- | Create a machine double precision literal expression of type @Double#@ from a @Rational@.
-- If you want an expression of type @Double@ use 'GHC.Core.Make.mkDoubleExpr'
mkDoubleLit :: Rational -> Expr b
mkDoubleLit d = Lit (mkLitDouble d)

-- | Bind all supplied binding groups over an expression in a nested let expression. Assumes
-- that the rhs satisfies the let-can-float invariant.  Prefer to use
-- 'GHC.Core.Make.mkCoreLets' if possible, which does guarantee the invariant
mkLets        :: [Bind b] -> Expr b -> Expr b
-- | Bind all supplied binders over an expression in a nested lambda expression. Prefer to
-- use 'GHC.Core.Make.mkCoreLams' if possible
mkLams        :: [b] -> Expr b -> Expr b

mkLams binders body = foldr Lam body binders
mkLets binds body   = foldr mkLet body binds

mkLet :: Bind b -> Expr b -> Expr b
-- The desugarer sometimes generates an empty Rec group
-- which Lint rejects, so we kill it off right away
mkLet (Rec []) body = body
mkLet bind     body = Let bind body

-- | @mkLetNonRec bndr rhs body@ wraps @body@ in a @let@ binding @bndr@.
mkLetNonRec :: b -> Expr b -> Expr b -> Expr b
mkLetNonRec b rhs body = Let (NonRec b rhs) body

-- | @mkLetRec binds body@ wraps @body@ in a @let rec@ with the given set of
-- @binds@ if binds is non-empty.
mkLetRec :: [(b, Expr b)] -> Expr b -> Expr b
mkLetRec [] body = body
mkLetRec bs body = Let (Rec bs) body

-- | Create a binding group where a type variable is bound to a type.
-- Per Note [Core type and coercion invariant],
-- this can only be used to bind something in a non-recursive @let@ expression
mkTyBind :: TyVar -> Type -> CoreBind
mkTyBind tv ty      = NonRec tv (Type ty)

-- | Create a binding group where a type variable is bound to a type.
-- Per Note [Core type and coercion invariant],
-- this can only be used to bind something in a non-recursive @let@ expression
mkCoBind :: CoVar -> Coercion -> CoreBind
mkCoBind cv co      = NonRec cv (Coercion co)

-- | Convert a supported expression to its checked native index normal form.
-- See Note [Checked native index beta exposure].
exprToNativeIndex :: CoreExpr -> Maybe Type
exprToNativeIndex expr = snd <$> normaliseNativeIndexExpr expr

-- | Check whether a tick preserves value denotation and binds no Core
-- variables, so retained index recovery can look through it.
-- See Note [Source calls in retained arguments].
isTransparentNativeTick :: CoreTickish -> Bool
isTransparentNativeTick HpcTick{}    = True
isTransparentNativeTick ProfNote{}   = True
isTransparentNativeTick SourceNote{} = True
isTransparentNativeTick Breakpoint{} = False

stripTransparentNativeTicks :: CoreExpr -> CoreExpr
stripTransparentNativeTicks (Tick tick body)
  | isTransparentNativeTick tick = stripTransparentNativeTicks body
stripTransparentNativeTicks expr = expr

hasTransparentNativeTick :: CoreExpr -> Bool
hasTransparentNativeTick (Tick tick body) =
  isTransparentNativeTick tick || hasTransparentNativeTick body
hasTransparentNativeTick (Cast body _) = hasTransparentNativeTick body
hasTransparentNativeTick (App fun arg) =
  hasTransparentNativeTick fun || hasTransparentNativeTick arg
hasTransparentNativeTick _ = False

-- | Compute the index of a saturated certified call at the expression root.
-- See Note [Source calls in retained arguments].
nativeSourceCallIndex :: CoreExpr -> Maybe Type
nativeSourceCallIndex expr
  | (Var fun, _ : _, _) <- collectArgsTicks isTransparentNativeTick (strip_casts_and_ticks expr)
  , Just _ <- sourceTableId_maybe fun
  = snd <$> computedIndexExpr expr
  | otherwise = Nothing
  where
    strip_casts_and_ticks (Cast body _) = strip_casts_and_ticks body
    strip_casts_and_ticks (Tick tick body)
      | isTransparentNativeTick tick = strip_casts_and_ticks body
    strip_casts_and_ticks body = body

-- | Compute a checked source call, retained constructor tree, or lexical call index.
-- See Note [Source calls in retained arguments].
nativeComputedIndex :: CoreExpr -> Maybe Type
nativeComputedIndex expr
  | hasComputedIndexSyntax expr = snd <$> computedIndexExpr expr
  | hasTransparentNativeTick expr
  , Just (_, index) <- computedIndexExpr expr = Just index
  | otherwise = lexicalCallCaseIndex expr

hasComputedIndexSyntax :: CoreExpr -> Bool
hasComputedIndexSyntax (Tick tick body)
  | isTransparentNativeTick tick = hasComputedIndexSyntax body
hasComputedIndexSyntax (Cast body _) = hasComputedIndexSyntax body
hasComputedIndexSyntax (App (Lam v (Cast (Var v') _)) arg)
  | v == v' = hasComputedIndexSyntax arg
hasComputedIndexSyntax expr = case collectArgsTicks isTransparentNativeTick expr of
  (Var fun, args@(_ : _), _) ->
    isJust (sourceTableId_maybe fun)
    || isJust (uninterpTableId_maybe fun)
    || any hasComputedIndexSyntax args
  _ -> False

lexicalCallCaseIndex :: CoreExpr -> Maybe Type
lexicalCallCaseIndex expr
  | App hd _ <- stripTransparentNativeTicks expr
  , Var _ <- stripTransparentNativeTicks hd
  , Just index <- exprToNativeCaseIndex expr
  , Just{} <- nativeCallSpine_maybe index
  = Just index
  | otherwise = Nothing

-- | Recover the index of an operand whose tree can stay intact until STG erasure.
-- See Note [Naming computed retained arguments at erasure] in GHC.CoreToStg.Prep.
nativeDeferredArgIndex :: CoreExpr -> Maybe Type
nativeDeferredArgIndex e
  | hasComputedIndexSyntax e
  = case computedIndexExpr e of
      Just (_, index) -> Just index
      Nothing         -> deferred_fallback
  | hasTransparentNativeTick e
  , Just (_, index) <- computedIndexExpr e
  = Just index
  | containsIndexedOperand (\con -> isJust (nativeIndexedOperandSignature_maybe con)
                                 || isNativeDataFamilyCon con) e
  , Just (_, index) <- computedIndexExpr e
  = Just index
  | Just index <- lexicalCallCaseIndex e = Just index
  | otherwise = deferred_fallback
  where
    deferred_fallback
      | (_, args, _) <- collectArgsTicks isTransparentNativeTick e
      , any isValArg args
      , Just index <- nativeSourceFunctionArgIndex e = Just index
      | Just index <- nativeClassSelectorIndex e = Just index
      | hasTransparentNativeTick e
      , Just index <- nativeIndexFunctionArgIndex e = Just index
      | otherwise = Nothing

-- | Reuse structural constructor checks with checked nominal casts, without beta conversion.
computedIndexExpr :: CoreExpr -> Maybe (CoreExpr, Type)
computedIndexExpr = nativeIndexExprWith False extra
  where
    extra (Tick tick body)
      | isTransparentNativeTick tick = do
      (body', index) <- computedIndexExpr body
      return (Tick tick body', index)
    extra (Cast body co)
      | isReflCo co
      , let ty = coercionLKind co
      , isNothing (nativeIndexFunctionTypeTys_maybe ty)
      = do { (body', index) <- computedIndexExpr body
           ; guard (sameNativeIndexDomain ty (typeKind index))
           ; return (Cast body' co, index) }
      | Just (mb_prefix, delta) <- splitTrailingNominalCastCo co
      , Just (source, _) <- nativeIndexCastDomains delta
      = do { let inner = maybe body (Cast body) mb_prefix
           ; (body', index) <- computedIndexExpr inner
           ; guard (sameNativeIndexDomain source (typeKind index))
           ; return (Cast body' (SubCo delta), mkCastTy index delta) }
    -- Strip transparent source-note or profiling ticks from the application
    -- spine so polymorphic constructor heads and certified calls recover their
    -- index under -g and -fprof-auto.
    extra expr
      | (fun, args@(_ : _), ticks@(_ : _)) <- collectArgsTicks isTransparentNativeTick expr
      = do { (expr', index) <- computedIndexExpr (mkApps fun args)
           ; return (foldr Tick expr' ticks, index) }
    extra expr
      | (Var fun, args@(_:_)) <- collectArgs expr
      , Just family <- sourceTableId_maybe fun <|> uninterpTableId_maybe fun
      , let (type_args, values) = span isTypeArg args
      , Just (tys, body, family_subst, binders) <- sourceIndexHead fun family type_args
      , values `equalLength` binders
      = do { (result, final_subst, rev_indices) <- go_args body family_subst binders values []
           ; if result `sameNativeIndexDomain` TyCoSubst.substTy final_subst (tyConResKind family)
             then Just (expr, mkTyConApp family (tys ++ reverse rev_indices))
             else Nothing }
      | otherwise = Nothing

    go_args body fam_subst [] [] acc = Just (body, fam_subst, acc)
    go_args body fam_subst (binder : binders) (val : vals) acc
      | Just (af, _, mult, domain, rest) <- splitFunTy_maybe body
      , isVisibleFunArg af = do
          idx <- operand (Scaled mult domain) val
          guard (has_domain fam_subst (Scaled mult domain) binder idx)
          go_args rest (TyCoSubst.extendTvSubst fam_subst binder idx) binders vals (idx : acc)
      | DepFunTy _ dep_bndr rest <- coreFullView body = do
          let domain = varType dep_bndr
              mult   = idMult dep_bndr
          idx <- operand (Scaled mult domain) val
          guard (has_domain fam_subst (Scaled mult domain) binder idx)
          let rest' = replaceTermVarInType dep_bndr idx rest
          go_args rest' (TyCoSubst.extendTvSubst fam_subst binder idx) binders vals (idx : acc)
    go_args _ _ _ _ _ = Nothing

    operand (Scaled _ domain) value
      | Just _ <- nativeIndexFunctionTypeTys_maybe domain
      , Just index <- nativeIndexFunctionArgIndex value
      = Just index
      | otherwise = snd <$> computedIndexExpr value

    has_domain subst (Scaled mult domain) binder index =
      isManyTy mult && sameNativeIndexDomain domain (TyCoSubst.substTy subst (tyVarKind binder))
                    && sameNativeIndexDomain domain (typeKind index)

-- | Match the erased arguments to both the term and its checked family.
-- See Note [Source calls in retained arguments].
sourceIndexHead :: Id -> TyCon -> [CoreExpr]
                -> Maybe ([Type], Type, TyCoSubst.Subst, [TyVar])
sourceIndexHead fun family term_args = do
  -- See Note [Record selector multiplicity in source types] in GHC.Types.Id.
  let (fun_ty, mb_mult) = recordSelectorTypeAtMany fun
  args <- case mb_mult of
    Nothing -> pure term_args
    Just _ -> do
      (params, Type mult) <- unsnoc term_args
      guard (isManyTy mult)
      pure params
  let (erased, body) = splitForAllInvisTyBinders fun_ty
      tvs = map (binderVar . snd) erased
      (family_tvs, binders) = splitAt (length tvs) (tyConTyVars family)
  guard (args `equalLength` tvs && family_tvs `equalLength` tvs)
  tys <- traverse type_arg args
  let subst = TyCoSubst.zipTvSubst tvs tys
      family_subst = TyCoSubst.zipTvSubst family_tvs tys
  guard (and (zipWith (has_kind subst) tvs tys) &&
         and (zipWith (has_kind family_subst) family_tvs tys))
  return (tys, TyCoSubst.substTy subst body, family_subst, binders)
  where
    type_arg (Type ty) = Just ty
    type_arg _ = Nothing

    has_kind subst binder ty =
      TyCoSubst.substTy subst (tyVarKind binder) `eqType` typeKind ty

-- | Interpret a checked argument at a retained application.
retainedArgIndex :: CoreExpr -> Maybe Type
retainedArgIndex expr = case exprToNativeIndex expr of
  Just index -> Just index
  Nothing -> case nativeComputedIndex expr of
    Just index -> Just index
    Nothing -> nativeClassSelectorIndex expr

-- | Get the class binders, method binders, predicate, and value arrows.
-- See Note [Curried scoped class applications] in GHC.Core.TyCo.Rep.
nativeClassSelectorBinders :: Id -> Maybe ([TyVarBinder], [TyVarBinder], Type, Type)
nativeClassSelectorBinders selector = do
  let (class_foralls, body) = splitForAllForAllTyBinders (varType selector)
  (FTF_C_T, _, dict_mult, predicate, method) <- splitFunTy_maybe body
  (dict_class, params) <- getClassPredTys_maybe predicate
  let (method_foralls, value_arrows) = splitForAllForAllTyBinders method
      class_bndrs = map snd class_foralls
      method_bndrs = map snd method_foralls
  guard (isGlobalId selector
         && isManyTy dict_mult
         && not (null class_bndrs)
         && equalLength class_bndrs params
         && all (isTyVar . binderVar) (class_bndrs ++ method_bndrs)
         && eqTypes params (classOpPredicateArgs dict_class selector (mkTyVarTys (map binderVar class_bndrs)))
         && any (\m -> m == selector && varType m `eqType` varType selector) (classMethods dict_class))
  return (class_bndrs, method_bndrs, predicate, value_arrows)

-- | Get the instantiated predicate, first domain, and result of a class selector.
nativeClassSelectorTys :: Id -> [Type] -> Maybe (Type, Type, Type)
nativeClassSelectorTys selector insts = do
  (class_bndrs, method_bndrs, predicate, method) <- nativeClassSelectorBinders selector
  let tvs = map binderVar (class_bndrs ++ method_bndrs)
  guard (equalLength tvs insts)
  let subst = TyCoSubst.zipTvSubst tvs insts
  guard (and (zipWith (\tv ty -> TyCoSubst.substTy subst (tyVarKind tv) `eqType` typeKind ty) tvs insts))
  (FTF_T_T, ma, mult, domain, result) <- splitFunTy_maybe method
  guard (isManyTy mult && ma `eqType` unmatchableDataConTy)
  return (TyCoSubst.substTy subst predicate, TyCoSubst.substTy subst domain, TyCoSubst.substTy subst result)

-- | Recover an opaque application to an explicit local Given (or unique
-- superclass projection from a local Given).
-- See Note [Superclass projection for scoped class selectors].
nativeClassSelectorIndex :: CoreExpr -> Maybe Type
nativeClassSelectorIndex expr
  | (Var selector, all_args, _) <- collectArgsTicks isTransparentNativeTick expr
  , (class_args@(_ : _), dict_arg : method_call) <- span isTypeArg all_args
  , (method_args, arg_expr : rest) <- span isTypeArg method_call
  , Just (class_bndrs, _, _, _) <- nativeClassSelectorBinders selector
  , equalLength class_args class_bndrs
  , Just insts <- traverse (\case { Type ty -> Just ty; _ -> Nothing }) (class_args ++ method_args)
  , Just (predicate, domain, result) <- nativeClassSelectorTys selector insts
  , Just arg_idx <- retainedArgIndex arg_expr
  , typeKind arg_idx `eqType` domain
  , Just dict <- selector_dict predicate dict_arg
  = foldM apply (ClassAppTy selector insts (TermVarTy dict) arg_idx result) rest
  | otherwise = Nothing
  where
    -- See Note [Curried scoped class applications] in GHC.Core.TyCo.Rep.
    apply fun arg = do
      index <- retainedArgIndex arg
      (domain, _) <- nativeTypeCallStep_maybe (typeKind fun) index
      guard (typeKind index `eqType` domain)
      return (mkAppTy fun index)

    selector_dict predicate (Var dict)
      | isNativeClassDictionaryId dict
      = case projectUniqueClassDict predicate [dict] of
          ScopedDirectDict d       -> Just d
          ScopedSuperclassDict d _ -> Just d
          _                        -> Nothing
    selector_dict predicate dict_expr
      | Just dict <- dict_root_maybe dict_expr
      , isNativeClassDictionaryId dict
      , ScopedSuperclassDict d sc_expr <- projectUniqueClassDict predicate [dict]
      , d == dict
      , same_sc_expr dict_expr sc_expr
      = Just dict
    selector_dict _ _ = Nothing

    dict_root_maybe (Tick tick e)
      | isTransparentNativeTick tick = dict_root_maybe e
    dict_root_maybe (Var d) = Just d
    dict_root_maybe e
      | (Var sc_sel, args, _) <- collectArgsTicks isTransparentNativeTick e
      , isGlobalId sc_sel
      , (_, [inner]) <- span isTypeArg args
      = dict_root_maybe inner
      | otherwise = Nothing

    same_sc_expr (Tick t e1) e2
      | isTransparentNativeTick t        = same_sc_expr e1 e2
    same_sc_expr e1 (Tick t e2)
      | isTransparentNativeTick t        = same_sc_expr e1 e2
    same_sc_expr (Var d1) (Var d2)       = d1 == d2
    same_sc_expr (Type t1) (Type t2)     = t1 `eqType` t2
    same_sc_expr (App f1 a1) (App f2 a2) = same_sc_expr f1 f2 && same_sc_expr a1 a2
    same_sc_expr _ _                     = False

-- | Result of resolving a scoped class predicate from lexical Givens.
-- See Note [Superclass projection for scoped class selectors].
data ScopedDictResolution
  = ScopedDirectDict Id
  | ScopedSuperclassDict Id CoreExpr
  | ScopedNoDict
  | ScopedAmbiguousDict

-- | Resolve a target class predicate from lexical Givens, preferring a unique
-- direct dictionary and falling back to a unique superclass projection path.
-- See Note [Superclass projection for scoped class selectors].
projectUniqueClassDict :: Type -> [Id] -> ScopedDictResolution
projectUniqueClassDict target_pred givens
  = case direct of
      [dict]    -> ScopedDirectDict dict
      _ : _ : _ -> ScopedAmbiguousDict
      []        -> case sc_paths of
        [(dict, sc_expr)] -> ScopedSuperclassDict dict sc_expr
        _ : _ : _         -> ScopedAmbiguousDict
        []                -> ScopedNoDict
  where
    eligible = filter isNativeClassDictionaryId givens
    direct   = filter (\d -> varType d `eqType` target_pred) eligible
    sc_paths =
      [ (d, sc_expr)
      | d <- eligible
      , sc_expr <- super_paths [varType d] (Var d) (varType d) ]

    super_paths :: [Type] -> CoreExpr -> Type -> [CoreExpr]
    super_paths visited dict_expr pred_ty
      | Just (cls, tys) <- getClassPredTys_maybe pred_ty
      , let sc_preds = map (TyCoSubst.substTyWith (classTyVars cls) tys) (classSCTheta cls)
      = concat
          [ let sc_expr = mkApps (Var sc_sel) (map Type tys ++ [dict_expr])
                here    = [sc_expr | sc_pred `eqType` target_pred]
                deeper  = super_paths (sc_pred : visited) sc_expr sc_pred
            in here ++ deeper
          | (sc_pred, sc_sel) <- zip sc_preds (classSCSelIds cls)
          , isJust (getClassPredTys_maybe sc_pred)
          , not (any (eqType sc_pred) visited) ]
      | otherwise = []

-- | All class-argument lists for @target_cls@ reachable from @givens@ directly
-- or via transitive superclass projection.
reachableClassPredArgs :: Class -> [Id] -> [[Type]]
reachableClassPredArgs target_cls givens
  = [ tys
    | d <- filter isNativeClassDictionaryId givens
    , pred_ty <- varType d : super_preds [varType d] (varType d)
    , Just (cls, tys) <- [getClassPredTys_maybe pred_ty]
    , cls == target_cls ]
  where
    super_preds visited pred_ty
      | Just (cls, tys) <- getClassPredTys_maybe pred_ty
      , let sc_preds = map (TyCoSubst.substTyWith (classTyVars cls) tys) (classSCTheta cls)
      = concat
          [ sc_pred : super_preds (sc_pred : visited) sc_pred
          | sc_pred <- sc_preds
          , isJust (getClassPredTys_maybe sc_pred)
          , not (any (eqType sc_pred) visited) ]
      | otherwise = []

{- Note [Superclass projection for scoped class selectors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A scoped class selector index (for example `Tagged (choose x)` or `tagBool (choose x)`)
needs one deterministic dictionary witness for the class predicate `Choose a`.

1. A unique direct lexical Given `d :: Choose a` takes precedence (`ScopedDirectDict`).
   Multiple direct Givens of `Choose a` report `ScopedAmbiguousDict`.
2. When no direct Given has type `Choose a`, `projectUniqueClassDict` traverses
   immediate and transitive class superclasses (`classSCTheta` and `classSCSelIds`)
   of all eligible lexical Givens (for example `d_sub :: SubChoose a` where
   `class Choose a => SubChoose a`). If one superclass selector chain produces
   `Choose a`, `ScopedSuperclassDict` returns both `d_sub` and the projected Core
   dictionary expression; multiple paths report `ScopedAmbiguousDict`.
3. `GHC.Tc.Gen.HsType.tc_app_ty`, `GHC.Core.nativeClassSelectorIndex`, and
   `GHC.Core.Lint.checkScopedSelectorShape` store the lexical dictionary variable
   `d_sub` in `ClassAppTy` while `scopedSelectorExpr` and `tcScopedClassOperand`
   apply the projected superclass dictionary expression in Core terms.
4. Callers in `GHC.Tc.Gen.App` that instantiate `DepDictTy` via a superclass bind a
   local `NOINLINE` dictionary `EvVar` so the Core argument to `DepDictTy` remains a
   dictionary variable `Id` across `SimpleOpt`, `Simplifier`, and Core Lint.
-}

{- Note [Source calls in retained arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In build (plus n m), the index of the argument is T:plus n m. Use the
closed family recorded by the checked term Id. Check its arity and kinds
against the actual call before substituting it into the result. Two
functions of the same type can select different families. The compiler
does not need to reduce either equation or read the function's unfolding.

A certified function can have leading erased parameters. For sourceLength
@a xs, split the Type arguments from the runtime arguments. Check their kinds
against both the function's binders and the family's binders. Instantiate the
function domains and the family domains with these same arguments before
checking xs. Keep a in the family application, T:sourceLength a xs. Dropping
it loses the element type and can identify calls at different domains.
The original Core expression keeps the same erased arguments for lowering.

An operand is a local variable, a saturated certified source call, or a
saturated ordinary constructor whose fields are themselves operands. Check
every call's actual Id, arity and domains. Keep beta conversion disabled in
this recursive grammar. A checked nominal domain cast can wrap an operand or
the call result; recover its nominal proof with nativeIndexCastCo_maybe and
build the casted index with mkCastTy. See Note [Nominal native index casts].
The root can be a constructor over a call. Coverage ticks can also wrap a
checked operand. They do not change its index. Keep their runtime placement.
Require a source call or coverage tick so the structural normalizer keeps its
own policy and precedence. CorePrep substitutes variables and casts in the
checked tree without evaluating or duplicating a field.

For proof (f x), the function f can be lexical. The case index reader can
identify the same call without inspecting the function. Require a unary
application at the root and a native call index. Keep the application as a
deferred operand. The proof can ignore its argument, so lowering must keep
the call lazy.

The original Core application supplies the runtime head. A family
application on its own is insufficient to reconstruct that Id. Keep
the expression when composing substitutions. Keep the structural
normalizer separate: beta substitution of a nontrivial call could
duplicate a shared thunk, and a strict alias case could evaluate it.
Core-to-STG can name this lifted argument after erasing its index.
-}

-- | Recognize a checked local function head without inspecting its unfolding.
-- See Note [Opaque native call indices] in GHC.Core.TyCo.Rep.
-- | Recognize an exact Core variable occurrence without looking through wrappers.
termVar_maybe :: CoreExpr -> Maybe Id
termVar_maybe (Var v) = Just v
termVar_maybe _ = Nothing

nativeIndexFunctionVar_maybe :: CoreExpr -> Maybe Id
nativeIndexFunctionVar_maybe (Var f)
  | isLocalId f, isNativeIndexFunctionId f = Just f
nativeIndexFunctionVar_maybe _ = Nothing

-- | Reify a lexical callback and its checked nominal casts.
-- See Note [Function-valued retained binders] in GHC.Core.Type.
nativeLocalFunctionArgIndex :: CoreExpr -> Maybe Type
nativeLocalFunctionArgIndex = nativeFunctionArgIndex $ \arg -> do
  fun <- nativeIndexFunctionVar_maybe arg
  -- The optimizer cannot substitute a checked source family for a call
  -- head in existing strict case evidence. See Note [Named retained
  -- callbacks] in GHC.Tc.Gen.App.
  guard (isNothing (nativeSourceFunctionArgIndex arg))
  pure fun

nativeFunctionArgIndex :: (CoreExpr -> Maybe Id) -> CoreExpr -> Maybe Type
nativeFunctionArgIndex read_var (Tick tick body)
  | isTransparentNativeTick tick = nativeFunctionArgIndex read_var body
nativeFunctionArgIndex read_var (Cast body co) = do
  delta <- nativeIndexCastCo_maybe co
  let source = coercionLKind delta
      target = coercionRKind delta
  guard (not (source `eqType` target))
  _ <- nativeIndexFunctionTypeTys_maybe target
  index <- nativeFunctionArgIndex read_var body
  guard (typeKind index `eqType` source)
  return (mkCastTy index delta)
nativeFunctionArgIndex read_var arg = TermVarTy <$> read_var arg

-- | Reify the argument of a checked retained function application.
-- See Note [Named retained callbacks] in GHC.Tc.Gen.App.
nativeIndexFunctionArgIndex :: CoreExpr -> Maybe Type
nativeIndexFunctionArgIndex (Tick tick body)
  | isTransparentNativeTick tick = nativeIndexFunctionArgIndex body
nativeIndexFunctionArgIndex (Cast body co) = do
  delta <- nativeIndexCastCo_maybe co
  let source = coercionLKind delta
      target = coercionRKind delta
  guard (not (source `eqType` target))
  _ <- nativeIndexFunctionTypeTys_maybe target
  index <- nativeIndexFunctionArgIndex body
  guard (typeKind index `eqType` source)
  return (mkCastTy index delta)
nativeIndexFunctionArgIndex arg
  | Just index <- nativeSourceFunctionArgIndex arg = Just index
  | Just fun <- nativeIndexFunctionVar_maybe arg = Just (TermVarTy fun)
  | Var fun <- arg
  , isNativeNamedOpaqueFunctionId fun
  = Just (TermVarTy fun)
  | otherwise = Nothing

-- | Reify a checked source function at its remaining ordinary arrow type.
-- See Note [Named retained callbacks] in GHC.Tc.Gen.App.
nativeSourceFunctionArgIndex :: CoreExpr -> Maybe Type
nativeSourceFunctionArgIndex arg
  -- The defining module still represents a checked source owner as a
  -- LocalId here. Use the same index before and after interface loading.
  | (Var fun, args, _) <- collectArgsTicks isTransparentNativeTick arg
  , isExternalName (idName fun)
  , Just family <- sourceTableId_maybe fun
  , let (type_args, values) = span isTypeArg args
  , Just (tys, body, family_subst, binders) <- sourceIndexHead fun family type_args
  , let (used, remaining) = splitAt (length values) binders
  , not (null remaining)
  , Just (indices, arrow) <- foldM (apply family_subst) ([], body) (zip used values)
  , Just _ <- nativeIndexFunctionTypeTys_maybe arrow
  , let index = mkTyConApp family (tys ++ reverse indices)
  , typeKind index `eqType` arrow
  = Just index
  | otherwise = Nothing
  where
    apply subst (indices, ty) (binder, value) = do
      (FTF_T_T, _, mult, domain, result) <- splitFunTy_maybe ty
      index <- case nativeIndexFunctionTypeTys_maybe domain of
        Just _  -> nativeIndexFunctionArgIndex value
        Nothing -> retainedArgIndex value
      guard (isManyTy mult && typeKind index `eqType` domain
             && domain `eqType` TyCoSubst.substTy subst (tyVarKind binder))
      pure (index : indices, result)

-- | Recover an index for an existing strict case, including an opaque call.
-- Admission as a retained argument is checked by nativeComputedIndex.
-- See Note [Opaque native call indices] in GHC.Core.TyCo.Rep.
exprToNativeCaseIndex :: CoreExpr -> Maybe Type
exprToNativeCaseIndex expr
  -- A call of a function with a source table has the index of its checked
  -- family, as in a retained argument. See Note [Source opaque call
  -- refinement] in GHC.Tc.Gen.Match.
  | Just index <- nativeSourceCallIndex expr = Just index
  | otherwise
  = exprToNativeCaseIndexWith (nativeFunctionArgIndex nativeIndexFunctionVar_maybe) expr

-- | Recover the right endpoint of a prepared native alias. See Note [Named
-- heads in prepared native cases].
exprToPreparedNativeCaseIndex :: Maybe Type -> CoreExpr -> Maybe Type
exprToPreparedNativeCaseIndex expected expr
  | Just rhs <- expected
  , (Var fun, _, _) <- collectArgsTicks isTransparentNativeTick (strip_casts_and_ticks expr)
  , isNativeNamedOpaqueFunctionId fun || isJust (sourceTableId_maybe fun)
  , Just index <- nativeSourceCallIndex expr
  , index `eqType` rhs
  = Just index
  | otherwise = exprToNativeCaseIndexWith (nativeFunctionArgIndex read_var) expr
  where
    read_var (Var f) | isNativeIndexFunctionId f = Just f
    read_var _ = Nothing
    strip_casts_and_ticks (Cast body _) = strip_casts_and_ticks body
    strip_casts_and_ticks (Tick tick body)
      | isTransparentNativeTick tick = strip_casts_and_ticks body
    strip_casts_and_ticks body = body

{- Note [Named heads in prepared native cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A strict case can carry nominal evidence for a call to a lexical callback.
CorePrep can replace a local top-level Id with its global Id. The prepared
alias can refer to the exact named call. For a certified source function,
substitution can instead give that alias the checked family application.
Reconstruct the family application from the actual Id and operands before
accepting it as the right endpoint. Lint still checks the entire nominal
equality. Other uses of the strict-case reader keep their lexical policy.
-}

exprToNativeCaseIndexWith :: (CoreExpr -> Maybe Type) -> CoreExpr -> Maybe Type
exprToNativeCaseIndexWith read_head (Tick tick body)
  | isTransparentNativeTick tick
  = exprToNativeCaseIndexWith read_head body
exprToNativeCaseIndexWith read_head expr@App{}
  | Just call <- read_call expr
  , Just{} <- nativeCallSpine_maybe call
  = Just call
  where
    -- See Note [Cases on a cast callback result] in GHC.Tc.Gen.Expr.
    read_call (Tick tick body)
      | isTransparentNativeTick tick = read_call body
    read_call (App prefix arg) = do
      fun <- read_call prefix
      (domain, _) <- nativeIndexFunctionTypeTys_maybe (typeKind fun)
      index <- case exprToNativeIndex arg of
        Just idx -> Just idx
        Nothing  -> snd <$> computedIndexExpr arg
      mkAppTy fun index <$ guard (typeKind index `eqType` domain)
    read_call (Cast prefix@App{} co) = do
      fun <- read_call prefix
      guard (coercionRole co == Representational)
      delta <- setNominalRole_maybe Representational co
      guard (coercionRole delta == Nominal && typeKind fun `eqType` coercionLKind delta)
      mkCastTy fun delta <$ nativeIndexFunctionTypeTys_maybe (coercionRKind delta)
    read_call head_expr = read_head head_expr
exprToNativeCaseIndexWith _ (Var v)
  | isNativeOpaqueIndexVar v
  = Just (TermVarTy v)
exprToNativeCaseIndexWith read_head (Cast inner fam_co)
  | coercionRole fam_co == Representational
  , Just (fam_ax, rep_args) <- unbranched_axiom fam_co
  , Just (rep, _) <- splitTyConApp_maybe (coercionRKind fam_co)
  , isDataFamInstTyCon rep && isBoxedDataTyCon rep && not (isTypeDataTyCon rep)
  , Just fam_ax == tyConDataFamCoercion_maybe rep
  , let expected_co = mkUnbranchedAxInstCo Representational fam_ax rep_args []
  , coercionLKind fam_co `eqType` coercionLKind expected_co
  , coercionRKind fam_co `eqType` coercionRKind expected_co
  , Just index <- exprToNativeCaseIndexWith read_head inner
  , typeKind index `eqType` coercionLKind fam_co
  = Just index
exprToNativeCaseIndexWith read_head expr
  | Just (con, tys, _, field) <- splitNativeNewtypeConApp expr
  , Just field_idx <- nativeSourceCallIndex field <|> exprToNativeCaseIndexWith read_head field
  , nativeIndexArgKinds con tys [field_idx]
  = Just (mkPromotedDataConApp con (tys ++ [field_idx]))
  | Just index <- exprToNativeIndex expr
                  <|> (guard (hasTransparentNativeTick expr) >> (snd <$> computedIndexExpr expr))
  , isNativeIndexType (typeKind index) || isNativeCaseValueIndex index
    || isBoxedLiteralIndex index || isNativeNewtypeDomain (typeKind index)
  = Just index
  | Just index <- uncast_datafam_con_index expr
  = Just index
  | otherwise = Nothing
  where
    -- After simplification cancels sym fam_co ; fam_co, a case scrutinee on a
    -- known data-family constructor can be an uncast representation worker app.
    uncast_datafam_con_index e = do
      (Var worker, args, _) <- Just (collectArgsTicks isTransparentNativeTick e)
      con <- isDataConWorkId_maybe worker
      let rep = dataConTyCon con
      guard (isDataFamInstTyCon rep && isBoxedDataTyCon rep && not (isTypeDataTyCon rep))
      let univs = dataConUnivTyVars con
          (type_args, _) = splitAt (length univs) args
      worker_tys <- traverse family_type_arg type_args
      guard (worker_tys `equalLength` univs)
      tys <- traverse (`lookup` zip univs worker_tys) (dataConUserTyVars con)
      (prefix, domains, _, _) <- nativeFamilyConArgs con tys
      let (actual, fields) = splitAt (length prefix) args
      guard (actual `equalLength` prefix && and (zipWith sameNativeConPrefixArg actual prefix))
      guard (fields `equalLength` domains)
      field_indices <- traverse exprToNativeIndex fields
      nativeFamilyPromotedCon_maybe con tys field_indices

-- | Recognize a local opaque value or a non-constructor global opaque value.
isNativeOpaqueIndexVar :: Id -> Bool
isNativeOpaqueIndexVar v
  = isNativeOpaqueValueId v
    || (isNativeNamedOpaqueValueId v
        && isNothing (isDataConWorkId_maybe v)
        && isNothing (isDataConWrapId_maybe v))

-- | Recognize a local or global opaque value, or a checked indexed
-- constructor, in a strict case.
-- See Note [Native indexed branch evidence].
isNativeCaseValueIndex :: Type -> Bool
isNativeCaseValueIndex (TermVarTy v) = isNativeOpaqueIndexVar v
isNativeCaseValueIndex (CastTy ty _) = isNativeCaseValueIndex ty
isNativeCaseValueIndex index
  = isNativeConstructedGadtIndex index || isNativeConstructedDataFamilyIndex index

-- | Recognize a validated promoted data-family constructor application.
isNativeConstructedDataFamilyIndex :: Type -> Bool
isNativeConstructedDataFamilyIndex (TyConApp tc args)
  | Just con <- isPromotedDataCon_maybe tc
  , isDataFamInstTyCon (dataConTyCon con)
  , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
  , let (tys, fields) = splitAt (length (dataConUserTyVars con)) rest_args
  = isJust (nativeFamilyPromotedCon_maybe con tys fields)
isNativeConstructedDataFamilyIndex _ = False

-- | Check the index of the actual scrutinee of a GADT alternative.
isNativeIndexedCaseScrutinee :: DataCon -> Type -> Bool
isNativeIndexedCaseScrutinee con index
  = isNativeCaseValueIndex index
    || (isNativeOpaqueOrdinaryCon con && isNativeIndexType (typeKind index))

-- | Return a supported runtime normal form together with its native index.
-- The caller must check the original expression's typing and scope with Lint.
-- See Note [Checked native index beta exposure].
normaliseNativeIndexExpr :: CoreExpr -> Maybe (CoreExpr, Type)
normaliseNativeIndexExpr = nativeIndexExpr True

-- | Check variables and constructor trees, optionally exposing casts and beta redexes.
nativeIndexExpr :: Bool -> CoreExpr -> Maybe (CoreExpr, Type)
nativeIndexExpr allow_conversions = nativeIndexExprWith allow_conversions (const Nothing)

-- | Extend the structural grammar at unsupported leaves and application heads.
-- A computed call uses this extension only with conversions disabled.
nativeIndexExprWith :: Bool -> (CoreExpr -> Maybe (CoreExpr, Type))
                    -> CoreExpr -> Maybe (CoreExpr, Type)
nativeIndexExprWith allow_conversions extra = go emptyVarEnv
  where
    go :: IdEnv (CoreExpr, Type) -> CoreExpr -> Maybe (CoreExpr, Type)
    go env expr
      -- See Note [Boxed character literal indices].
      | Just c <- boxedCharLiteral_maybe expr
      = Just (expr, mkCharLitTy c)
      -- See Note [Boxed natural literal indices].
      | Just n <- boxedNaturalLiteral_maybe expr
      = Just (expr, mkNumLitTy n)
      -- See Note [Boxed Int literal indices].
      | Just (con, n) <- boxedIntLiteral_maybe expr
      = Just (expr, mkPromotedDataConApp con [LitTy (IntPrimTyLit n)])
      | Just (con, w) <- boxedWordLiteral_maybe expr
      = Just (expr, mkPromotedDataConApp con [LitTy (WordPrimTyLit w)])
      | Just (con, n) <- boxedBigIntegerLiteral_maybe expr
      = Just (expr, mkPromotedDataConApp con [LitTy (BigNatPrimTyLit n)])
      | Just (con, w) <- boxedFloatLiteral_maybe expr
      = Just (expr, mkPromotedDataConApp con [LitTy (FloatPrimTyLit w)])
      | Just (con, w) <- boxedDoubleLiteral_maybe expr
      = Just (expr, mkPromotedDataConApp con [LitTy (DoublePrimTyLit w)])
      | Var v <- expr
      , isNativeOpaqueIndexVar v
      = case lookupVarEnv env v of
          Just result@(_, index)
            | sameNativeIndexDomain (varType v) (typeKind index) -> Just result
            | otherwise -> Nothing
          Nothing -> Just (expr, TermVarTy v)
      | allow_conversions, Cast body co <- expr
      , isReflCo co
      , let ty = coercionLKind co
      , isNothing (nativeIndexFunctionTypeTys_maybe ty)
      = do { (body', index) <- go env body
           ; if sameNativeIndexDomain ty (typeKind index)
             then Just (Cast body' co, index)
             else Nothing }
      | allow_conversions, Cast body co <- expr
      , Just (mb_prefix, delta) <- splitTrailingNominalCastCo co
      = do { let delta' = subst_cast env delta
                 inner  = maybe body (Cast body) mb_prefix
           ; (source, _) <- nativeIndexCastDomains delta'
           ; (body', index) <- go env inner
           ; if sameNativeIndexDomain source (typeKind index)
             then Just (Cast body' (SubCo delta'), CastTy index delta')
             else Nothing }
      | allow_conversions, App (Lam binder body) arg <- expr
      , isNativeOpaqueValueId binder
      = do { arg_result@(arg', arg_index) <- go env arg
           ; if native_atom arg'
                && sameNativeIndexDomain (varType binder) (typeKind arg_index)
             then do { body_result@(_, body_index)
                           <- go (extendVarEnv env binder arg_result) body
                       ; if isNativeOpaqueValueType (typeKind body_index)
                         then Just body_result
                         else Nothing }
             else Nothing }
      | Just (con, tys, build, fields) <- splitNativeFamilyConApp expr
      = do { (fields', indices) <- unzip <$> traverse (go env) fields
           ; index <- nativeFamilyPromotedCon_maybe con tys indices
           ; return (build fields', index) }
      | Just (con, tys, build, field) <- splitNativeNewtypeConApp expr
      = do { (field', index) <- go env field
           ; if nativeIndexArgKinds con tys [index]
             then Just (build field', mkPromotedDataConApp con (tys ++ [index]))
             else Nothing }
      | Just (con, user_tys, body_args, mb_worker) <- splitNativeRetainedConApp expr
      = do { (body_args', prom_body, field_indices) <- norm_retained_body env body_args
           ; index <- nativeIndexedPromotedCon_maybe con user_tys prom_body
           ; normal <- rebuild_retained_con env con user_tys body_args' field_indices mb_worker
           ; return (normal, index) }
      | Just (con, tys, fields) <- splitNativeIndexedConApp expr
      , (builder, args) <- collectArgs expr
      = do { (fields', indices) <- unzip <$> traverse (go env) fields
           ; index <- nativeIndexedPromotedCon_maybe con tys indices
           ; return (mkApps builder (takeWhile isTyCoArg args ++ fields'), index) }
      | (Var worker, args) <- collectArgs expr
      , Just con <- isDataConWorkId_maybe worker
      , let (type_args, fields) = splitAt (length (dataConUnivTyVars con)) args
      , Just tys <- traverse type_arg type_args
      , Just _ <- nativeIndexDataConTyArgs (mkTyConApp (dataConTyCon con) tys) con
      , fields `lengthIs` dataConSourceArity con
      = do { results <- traverse (go env) fields
           ; let (fields', indices) = unzip results
           ; if nativeIndexArgKinds con tys indices
             then Just (mkApps (Var worker) (type_args ++ fields'),
                        mkPromotedDataConApp con (tys ++ indices))
             else Nothing }
      | otherwise = extra expr

    type_arg (Type ty) = Just ty
    type_arg _ = Nothing

    native_atom (Cast body _) = native_atom body
    native_atom expr = case collectArgs expr of
      (Var {}, args) -> all isTypeArg args
      _ -> False

    subst_cast env delta
      = TyCoSubst.substCo subst delta
      where
        range_fvs = tyCoVarsOfTypes (map snd (nonDetEltsUFM env))
        in_scope = mkInScopeSet (tyCoVarsOfCo delta `unionVarSet` range_fvs)
        subst = TyCoSubst.mkSubst in_scope (mapVarEnv fst env) emptyVarEnv emptyVarEnv

    norm_retained_body _ [] = Just ([], [], [])
    norm_retained_body env (Left co : rest) = do
      let co' = subst_cast env co
      guard (coercionRole co' == Nominal)
      (bs, ps, fs) <- norm_retained_body env rest
      return (Left co' : bs, mkCoercionTy co' : ps, fs)
    norm_retained_body env (Right field : rest) = do
      (field', idx) <- go env field
      (bs, ps, fs) <- norm_retained_body env rest
      return (Right field' : bs, idx : ps, idx : fs)

    rebuild_retained_con env con user_tys body_args' field_indices mb_worker =
      let runtime_args = map (either Coercion id) body_args'
      in case mb_worker of
           Nothing ->
             let builder = fromMaybe (dataConWorkId con) (dataConWrapId_maybe con)
             in Just (mkApps (Var builder) (map Type user_tys ++ runtime_args))
           Just (univ_tys, eq_cos) -> do
             let (_, _, specs, _, _, _) = dataConFullSig con
                 field_pairs = [ (b, idx)
                               | (Just b, idx) <- zip (dataConRepArgBinders con) field_indices ]
                 inst_ty = instRetainedFieldType field_pairs
                         . substTyWith (dataConUserTyVars con) user_tys
                 expected_univs = map inst_ty (dataConResRepTyArgs con)
                 eq_cos' = map (subst_cast env) eq_cos
             guard (univ_tys `equalLength` expected_univs
                    && and (zipWith eqType univ_tys expected_univs))
             guard (specs `equalLength` eq_cos'
                    && and (zipWith (\spec co -> coercionRole co == Nominal && isReflCo co
                                                 && coercionLKind co `eqType` inst_ty (eqSpecType spec))
                                    specs eq_cos'))
             return (mkConApp con (map Type univ_tys ++ runtime_args ++ map Coercion eq_cos'))

{- Note [Checked native index beta exposure]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A native index normal form is an opaque local runtime variable or a saturated
ordinary constructor tree. See Note [Opaque runtime index values] in
GHC.Core.Type. Keep erased universal arguments before runtime fields in
both the expression and promoted index. Instantiate field domains at those
arguments. See Note [Algebraic runtime index domains] in GHC.Core.Type.
Also accept an immediate (\b -> body) arg when b is an
eligible local Many index binder. The argument must normalize to an atom:
an eligible variable or a nullary constructor worker with erased applications.
Require the argument and binder to have the same supported structural
domain A. The body can have an independently supported structural domain B.
In particular, a checked nominal cast can change the result domain. This is
typed beta exposure, not equality between the argument and result domains.
Every constructor field must have its declared domain.

The environment contains only normalized atom/index pairs. Return a stored
range directly; do not substitute through it again. Thus an inner binder does
not capture a free variable in an outer range. Repeated uses of b retain the
same actual variable. Reject a constructed argument with fields, rather than
duplicate its allocation when b occurs more than once. This finite syntax walk
does not inspect an Id unfolding, force a runtime value, or admit residual
applications, lets, cases, ticks, or eta conversion. A checked nominal domain
cast can wrap an atom. See Note [Nominal native index casts].

Return both the normalized expression and its index. CorePrep must use that
expression before naming constructor arguments. A result variable must remain
that variable; an alias case could force it. mapNativeIndex and type recovery
use this same conversion. The caller must still Lint the original expression
to check all actual scopes, types, and metadata. This helper checks only the
supported grammar, binder restrictions, and domains.

DC's An-Beta and An-AppAbs rules require a typed primitive reduction. Agda's
application checking substitutes an actual argument in the dependent result.
See Weirich et al. (ICFP 2017, §§4-5) on System DC and Schmidt-Schauß, Sabel
and Machkasova (LMCS 2015) on call-by-need sharing.
No general evaluator, nominal proof from Coercible, or new coercion is added.
-}

{- Note [Nominal native index casts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CastTy index delta changes the value index domain from A to B, where delta
is nominal evidence A ~ B. Its runtime expression uses Cast expr (SubCo delta).
Keep the raw SubCo: mkSubCo can simplify away the nominal proof structure.
Recover nominal evidence only through setNominalRole_maybe, and check its role,
both lifted endpoint types and its source against the original index kind.
Opaque fields can change domain with nominal evidence. A fixed eligible native
function type must remain the same complete type. See
Note [Opaque runtime index values] in GHC.Core.Type.
An arbitrary representational coercion does not justify a converted index.

Core expression substitution, SimpleOpt and CorePrep preserve this evidence
with mapNativeIndexCastCo. Rewrite the nominal child and then restore raw SubCo.
Rewriting the representational coercion directly with mkSubCo can erase the
nominal child of a phantom parameter. Endpoint equality does not recover that
proof. This preservation changes proof syntax, not runtime demand.

Reconstruction preserves the same nominal proof and its direction. Converted
atoms can enter the existing beta environment. Substitute that environment
into cast evidence as well as its body: the proof can mention a beta binder
even when both domain endpoints are closed. Use capture-safe coercion
substitution with the deep proof and range free variables in scope. Return a
stored range once; do not substitute through its index or conversion proof a
second time.
Function-head domains keep their separate fixed-domain policy. See
Note [Retained dependent function coercions] in GHC.Core.TyCo.Rep.
-}

-- | Check nominal evidence for a structural or opaque value-domain conversion.
nativeIndexCastDomains :: CoercionN -> Maybe (Type, Type)
nativeIndexCastDomains delta
  | coercionRole delta == Nominal
  , let source = coercionLKind delta
        target = coercionRKind delta
  , isNativeIndexDomainConversion source target
  = Just (source, target)
  | otherwise = Nothing

-- | Compare complete lifted value types after expanding type synonyms.
sameNativeIndexDomain :: Type -> Type -> Bool
sameNativeIndexDomain left right
  | isNativeOpaqueValueType left, isNativeOpaqueValueType right
  = left `eqType` right
  | otherwise = False

-- | Check the domains of a saturated promoted constructor's field indices.
-- Validate its parent with 'nativeIndexDataConTyArgs' before calling this.
nativeIndexArgKinds :: DataCon -> [Type] -> [Type] -> Bool
nativeIndexArgKinds con tys indices
  | dataConHasPromotedRetained con || dataConInStrictRetainedRecord con
  = check (piResultTys (tyConKind (promoteDataCon con)) (promotedDataConMatchabilityArgs con ++ tys)) indices
  | otherwise = indices `equalLength` fields && and (zipWith same_domain indices fields)
  where
    check kind [] = kind `eqType` mkTyConApp (dataConTyCon con) tys
    check kind (index : rest)
      | Just (_, binder, _) <- splitPiTy_maybe kind
      , sameNativeIndexDomain (typeKind index) (piTyBinderType binder)
      = check (piResultTy kind index) rest
      | otherwise = False

    fields = dataConInstOrigArgTys con tys
    same_domain index (Scaled _ ty)
      = sameNativeIndexDomain (typeKind index) ty

-- | Instantiate the worker of a lazy GADT constructor from its source arguments.
-- See Note [Indexed GADT constructor operands].
nativeIndexedConArgs :: DataCon -> [Type] -> Maybe ([CoreExpr], [Type])
nativeIndexedConArgs con params
  | not (dataConHasLateEvidence con)
  , Just (exs, eqs, fields) <- nativeIndexedOperandSignature_maybe con
  , params `equalLength` user_tvs
  , and [typeKind ty `eqType` inst (tyVarKind tv) | (tv, ty) <- zip user_tvs params]
  , Just ex_args <- traverse (`lookup` zip user_tvs params) exs
  , let domains = [inst ty | Scaled _ ty <- fields]
  , all isNativeOpaqueValueType domains
  = Just (map Type (map inst (dataConResRepTyArgs con) ++ ex_args) ++
          [Coercion (mkNomReflCo (inst (eqSpecType spec))) | spec <- eqs], domains)
  | otherwise = Nothing
  where
    user_tvs = dataConUserTyVars con
    inst = substTyWith user_tvs params

-- | Check the representation shared by both indexed operand capabilities.
nativeIndexedOperandSignature_maybe :: DataCon
                                    -> Maybe ([TyCoVar], [EqSpec], [Scaled Type])
nativeIndexedOperandSignature_maybe con
  | (_, exs, eqs, [], fields, _) <- dataConFullSig con
  , let tc = dataConTyCon con
        tele = dataConTeleBndrs con
  , not (null eqs) || not (null exs)
    || ((any (not . tcIsLiftedTypeKind . tyVarKind) (tyConTyVars tc)
         || any (\dc -> case dataConFullSig dc of
                          (_, d_exs, d_eqs, _, _, _) -> not (null d_eqs) || not (null d_exs))
                (tyConDataCons tc))
        && not (isNativeIndexGenericTyCon tc))
    || isNativeOpaqueOrdinaryCon con
    || (isNativeIndexedRetainedCon con && dataConHasLateEvidence con)
  , null (dataConStupidTheta con)
  , isVanillaAlgTyCon tc, isBoxedDataTyCon tc
  , not (isTypeDataCon con)
  , null (dataConRepArgBinders con)
    || isNativeOpaqueOrdinaryCon con
    || (isNativeIndexedRetainedCon con && dataConHasLateEvidence con)
  , all (\(Scaled mult ty) -> (isOneTy mult || isManyTy mult) && isNativeOpaqueValueType ty) fields
  , not (any isBanged (dataConImplBangs con))
  , dataConRepArity con == length eqs + length tele + length fields
  , all isTyVar exs
  , all (isCoVar . ctb_var) tele
  = Just (exs, eqs, fields)
  | otherwise = Nothing

-- | Recognize the validated promoted endpoint of an indexed constructor application.
isNativeConstructedGadtIndex :: Type -> Bool
isNativeConstructedGadtIndex (TyConApp tc args)
  | Just con <- isPromotedDataCon_maybe tc
  , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
  , let (params, fields) = splitAt (length (dataConUserTyVars con)) rest_args
  = isJust (nativeIndexedPromotedCon_maybe con params fields)
isNativeConstructedGadtIndex _ = False

-- | Substitute in a supported runtime index without evaluating its value.
-- Leave expressions outside the supported index language unchanged.
mapNativeIndex :: (Type -> Type) -> CoreExpr -> CoreExpr
mapNativeIndex = mapNativeIndexWithNatural (const Nothing)

-- | Substitute in a retained operand using the target's Natural representation.
-- CorePrep supplies the target-specific builder. The platform-independent
-- coercion paths use 'mapNativeIndex' only for variable and cast ranges.
mapNativeIndexWithNatural :: (Integer -> Maybe CoreExpr) -> (Type -> Type) -> CoreExpr -> CoreExpr
mapNativeIndexWithNatural mk_natural subst expr
  | Just (_, index) <- normaliseNativeIndexExpr expr
  = let index' = subst index
    in case from_index index' of
         Just expr' -> expr'
         Nothing -> pprPanic "mapNativeIndex: unsupported substituted index" (ppr index')
  | otherwise = expr
  where
    from_index ty
      | Just c <- isCharLitTy ty
      , TyConApp tc [] <- typeKind ty
      , Just con <- tyConSingleDataCon_maybe tc
      = Just (mkConApp con [mkCharLit c])
    from_index ty | Just n <- isNumLitTy ty, n >= 0 = mk_natural n
    from_index ty
      | Just (con, n) <- intLiteralIndex_maybe ty
      = Just (mkConApp con [Lit (mkLitIntUnchecked n)])
    from_index ty
      | Just (con, w) <- wordLiteralIndex_maybe ty
      = Just (mkConApp con [Lit (mkLitWordUnchecked w)])
    from_index ty
      | Just (con, n) <- bigIntegerLiteralIndex_maybe ty
      = Just (mkConApp con [Lit (mkLitBigNat n)])
    from_index ty
      | Just (con, w) <- floatLiteralIndex_maybe ty
      = Just (mkConApp con [Lit (LitFloating LitFloat (floatToLitFloating (castWord32ToFloat w)))])
    from_index ty
      | Just (con, w) <- doubleLiteralIndex_maybe ty
      = Just (mkConApp con [Lit (LitFloating LitDouble (doubleToLitFloating (castWord64ToDouble w)))])
    from_index (TermVarTy v)
      | isNativeOpaqueIndexVar v = Just (Var v)
    from_index (CastTy index delta)
      | Just (source, _) <- nativeIndexCastDomains delta
      , sameNativeIndexDomain source (typeKind index)
      = do { expr <- from_index index
           ; return (Cast expr (SubCo delta)) }
    from_index (TyConApp tc args)
      | Just con <- isPromotedDataCon_maybe tc
      , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
      , let (tys, fields) = splitAt (length (dataConUserTyVars con)) rest_args
      , Just (prefix, _, _, cast) <- nativeFamilyConArgs con tys
      , Just _ <- nativeFamilyPromotedCon_maybe con tys fields
      = do { values <- traverse from_index fields
           ; pure (Cast (mkConApp con (prefix ++ values)) cast) }
      | Just con <- isPromotedDataCon_maybe tc
      , isNativeIndexedRetainedCon con, dataConHasLateEvidence con
      , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
      , let (params, body_args) = splitAt (length (dataConUserTyVars con)) rest_args
      , Just _ <- nativeIndexedPromotedCon_maybe con params body_args
      = do { let rebuild_arg ty
                   | Just co <- isCoercionTy_maybe ty = Just (Coercion co)
                   | otherwise                        = from_index ty
           ; values <- traverse rebuild_arg body_args
           ; let (_, _, specs, _, _, _) = dataConFullSig con
                 field_indices = [ty | ty <- body_args, not (isCoercionTy ty)]
                 field_pairs = [ (b, idx)
                               | (Just b, idx) <- zip (dataConRepArgBinders con) field_indices ]
                 inst_ty = instRetainedFieldType field_pairs
                         . substTyWith (dataConUserTyVars con) params
                 univ_tys = map inst_ty (dataConResRepTyArgs con)
                 eq_cos = [Coercion (mkNomReflCo (inst_ty (eqSpecType spec))) | spec <- specs]
           ; return (mkConApp con (map Type univ_tys ++ values ++ eq_cos)) }
      | Just con <- isPromotedDataCon_maybe tc
      , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
      , let (params, fields) = splitAt (length (dataConUserTyVars con)) rest_args
      , Just (prefix, _) <- nativeIndexedConArgs con params
      , Just _ <- nativeIndexedPromotedCon_maybe con params fields
      = do { values <- traverse from_index fields
           ; return (mkConApp con (prefix ++ values)) }
      | Just con <- isPromotedDataCon_maybe tc
      , Just rest_args <- stripPromotedDataConMatchabilityArgs con args
      , let (tys, fields) = splitAt (length (dataConUnivTyVars con)) rest_args
      , Just _ <- nativeIndexDataConTyArgs (mkTyConApp (dataConTyCon con) tys) con
                  <|> nativeNewtypeConTyArgs (mkTyConApp (dataConTyCon con) tys) con
      , fields `lengthIs` dataConSourceArity con
      , nativeIndexArgKinds con tys fields
      = do { values <- traverse from_index fields
           ; case (newTyConCo_maybe (dataConTyCon con), values) of
               (Just nt_ax, [val]) | isNewTyCon (dataConTyCon con) ->
                 return (Cast val (mkSymCo (mkUnbranchedAxInstCo Representational nt_ax tys [])))
               _ -> return (mkConApp con (map Type tys ++ values)) }
    from_index _ = Nothing

-- | Peel a trailing nominal cast coercion from a possibly merged 'TransCo'.
splitTrailingNominalCastCo :: Coercion -> Maybe (Maybe Coercion, CoercionN)
splitTrailingNominalCastCo co
  | Just delta <- nativeIndexCastCo_maybe co
  , coercionRole delta == Nominal
  = Just (Nothing, delta)
  | TransCo co1 co2 <- co
  = do (mb_mid, delta) <- splitTrailingNominalCastCo co2
       let prefix = maybe co1 (mkTransCo co1) mb_mid
       return (Just prefix, delta)
  | otherwise = Nothing

-- | Peel a trailing symmetric unbranched newtype axiom from a possibly merged
-- 'TransCo' chain (such as nested newtypes or cast fields).
splitTrailingSymNewtypeCo :: Coercion
                          -> Maybe (Maybe Coercion, CoAxiom Unbranched, [Type], Coercion)
splitTrailingSymNewtypeCo co
  | Just (nt_ax, tys) <- sym_unbranched_axiom co
  = Just (Nothing, nt_ax, tys, co)
  | SymCo (SymCo inner) <- co
  = splitTrailingSymNewtypeCo inner
  | SymCo (TransCo co1 co2) <- co
  = splitTrailingSymNewtypeCo (mkTransCo (mkSymCo co2) (mkSymCo co1))
  | TransCo co1 co2 <- co
  = do (mb_mid, nt_ax, tys, tail_co) <- splitTrailingSymNewtypeCo co2
       let prefix = maybe co1 (mkTransCo co1) mb_mid
       return (Just prefix, nt_ax, tys, tail_co)
  | otherwise = Nothing

-- | Recognise a lifted vanilla newtype constructor application or representation cast.
-- See Note [Newtype domains for retained binders].
splitNativeNewtypeConApp :: CoreExpr
                         -> Maybe (DataCon, [Type], CoreExpr -> CoreExpr, CoreExpr)
splitNativeNewtypeConApp (Cast body co) = do
  (mb_prefix, nt_ax, tys, sym_nt_co) <- splitTrailingSymNewtypeCo co
  let tc = coAxiomTyCon nt_ax
  guard (Just nt_ax == newTyConCo_maybe tc)
  con <- tyConSingleDataCon_maybe tc
  _ <- nativeNewtypeConTyArgs (mkTyConApp tc tys) con
  [Scaled _ dom] <- pure (dataConInstOrigArgTys con tys)
  guard (coercionRole sym_nt_co == Representational
         && coercionLKind sym_nt_co `eqType` dom
         && coercionRKind sym_nt_co `eqType` mkTyConApp tc tys)
  let field = maybe body (Cast body) mb_prefix
  return (con, tys, (`Cast` sym_nt_co), field)
splitNativeNewtypeConApp (App (Lam v (Cast (Var v') sym_nt_co)) field)
  | v == v'
  = splitNativeNewtypeConApp (Cast field sym_nt_co)
splitNativeNewtypeConApp expr = do
  (Var fn, args) <- Just (collectArgs expr)
  con <- case isDataConWrapId_maybe fn of
           Just c  -> Just c
           Nothing -> isDataConWorkId_maybe fn
  let tc = dataConTyCon con
  nt_ax <- newTyConCo_maybe tc
  let (type_args, rest) = splitAt (length (dataConUnivTyVars con)) args
  [field] <- pure rest
  tys <- traverse family_type_arg type_args
  _ <- nativeNewtypeConTyArgs (mkTyConApp tc tys) con
  [Scaled _ dom] <- pure (dataConInstOrigArgTys con tys)
  let sym_nt_co = mkSymCo (mkUnbranchedAxInstCo Representational nt_ax tys [])
  guard (coercionLKind sym_nt_co `eqType` dom
         && coercionRKind sym_nt_co `eqType` mkTyConApp tc tys)
  return (con, tys, (`Cast` sym_nt_co), field)

-- | Peel a trailing forward unbranched newtype axiom from a possibly merged
-- 'TransCo' chain. Rejects symmetric axioms, 'UnivCo', and non-newtypes.
-- See Note [Newtype domains for retained binders].
splitTrailingForwardNewtypeCo
  :: Coercion -> Maybe (Maybe Coercion, DataCon, [Type], Coercion)
splitTrailingForwardNewtypeCo co
  | Just (nt_ax, tys) <- unbranched_axiom co
  = do let tc = coAxiomTyCon nt_ax
       guard (Just nt_ax == newTyConCo_maybe tc)
       con <- tyConSingleDataCon_maybe tc
       _ <- nativeNewtypeConTyArgs (mkTyConApp tc tys) con
       [Scaled _ dom] <- pure (dataConInstOrigArgTys con tys)
       guard (coercionRole co == Representational
              && coercionLKind co `eqType` mkTyConApp tc tys
              && coercionRKind co `eqType` dom)
       return (Nothing, con, tys, co)
  | SymCo (SymCo inner) <- co
  = splitTrailingForwardNewtypeCo inner
  | SymCo (TransCo co1 co2) <- co
  = splitTrailingForwardNewtypeCo (mkTransCo (mkSymCo co2) (mkSymCo co1))
  | TransCo co1 co2 <- co
  = do (mb_mid, con, tys, tail_co) <- splitTrailingForwardNewtypeCo co2
       let prefix = maybe co1 (mkTransCo co1) mb_mid
       return (Just prefix, con, tys, tail_co)
  | otherwise = Nothing

-- | Peel a chain of forward lifted vanilla newtype unwrap casts from a case
-- scrutinee. Returns @(wrappers, inner)@ with @wrappers@ ordered outermost
-- first, so @wrapPromotedNewtypes wrappers inner_idx@ has the kind of @inner@.
-- See Note [Newtype domains for retained binders].
peelNewtypeUnwrapCast :: CoreExpr -> ([(DataCon, [Type])], CoreExpr)
peelNewtypeUnwrapCast = go []
  where
    go acc (Cast body co)
      | Just (mb_prefix, con, tys, _) <- splitTrailingForwardNewtypeCo co
      = let next = maybe body (Cast body) mb_prefix
        in go ((con, tys) : acc) next
    go acc expr = (acc, expr)

-- | Check whether a cast coercion is a nominal native index cast, or a chain
-- of trailing forward lifted newtype unwrap casts preceded by one.
-- See Note [Newtype domains for retained binders].
hasRetainedNominalCastPrefix :: CoercionR -> Bool
hasRetainedNominalCastPrefix co
  | isJust (nativeIndexCastCo_maybe co) = True
  | Just (Just prefix, _, _, _) <- splitTrailingForwardNewtypeCo co
  = hasRetainedNominalCastPrefix prefix
  | otherwise = False

-- | Rewrite a retained cast coercion while preserving nominal index casts
-- ('SubCo') and keeping them separate from trailing forward lifted newtype
-- unwrap casts so coercion optimisation does not fuse them into a
-- representational newtype axiom application.
-- See Note [Newtype domains for retained binders].
mapRetainedCastCo :: (Coercion -> Coercion) -> CoercionR -> CoercionR
mapRetainedCastCo rewrite co
  | Just (Just prefix, _, _, tail_nt) <- splitTrailingForwardNewtypeCo co
  , hasRetainedNominalCastPrefix prefix
  = let prefix'  = mapRetainedCastCo rewrite prefix
        tail_nt' = rewrite tail_nt
    in if isReflCo prefix' then tail_nt' else mkTransCo prefix' tail_nt'
  | otherwise
  = mapNativeIndexCastCo rewrite co

-- | Monadic version of 'mapRetainedCastCo'.
-- See Note [Newtype domains for retained binders].
mapRetainedCastCoM :: Monad m
                   => (Coercion -> m Coercion)
                   -> CoercionR -> m CoercionR
mapRetainedCastCoM rewrite co
  | Just (Just prefix, _, _, tail_nt) <- splitTrailingForwardNewtypeCo co
  , hasRetainedNominalCastPrefix prefix
  = do { prefix'  <- mapRetainedCastCoM rewrite prefix
       ; tail_nt' <- rewrite tail_nt
       ; pure (if isReflCo prefix' then tail_nt' else mkTransCo prefix' tail_nt') }
  | otherwise
  = mapNativeIndexCastCoM rewrite co

-- | Wrap a promoted index in a sequence of promoted newtype constructors
-- (outermost first).
wrapPromotedNewtypes :: [(DataCon, [Type])] -> Type -> Type
wrapPromotedNewtypes wrappers inner
  = foldr (\(con, tys) acc -> mkPromotedDataConApp con (tys ++ [acc])) inner wrappers

-- | Lift a nominal equality coercion through a sequence of promoted newtype
-- constructors (outermost first).
liftPromotedNewtypeCo :: [(DataCon, [Type])] -> CoercionN -> CoercionN
liftPromotedNewtypeCo wrappers co
  = foldr lift_one co wrappers
  where
    lift_one (con, tys) acc =
      let ma_cos = replicate (promotedDataConMatchabilityArity con)
                             (mkNomReflCo unmatchableDataConTy)
      in mkTyConAppCo Nominal (promoteDataCon con)
           (ma_cos ++ map mkNomReflCo tys ++ [acc])

-- | Peel matching outer promoted newtype constructors from both sides of a
-- nominal branch equality until it matches the expected endpoints.
-- Used when the simplifier cancels @Sym NTCo ; NTCo@ on a proof-bearing case.
peelCancelledNewtypeEq :: Type -> Type -> Type -> Type -> Maybe [(DataCon, [Type])]
peelCancelledNewtypeEq expected_l expected_r = go []
  where
    go acc l r
      | l `eqType` expected_l && r `eqType` expected_r
      = Just (reverse acc)
      | TyConApp tc_l args_l <- coreFullView l
      , TyConApp tc_r args_r <- coreFullView r
      , tc_l == tc_r
      , Just con <- isPromotedDataCon_maybe tc_l
      , isNewTyCon (dataConTyCon con)
      , Just rest_l <- stripPromotedDataConMatchabilityArgs con args_l
      , Just rest_r <- stripPromotedDataConMatchabilityArgs con args_r
      , let n_univ = length (dataConUnivTyVars con)
      , (tys_l, [inner_l]) <- splitAt n_univ rest_l
      , (tys_r, [inner_r]) <- splitAt n_univ rest_r
      , eqTypes tys_l tys_r
      , isJust (nativeNewtypeConTyArgs (mkTyConApp (dataConTyCon con) tys_l) con)
      = go ((con, tys_l) : acc) inner_l inner_r
      | otherwise = Nothing

-- | Read the public wrapper of an ordinary lazy data family constructor.
nativeFamilyConHead_maybe :: DataCon -> [Type] -> Maybe CoreExpr
nativeFamilyConHead_maybe con tys = do
  (_, _, _, _) <- nativeFamilyConArgs con tys
  wrapper <- dataConWrapId_maybe con
  return (mkTyApps (Var wrapper) tys)

-- | Return the worker's erased arguments and the instance's runtime cast.
-- See Note [Retained data family constructor operands].
nativeFamilyConArgs :: DataCon -> [Type] -> Maybe ([CoreExpr], [Type], Type, CoercionR)
nativeFamilyConArgs con tys = do
  axiom <- tyConDataFamCoercion_maybe rep
  guard ((isBoxedDataTyCon rep || (isNewTyCon rep && isLiftedAlgTyCon rep))
         && not (isTypeDataTyCon rep))
  guard (null exs && null theta && null (dataConStupidTheta con))
  guard (null (dataConRepArgBinders con) && not (any isBanged (dataConImplBangs con)))
  guard (tys `equalLength` user_tvs &&
         and [typeKind ty `eqType` inst (tyVarKind tv) | (tv, ty) <- zip user_tvs tys])
  let worker_tys = map inst (dataConResRepTyArgs con)
      proofs = [Coercion (mkNomReflCo (inst (eqSpecType eq))) | eq <- eqs]
      fields = [inst field | Scaled _ field <- source_fields]
      result = inst result_ty
  guard (dataConRepArity con == length eqs + length fields &&
         length worker_tys >= coAxiomArity axiom 0)
  let cast = mkSymCo (mkUnbranchedAxInstCo Representational axiom worker_tys [])
  guard (all isNativeOpaqueValueType fields &&
         sameNativeIndexDomain (coercionLKind cast) (mkTyConApp rep worker_tys) &&
         sameNativeIndexDomain (coercionRKind cast) result)
  return (map Type worker_tys ++ proofs, fields, result, cast)
  where
    rep = dataConTyCon con
    user_tvs = dataConUserTyVars con
    inst = substTyWith user_tvs tys
    (_, exs, eqs, theta, source_fields, result_ty) = dataConFullSig con

-- | Recover the promoted constructor at its original public family kind.
nativeFamilyPromotedCon_maybe :: DataCon -> [Type] -> [Type] -> Maybe Type
nativeFamilyPromotedCon_maybe con tys fields = do
  (_, domains, result, _) <- nativeFamilyConArgs con tys
  guard (fields `equalLength` domains && and (zipWith sameNativeIndexDomain (map typeKind fields) domains))
  let index = mkPromotedDataConApp con (tys ++ fields)
  guard (sameNativeIndexDomain (typeKind index) result)
  return index

-- | Accept the exact wrapper or its worker cast by the same family axiom.
splitNativeFamilyConApp :: CoreExpr
                        -> Maybe (DataCon, [Type], [CoreExpr] -> CoreExpr, [CoreExpr])
splitNativeFamilyConApp (Cast expr cast)
  | Just result <- split_worker_cast
  = Just result
  | Just result <- split_newtype_cast
  = Just result
  where
    split_worker_cast = do
      (Var worker, args) <- Just (collectArgs expr)
      con <- isDataConWorkId_maybe worker
      let univs = dataConUnivTyVars con
          (type_args, _) = splitAt (length univs) args
      worker_tys <- traverse family_type_arg type_args
      guard (worker_tys `equalLength` univs)
      tys <- traverse (`lookup` zip univs worker_tys) (dataConUserTyVars con)
      (prefix, domains, _, expected_cast) <- nativeFamilyConArgs con tys
      let (actual, fields) = splitAt (length prefix) args
      guard (actual `equalLength` prefix && and (zipWith sameNativeConPrefixArg actual prefix))
      guard (fields `equalLength` domains)
      guard (coercionRole cast == Representational &&
             coercionLKind cast `eqType` coercionLKind expected_cast &&
             coercionRKind cast `eqType` coercionRKind expected_cast)
      axiom <- tyConDataFamCoercion_maybe (dataConTyCon con)
      guard (uses_axiom (UnbranchedAxiom axiom) cast)
      return (con, tys, \xs -> Cast (mkApps (Var worker) (actual ++ xs)) cast, fields)

    split_newtype_cast = do
      TransCo nt_co fam_co <- Just cast
      (nt_ax, worker_tys) <- sym_unbranched_axiom nt_co
      let rep = coAxiomTyCon nt_ax
      guard (isNewTyCon rep && isLiftedAlgTyCon rep)
      guard (Just nt_ax == newTyConCo_maybe rep)
      con <- tyConSingleDataCon_maybe rep
      fam_ax <- tyConDataFamCoercion_maybe rep
      guard (uses_axiom (UnbranchedAxiom fam_ax) fam_co)
      let univs = dataConUnivTyVars con
      guard (worker_tys `equalLength` univs)
      tys <- traverse (`lookup` zip univs worker_tys) (dataConUserTyVars con)
      (_, [domain], _, expected_cast) <- nativeFamilyConArgs con tys
      guard (coercionRole cast == Representational &&
             coercionLKind cast `eqType` domain &&
             coercionRKind cast `eqType` coercionRKind expected_cast)
      return (con, tys, \case { [x] -> Cast x cast; _ -> Cast expr cast }, [expr])
splitNativeFamilyConApp expr
  | (Cast (Lam v (Cast (Var v') nt_co)) fun_fam_co, [arg]) <- collectArgs expr
  , v == v'
  , Just (nt_ax, worker_tys) <- sym_unbranched_axiom nt_co
  , let rep = coAxiomTyCon nt_ax
  , isNewTyCon rep && isLiftedAlgTyCon rep
  , Just nt_ax == newTyConCo_maybe rep
  , Just con <- tyConSingleDataCon_maybe rep
  , Just fam_ax <- tyConDataFamCoercion_maybe rep
  , isFunTy (coercionLKind fun_fam_co)
  , isFunTy (coercionRKind fun_fam_co)
  , let (_, _, arg_co, res_co) = decomposeFunCo fun_fam_co
  , isReflCo arg_co
  , uses_axiom (UnbranchedAxiom fam_ax) res_co
  , let univs = dataConUnivTyVars con
  , worker_tys `equalLength` univs
  , Just tys <- traverse (`lookup` zip univs worker_tys) (dataConUserTyVars con)
  , Just (_, [domain], _, expected_cast) <- nativeFamilyConArgs con tys
  , coercionRole nt_co == Representational
  , coercionRole fun_fam_co == Representational
  , coercionLKind nt_co `eqType` domain
  , coercionRKind res_co `eqType` coercionRKind expected_cast
  = Just ( con
         , tys
         , \case { [x] -> App (Cast (Lam v (Cast (Var v') nt_co)) fun_fam_co) x; _ -> expr }
         , [arg] )
splitNativeFamilyConApp expr = do
  (Var wrapper, args) <- Just (collectArgs expr)
  con <- isDataConWrapId_maybe wrapper
  let (type_args, fields) = splitAt (length (dataConUserTyVars con)) args
  tys <- traverse family_type_arg type_args
  (_, domains, _, _) <- nativeFamilyConArgs con tys
  guard (fields `equalLength` domains)
  return (con, tys, mkApps (mkApps (Var wrapper) type_args), fields)

unbranched_axiom :: Coercion -> Maybe (CoAxiom Unbranched, [Type])
unbranched_axiom (AxiomCo (UnbranchedAxiom ax) cos)
  | all isReflCo cos
  = Just (ax, map coercionLKind cos)
unbranched_axiom _ = Nothing

-- | Test whether a coercion is the exact representational data-family instance
-- axiom for @rep_tc@.
isDataFamInstCoercion :: TyCon -> Coercion -> Bool
isDataFamInstCoercion rep_tc co
  | isDataFamInstTyCon rep_tc
  , Just fam_ax <- tyConDataFamCoercion_maybe rep_tc
  , coercionRole co == Representational
  , Just (ax, _) <- unbranched_axiom co
  = ax == fam_ax
  | otherwise = False

sym_unbranched_axiom :: Coercion -> Maybe (CoAxiom Unbranched, [Type])
sym_unbranched_axiom (SymCo (AxiomCo (UnbranchedAxiom ax) cos))
  | all isReflCo cos
  = Just (ax, map coercionLKind cos)
sym_unbranched_axiom _ = Nothing

uses_axiom :: CoAxiomRule -> Coercion -> Bool
uses_axiom ax (AxiomCo actual cos) = actual == ax && all isReflCo cos
uses_axiom ax (AppCo co arg) = uses_axiom ax co && isReflCo arg
uses_axiom ax (SymCo co) = uses_axiom ax co
uses_axiom _ _ = False

family_type_arg :: CoreExpr -> Maybe Type
family_type_arg (Type ty) = Just ty
family_type_arg _ = Nothing

{- Note [Retained data family constructor operands]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The wrapper constructs a value in the representation type, then applies
the data family instance axiom at representational role. The promoted
constructor has the original public result kind. Recognize the exact
wrapper or its worker with that same runtime cast. Check both endpoints,
the axiom identity and its reflexive arguments. Recover the promoted
constructor directly at its public kind. Never put the representational
coercion in a type cast or derive nominal equality from it.

An equality refinement changes the worker's universal instantiation.
The wrapper supplies a separate nominal reflexive proof for each EqSpec.
Check those arguments and rebuild them independently of the family cast.
Keep the operand inside the retained-argument thunk until STG erases the
index.
-}

-- | Recognise the ordinary boxed representation of a character literal.
boxedCharLiteral_maybe :: CoreExpr -> Maybe Char
boxedCharLiteral_maybe (App (Var worker) (Lit (LitChar c)))
  | Just con <- isDataConWorkId_maybe worker
  , con `hasKey` charDataConKey = Just c
boxedCharLiteral_maybe _ = Nothing

-- | Recognise a boxed Int literal I# n# or small Integer literal IS n#.
-- See Note [Boxed Int literal indices].
boxedIntLiteral_maybe :: CoreExpr -> Maybe (DataCon, Integer)
boxedIntLiteral_maybe (App (Var worker) (Lit (LitNumber LitNumInt n)))
  | Just con <- isDataConWorkId_maybe worker
  , con `hasKey` intDataConKey || con `hasKey` integerISDataConKey
  = Just (con, n)
boxedIntLiteral_maybe _ = Nothing

-- | Recognise a boxed Word literal W# w## and return its constructor.
-- See Note [Boxed Int literal indices].
boxedWordLiteral_maybe :: CoreExpr -> Maybe (DataCon, Integer)
boxedWordLiteral_maybe (App (Var worker) (Lit (LitNumber LitNumWord w)))
  | Just con <- isDataConWorkId_maybe worker
  , con `hasKey` wordDataConKey = Just (con, w)
boxedWordLiteral_maybe _ = Nothing

-- | Recognise a boxed large Integer literal IP bn or IN bn.
boxedBigIntegerLiteral_maybe :: CoreExpr -> Maybe (DataCon, Integer)
boxedBigIntegerLiteral_maybe (App (Var worker) (Lit (LitNumber LitNumBigNat n)))
  | Just con <- isDataConWorkId_maybe worker
  , n >= 0
  , con `hasKey` integerIPDataConKey || con `hasKey` integerINDataConKey
  = Just (con, n)
boxedBigIntegerLiteral_maybe _ = Nothing

-- | Test for the boxed large Integer form that CorePrep must lower to bytes.
isBoxedBigIntegerLiteral :: CoreExpr -> Bool
isBoxedBigIntegerLiteral expr@(App _ (Lit (LitNumber LitNumBigNat _)))
  = isJust (boxedBigIntegerLiteral_maybe expr)
isBoxedBigIntegerLiteral _ = False

-- | Recognise a boxed Float literal F# f# and return its IEEE-754 bit pattern.
boxedFloatLiteral_maybe :: CoreExpr -> Maybe (DataCon, Word32)
boxedFloatLiteral_maybe (App (Var worker) (Lit (LitFloating LitFloat lf)))
  | Just con <- isDataConWorkId_maybe worker
  , con `hasKey` floatDataConKey
  = Just (con, castFloatToWord32 (litFloatingToHostFloat lf))
boxedFloatLiteral_maybe _ = Nothing

-- | Recognise a boxed Double literal D# d## and return its IEEE-754 bit pattern.
boxedDoubleLiteral_maybe :: CoreExpr -> Maybe (DataCon, Word64)
boxedDoubleLiteral_maybe (App (Var worker) (Lit (LitFloating LitDouble lf)))
  | Just con <- isDataConWorkId_maybe worker
  , con `hasKey` doubleDataConKey
  = Just (con, castDoubleToWord64 (litFloatingToHostDouble lf))
boxedDoubleLiteral_maybe _ = Nothing

-- | Recognise the index 'I# n# or 'IS n# of a boxed Int or small Integer literal.
-- See Note [Boxed Int literal indices].
intLiteralIndex_maybe :: Type -> Maybe (DataCon, Integer)
intLiteralIndex_maybe ty
  | TyConApp tc args <- coreFullView ty
  , Just con <- isPromotedDataCon_maybe tc
  , con `hasKey` intDataConKey || con `hasKey` integerISDataConKey
  , Just [LitTy (IntPrimTyLit n)] <- stripPromotedDataConMatchabilityArgs con args
  = Just (con, n)
  | otherwise = Nothing

-- | Recognise the index 'W# w## of a boxed Word literal.
-- See Note [Boxed Int literal indices].
wordLiteralIndex_maybe :: Type -> Maybe (DataCon, Integer)
wordLiteralIndex_maybe ty
  | TyConApp tc args <- coreFullView ty
  , Just con <- isPromotedDataCon_maybe tc
  , con `hasKey` wordDataConKey
  , Just [LitTy (WordPrimTyLit w)] <- stripPromotedDataConMatchabilityArgs con args
  = Just (con, w)
  | otherwise = Nothing

-- | Recognise the index 'IP bn or 'IN bn of a boxed large Integer literal.
bigIntegerLiteralIndex_maybe :: Type -> Maybe (DataCon, Integer)
bigIntegerLiteralIndex_maybe ty
  | TyConApp tc args <- coreFullView ty
  , Just con <- isPromotedDataCon_maybe tc
  , con `hasKey` integerIPDataConKey || con `hasKey` integerINDataConKey
  , Just [LitTy (BigNatPrimTyLit n)] <- stripPromotedDataConMatchabilityArgs con args
  = Just (con, n)
  | otherwise = Nothing

-- | Recognise the index 'F# f# of a boxed Float literal.
floatLiteralIndex_maybe :: Type -> Maybe (DataCon, Word32)
floatLiteralIndex_maybe ty
  | TyConApp tc args <- coreFullView ty
  , Just con <- isPromotedDataCon_maybe tc
  , con `hasKey` floatDataConKey
  , Just [LitTy (FloatPrimTyLit w)] <- stripPromotedDataConMatchabilityArgs con args
  = Just (con, w)
  | otherwise = Nothing

-- | Recognise the index 'D# d## of a boxed Double literal.
doubleLiteralIndex_maybe :: Type -> Maybe (DataCon, Word64)
doubleLiteralIndex_maybe ty
  | TyConApp tc args <- coreFullView ty
  , Just con <- isPromotedDataCon_maybe tc
  , con `hasKey` doubleDataConKey
  , Just [LitTy (DoublePrimTyLit w)] <- stripPromotedDataConMatchabilityArgs con args
  = Just (con, w)
  | otherwise = Nothing

-- | Test for the index of a boxed Char, Natural, Int, Word, Integer, Float, or Double literal.
isBoxedLiteralIndex :: Type -> Bool
isBoxedLiteralIndex index
  = isJust (isCharLitTy index) || isJust (isNumLitTy index)
    || isJust (intLiteralIndex_maybe index)
    || isJust (wordLiteralIndex_maybe index)
    || isJust (bigIntegerLiteralIndex_maybe index)
    || isJust (floatLiteralIndex_maybe index)
    || isJust (doubleLiteralIndex_maybe index)

{- Note [Boxed Int literal indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained Int literal has the ordinary runtime form I# (LitNumber LitNumInt n),
a retained small Integer literal has IS (LitNumber LitNumInt n), and a retained
Word literal has W# (LitNumber LitNumWord w). Their indices are the promoted
constructor applications 'I# n#, 'IS n#, and 'W# w##, using the existing Int#
and Word# type literals (IntPrimTyLit and WordPrimTyLit). This reuses the
promotion of primitive literals: no new literal sort and no new interface tag.
Two such indices are equal exactly when their constructors and literals are
equal, and two different literals are apart. Rebuild each literal from its index
with the same constructor. See Note [Int literals in types] in GHC.Tc.Gen.HsType.
-}

-- | Recognise a literal formed by the existing boxed Natural constructors.
boxedNaturalLiteral_maybe :: CoreExpr -> Maybe Integer
boxedNaturalLiteral_maybe (App (Var worker) (Lit (LitNumber tag n)))
  | Just con <- isDataConWorkId_maybe worker
  , n >= 0
  , case tag of
      LitNumWord -> con `hasKey` naturalNSDataConKey
      LitNumBigNat -> con `hasKey` naturalNBDataConKey
      _ -> False
  = Just n
boxedNaturalLiteral_maybe _ = Nothing

-- | Test for the boxed Natural form that CorePrep must lower to bytes.
isBoxedBigNaturalLiteral :: CoreExpr -> Bool
isBoxedBigNaturalLiteral expr@(App _ (Lit (LitNumber LitNumBigNat _)))
  = isJust (boxedNaturalLiteral_maybe expr)
isBoxedBigNaturalLiteral _ = False

{- Note [Boxed natural literal indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
mkNaturalExpr selects either the NS constructor with a Word# literal or
the NB constructor with a BigNat# literal. Recover the same NumTyLit at
kind Natural from either form. As usual for the internal Natural
constructors, well-formed values use NB only above the target's Word range.
Neither bare primitive literal forms a retained index.
-}

-- | Detect a boxed character literal in the runtime part of a retained operand.
containsRetainedCharLiteral :: CoreExpr -> Bool
containsRetainedCharLiteral = containsRetainedLiteral boxedCharLiteral_maybe

-- | Detect a boxed natural literal in the runtime part of a retained operand.
containsRetainedNaturalLiteral :: CoreExpr -> Bool
containsRetainedNaturalLiteral = containsRetainedLiteral boxedNaturalLiteral_maybe

containsRetainedLiteral :: (CoreExpr -> Maybe a) -> CoreExpr -> Bool
containsRetainedLiteral literal = go
  where
    go expr | Just _ <- literal expr = True
    go (App fun arg) = go fun || go arg
    go (Lam _ body)  = go body
    go (Tick _ body) = go body
    go (Cast body _) = go body
    go _             = False

{- Note [Boxed character literal indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained character literal has the ordinary runtime form C# (LitChar c).
Recover the existing DataKinds CharTyLit from that exact wired-in worker
application. Keep LitChar at its existing Char# field type. The index
belongs to the boxed Char. To rebuild the literal, get the single
constructor of the literal's kind, which is the wired-in Char type.

The same boxed form can be a leaf of a retained constructor tree. Use the
inverse mapping when substituting an index. CorePrep can name the boxed
literal with ordinary alias evidence because the boxed value is already
in weak head normal form. The alias case leaves other constructor fields
lazy.
-}

-- | Read a saturated indexed GADT application in wrapper or worker form.
-- The worker must use reflexive nominal evidence from the wrapper.
splitNativeIndexedConApp :: CoreExpr -> Maybe (DataCon, [Type], [CoreExpr])
splitNativeIndexedConApp expr = case collectArgs expr of
  (Var builder, args)
    | Just con <- isDataConWrapId_maybe builder
    , let (type_args, fields) = splitAt (length (dataConUserTyVars con)) args
    -> do { tys <- traverse type_arg type_args
          ; (_, domains) <- nativeIndexedConArgs con tys
          ; guard (fields `equalLength` domains)
          ; return (con, tys, fields) }
    | Just con <- isDataConWorkId_maybe builder
    , Just (exs, _, _) <- nativeIndexedOperandSignature_maybe con
    -> do { let binders = dataConUnivTyVars con ++ exs
                (type_args, _) = splitAt (length binders) args
          ; tys <- traverse type_arg type_args
          ; guard (binders `equalLength` tys)
          ; let choices = zip binders tys
          ; user_tys <- traverse (`lookup` choices) (dataConUserTyVars con)
          ; (prefix, domains) <- nativeIndexedConArgs con user_tys
          ; let (actual, fields) = splitAt (length prefix) args
          ; guard (actual `equalLength` prefix && and (zipWith sameNativeConPrefixArg actual prefix))
          ; guard (fields `equalLength` domains)
          ; return (con, user_tys, fields) }
  _ -> Nothing
  where
    type_arg (Type ty) = Just ty
    type_arg _ = Nothing

-- | Compare a worker argument with the checked wrapper's erased prefix.
sameNativeConPrefixArg :: CoreExpr -> CoreExpr -> Bool
sameNativeConPrefixArg (Type a) (Type b) = a `eqType` b
sameNativeConPrefixArg (Coercion co) (Coercion expected)
  = coercionRole co == Nominal && isReflCo co &&
    coercionLKind co `eqType` coercionLKind expected &&
    coercionRKind co `eqType` coercionRKind expected
sameNativeConPrefixArg _ _ = False

-- | Read a saturated retained late-evidence constructor application in wrapper
-- or worker form, preserving interleaved post-field equality coercions and
-- trailing EqSpec coercions.
splitNativeRetainedConApp
  :: CoreExpr
  -> Maybe (DataCon, [Type], [Either Coercion CoreExpr], Maybe ([Type], [Coercion]))
splitNativeRetainedConApp expr = case collectArgs expr of
  (Var builder, args)
    | Just con <- isDataConWrapId_maybe builder
    , isNativeIndexedRetainedCon con, dataConHasLateEvidence con
    , let user_tvs = dataConUserTyVars con
          (type_args, rest) = splitAt (length user_tvs) args
    -> do { user_tys <- traverse type_arg type_args
          ; guard (user_tys `equalLength` user_tvs)
          ; guard (and [typeKind ty `eqType` substTyWith user_tvs user_tys (tyVarKind tv)
                       | (tv, ty) <- zip user_tvs user_tys])
          ; body_args <- split_body con rest
          ; return (con, user_tys, body_args, Nothing) }
    | Just con <- isDataConWorkId_maybe builder
    , isNativeIndexedRetainedCon con, dataConHasLateEvidence con
    , let (univs, _, specs, _, fields, _) = dataConFullSig con
          tele = dataConTeleBndrs con
          (type_args, rest) = splitAt (length univs) args
          (body_raw, eq_raw) = splitAt (length fields + length tele) rest
    -> do { univ_tys <- traverse type_arg type_args
          ; guard (univ_tys `equalLength` univs)
          ; let user_tvs = dataConUserTyVars con
          ; user_tys <- traverse (`lookup` zip univs univ_tys) user_tvs
          ; guard (and [typeKind ty `eqType` substTyWith user_tvs user_tys (tyVarKind tv)
                       | (tv, ty) <- zip user_tvs user_tys])
          ; body_args <- split_body con body_raw
          ; eq_cos <- traverse co_arg eq_raw
          ; guard (eq_cos `equalLength` specs)
          ; return (con, user_tys, body_args, Just (univ_tys, eq_cos)) }
  _ -> Nothing
  where
    type_arg (Type ty) = Just ty
    type_arg _         = Nothing

    co_arg (Coercion co) = Just co
    co_arg _             = Nothing

    split_body con = go 0 (dataConTeleBndrs con) (dataConOrigArgTys con)
      where
        go pos (ConTeleBndr after _ _ : tl) fs (Coercion co : rest)
          | after <= pos = (Left co :) <$> go pos tl fs rest
        go pos tl (_ : fs) (arg : rest)
          | not (isTyCoArg arg) = (Right arg :) <$> go (pos + 1) tl fs rest
        go _ [] [] [] = Just []
        go _ _  _  _  = Nothing

-- | Check the erased arguments and value indices in the promoted telescope.
nativeIndexedPromotedCon_maybe :: DataCon -> [Type] -> [Type] -> Maybe Type
nativeIndexedPromotedCon_maybe con tys fields
  | isNativeIndexedRetainedCon con, dataConHasLateEvidence con = do
      let user_vars = dataConUserTyVars con
      guard (tys `equalLength` user_vars)
      guard (and [typeKind ty `eqType` substTyWith user_vars tys (tyVarKind tv)
                 | (tv, ty) <- zip user_vars tys])
      field_indices <- check_retained_body 0 (dataConTeleBndrs con) (dataConOrigArgTys con) fields
      let field_pairs = [ (b, idx)
                        | (Just b, idx) <- zip (dataConRepArgBinders con) field_indices ]
          promoted = promoteDataCon con
          all_args = promotedDataConMatchabilityArgs con ++ tys ++ fields
      result <- foldM apply (tyConKind promoted) all_args
      let expected_res = instRetainedFieldType field_pairs
                           (substTyWith user_vars tys (dataConOrigResTy con))
      guard (sameNativeIndexDomain result expected_res)
      return (mkTyConApp promoted all_args)
  | otherwise = do
      (_, domains) <- nativeIndexedConArgs con tys
      guard (fields `equalLength` domains)
      guard (all (isNativeOpaqueValueType . typeKind) fields)
      guard (not (null (dataConRepArgBinders con))
             || and (zipWith sameNativeIndexDomain (map typeKind fields) domains))
      let promoted = promoteDataCon con
          user_vars = dataConUserTyVars con
          all_args = promotedDataConMatchabilityArgs con ++ tys ++ fields
      result <- foldM apply (tyConKind promoted) all_args
      guard (sameNativeIndexDomain result (substTyWith user_vars tys (dataConOrigResTy con)))
      return (mkTyConApp promoted all_args)
  where
    apply kind arg = do
      (_, binder, _) <- splitPiTy_maybe kind
      guard (typeKind arg `eqType` piTyBinderType binder)
      return (piResultTy kind arg)

    check_retained_body pos (ConTeleBndr after _ _ : tl) fs (arg : rest)
      | after <= pos
      , Just co <- isCoercionTy_maybe arg
      , coercionRole co == Nominal
      = check_retained_body pos tl fs rest
    check_retained_body pos tl (_ : fs) (arg : rest)
      | not (isCoercionTy arg)
      , isNativeOpaqueValueType (typeKind arg)
      = (arg :) <$> check_retained_body (pos + 1) tl fs rest
    check_retained_body _ [] [] [] = Just []
    check_retained_body _ _  _  _  = Nothing

-- | Check the indexed GADT shapes that can be reified as retained operands.
nativeIndexedOperandSpec_maybe :: DataCon -> Maybe EqSpec
nativeIndexedOperandSpec_maybe con = do
  guard (not (isNativeIndexedDiagonalCon con))
  [spec] <- nativeIndexedGadtSpecs_maybe con
  case (dataConExTyCoVars con, dataConOrigArgTys con) of
    ([], []) -> Just spec
    ([predecessor], fields)
      | fields `lengthIs` 1 || fields `lengthIs` 2
      , TyConApp successor [arg] <- coreFullView (eqSpecType spec)
      , Just _ <- isPromotedDataCon_maybe successor
      , getTyVar_maybe arg == Just predecessor
      -> Just spec
    _ -> Nothing

-- | Detect indexed operands that use the published interface capability.
containsIndexedConOperand :: CoreExpr -> Bool
containsIndexedConOperand = containsIndexedOperand (isJust . nativeIndexedOperandSpec_maybe)

-- | Detect additional indexed operands that require the general interface capability.
containsGeneralIndexedConOperand :: CoreExpr -> Bool
containsGeneralIndexedConOperand = containsIndexedOperand general
  where
    general con = isJust (nativeIndexedOperandSignature_maybe con) &&
                  not (isJust (nativeIndexedOperandSpec_maybe con))

-- | Detect data family constructors in a retained operand for interface encoding.
containsRetainedDataFamilyConOperand :: CoreExpr -> Bool
containsRetainedDataFamilyConOperand = containsIndexedOperand isNativeDataFamilyCon

-- | Test the origin of a constructor before checking its operand shape.
isNativeDataFamilyCon :: DataCon -> Bool
isNativeDataFamilyCon = isJust . tyConDataFamCoercion_maybe . dataConTyCon

-- | Find a constructor head in the runtime part of an operand tree.
containsIndexedOperand :: (DataCon -> Bool) -> CoreExpr -> Bool
containsIndexedOperand accepts = go
  where
    go e
      | Just (con, _, _, fields) <- splitNativeFamilyConApp e
      = accepts con || any go fields
    go (Var v)
      | Just con <- isDataConWorkId_maybe v = accepts con
      | Just con <- isDataConWrapId_maybe v = accepts con
    go (App fun arg) = go fun || go arg
    go (Lam _ body)  = go body
    go (Tick _ body) = go body
    go (Cast body _) = go body
    go _             = False

{- Note [Indexed GADT constructor operands]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained application must substitute the actual operand into its result
type. For a GADT constructor, use the source wrapper's erased arguments
and the promoted telescope. The ordinary result can determine the erased
arguments. For example, Vec a (S n) determines a and n for VCons. Only the
promoted successor in that exact result permits this step.

The simplifier can expose the wrapper's worker. Read its erased universals,
existentials and nominal EqSpec operands in their Core order. Require the
reflexive proofs generated by the ordinary wrapper. Recover the promoted
arguments in the user order. The checked decoder preserves the original
builder and evidence when substituting into fields. The inverse promotion
path can rebuild the worker from those source arguments. A vanilla
constructor has no EqSpec. Rebuild its worker from the universal type
arguments and the fields. A GADT operand can contain either kind of
constructor, so apply the same distinction recursively to every field.
Check each field's kind in the promoted telescope. Casts around the constructor use the
separate nominal index conversion rule. This adds neither an inverse for
families nor equality between independent operands of the same width.

An indexed operand can stay in the application until STG erases its index.
Inside a strict case, CorePrep may still need to name a constructor field
with the same checked DEFAULT alias as for a structural constructor.
Core Lint and the interface reader admit the opaque binder for a checked
GADT application. That application has a known WHNF. The alias case
does not force its fields.

The published operand shape has a single EqSpec. Only that shape has
domain-driven argument inference. The general worker representation
supports multiple EqSpecs and a different order of source binders.
Use the separate interface capability when an operand needs this
representation.

Inlining a retained argument can also replace the scrutinee of an indexed
case. Recompute the left endpoint from the checked expression. The actual
ordinary alternative still determines the right endpoint.
-}

-- | Detect extra proof slots on ordinary algebraic alternatives.
-- Core Lint checks their instantiated domain, count, scope and nominal type.
isNativeIndexAlt :: Alt b -> Bool
isNativeIndexAlt (Alt (DataAlt con) args _) =
  isNativeIndexDataAlt con args
  || isNativeIndexedDataAlt con args
  || isStrictRetainedRecordDataAlt con args
isNativeIndexAlt _ = False

-- | Recognize the trailing witness-projection proof slots on an alternative of
-- a strict or unpacked retained record constructor.
-- See Note [Unpacked ordinary fields in retained constructors] in GHC.Core.DataCon.
isStrictRetainedRecordDataAlt :: DataCon -> [b] -> Bool
isStrictRetainedRecordDataAlt con args
  | dataConInStrictRetainedRecord con
  , let n_witnesses = count isJust (dataConRepArgBinders con)
  , n_witnesses > 0
  , length args == dataConRepArity con + n_witnesses
  = True
  | otherwise = False

-- | Validate that @fam@ is a closed witness-projection family for witness
-- field @witness_lbl@ of @tc@: every constructor @con@ of @tc@ has a branch
-- mapping @fam ty_args ('con ty_args f_0 ... f_{m-1}) = f_idx@ where @idx@ is
-- the source field position of @witness_lbl@ in @con@.
-- See Note [Unpacked ordinary fields in retained constructors] in GHC.Core.DataCon.
isValidRetainedRecordWitnessFamily :: TyCon -> TyCon -> FieldLabelString -> Bool
isValidRetainedRecordWitnessFamily fam tc witness_lbl
  | isStrictRetainedRecordTyCon tc
  , Just ax <- closedFamilyTyConCoAxiom_maybe fam
  , let branches = fromBranches (coAxiomBranches ax)
        cons = tyConDataCons tc
        univ_arity = tyConArity tc
  , branches `equalLength` cons
  , Just matched <- traverse (check_branch univ_arity) branches
  = mkUniqSet matched == mkUniqSet cons
  | otherwise = False
  where
    check_branch univ_arity branch
      | null (coAxBranchCoVars branch)
      , let tvs = coAxBranchTyVars branch
            lhs = coAxBranchLHS branch
            rhs = coAxBranchRHS branch
      , length lhs == univ_arity + 1
      , (lhs_params, [pat_ty]) <- splitAt univ_arity lhs
      , (param_tvs, field_tvs) <- splitAt univ_arity tvs
      , eqTypes lhs_params (mkTyVarTys param_tvs)
      , TyConApp prom_tc prom_args <- pat_ty
      , Just con <- isPromotedDataCon_maybe prom_tc
      , dataConTyCon con == tc
      , Just rest_args <- stripPromotedDataConMatchabilityArgs con prom_args
      , (con_params, field_pats) <- splitAt univ_arity rest_args
      , eqTypes con_params (mkTyVarTys param_tvs)
      , eqTypes field_pats (mkTyVarTys field_tvs)
      , length field_tvs == dataConSourceArity con
      , Just src_idx <- elemIndex witness_lbl (map flLabel (dataConFieldLabels con))
      , Just w_tv <- listToMaybe (drop src_idx field_tvs)
      , rhs `eqType` mkTyVarTy w_tv
      = Just con
      | otherwise = Nothing

-- | Recognize the proof slot from a constructor and its serialized binder names.
isNativeIndexDataAlt :: DataCon -> [b] -> Bool
isNativeIndexDataAlt con args
  | length args > dataConRepArity con
  , isVanillaAlgTyCon (dataConTyCon con)
  , isBoxedDataTyCon (dataConTyCon con)
  , null (dataConRepArgBinders con) || dataConHasPromotedRetained con
  , not (dataConInStrictRetainedRecord con)
  , (_, [], [], [], _, _) <- dataConFullSig con
  , not (isNativeIndexedGadtCon con)
  = True
  | otherwise = False

-- | Detect the extra proof after the ordinary GADT alternative binders.
isNativeIndexedDataAlt :: DataCon -> [b] -> Bool
isNativeIndexedDataAlt con = isJust . splitNativeIndexedDataAlt con

-- | Split the last proof binder from the ordinary GADT alternative binders.
splitNativeIndexedDataAlt :: DataCon -> [b] -> Maybe ([b], b)
splitNativeIndexedDataAlt con args
  | let arity = length (dataConExTyCoVars con) + dataConRepArity con
  , (ordinary, [proof]) <- splitAt arity args
  , isNativeIndexedGadtCon con
  = Just (ordinary, proof)
  | otherwise = Nothing

-- | Check the ordinary GADT constructor shape supported by indexed evidence.
isNativeIndexedGadtCon :: DataCon -> Bool
isNativeIndexedGadtCon = isJust . nativeIndexedGadtSpecs_maybe

-- | Test whether a type is an indexed GADT domain whose constructors
-- all satisfy 'isNativeIndexedGadtCon'. A domain with a retained constructor
-- does not qualify. See Note [Opaque evidence for retained constructors] in
-- GHC.Core.DataCon.
isNativeIndexedGadtFieldDomain :: Type -> Bool
isNativeIndexedGadtFieldDomain ty
  | isNativeIndexedFieldDomain ty
  , TyConApp tc _ <- coreFullView ty
  , let cons = tyConDataCons tc
  = all (null . dataConRepArgBinders) cons && all isNativeIndexedGadtCon cons
  | otherwise = False

-- | Check the domain of a retained constructor field, enforcing
-- 'isNativeIndexedGadtCon' for indexed GADT domains.
-- See Note [Newtype domains for retained binders].
isNativeRetainedGadtFieldType :: Type -> Bool
isNativeRetainedGadtFieldType ty
  = isNativeRetainedFieldType ty
    && (not (isNativeIndexedFieldDomain ty)
        || isNativeIndexType ty
        || isNativeIndexedGadtFieldDomain ty)

{- Note [Newtype domains for retained binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained binder or retained constructor field can have a lifted vanilla
newtype domain:

  newtype Wrap = MkWrap Nat
  data Box where
    MkBox :: foreach (w :: Wrap) -> Proxy w -> Box
  f :: foreach (w :: Wrap) -> Proxy w -> Int

Key invariants preserve soundness and laziness:

* Representation and CorePrep: at runtime a newtype constructor application
  @MkWrap x@ is a representation cast @Cast x (Sym NTCo:Wrap)@. A cast around
  a variable is trivial ('exprIsTrivial'), so 'nameNativeIndexArg' names only
  the inner field and wraps the resulting atom in the same cast without
  inserting an extra strict case.

* Representational coercion isolation: 'CastTy', 'DepFunCo', and
  'nativeIndexCastCo_maybe' accept only nominal coercions. Forward newtype
  unwrapping (@NTCo@) and cross-newtype @coerce@ are rejected by
  'splitNativeNewtypeConApp' and by source retained-argument checking.

* Laziness and strict pattern refinement: a Haskell newtype pattern @MkWrap n@
  is irrefutable and does not evaluate the scrutinee. Unbanged @MkWrap n@
  therefore does not introduce a nominal equality @w ~# 'MkWrap n@. Two strict
  pattern forms refine the index while preserving Haskell evaluation order:
  1. Matching an inner algebraic constructor under one or more newtypes, such
     as @MkWrap Zero@ or @MkWrap (Succ k)@. The proof attaches to the inner
     @DataAlt@ inside @Case (Cast scrut NTCo)@, giving @w ~# 'MkWrap ('Succ k)@.
  2. Matching a single variable under an explicit bang or @-XStrict@, such as
     @!(MkWrap n)@ or @MkWrap !n@. 'matchNewtypeCon' emits a strict
     @Case (Cast scrut NTCo) n [Alt DEFAULT [cv] rhs]@ with
     @cv :: 'MkWrap n ~# w@.
  Core Lint and interface loading reconstruct both proof forms by peeling the
  forward @NTCo@ chain with 'peelNewtypeUnwrapCast', requiring no @.hi@ format
  changes. 'mapRetainedCastCo' and 'mapRetainedCastCoM' keep a preceding nominal
  index cast ('SubCo') separate from trailing forward @NTCo@ casts during
  coercion optimisation so @optCoercion@ does not fuse @SubCo ; NTCo@ into a
  representational newtype axiom application. When simplification cancels
  @Sym NTCo ; NTCo@ on a proof-bearing case scrutinee, 'peelCancelledNewtypeEq'
  and 'liftPromotedNewtypeCo' rewrite the branch proof to the unwrapped
  scrutinee.

* Structural index separation: 'isNativeClosedIndexType' stays restricted to
  boxed data types so logical induction (%L) and proof generation keep their
  'DataAlt' invariant. Non-root acyclic lifted newtype fields are admitted in
  structural mode ('nativeIndexTypeWith' with @structural_fields = True@) so
  datatypes such as @data Pair = MkPair Wrap Nat@ support nested refinement.
  Root newtypes use 'isNativeNewtypeDomain', 'isNativeClosedNewtypeDomain',
  and 'nativeNewtypeConTyArgs'.
-}

-- | Identify the ordinary siblings that need the indexed proof representation.
isNativeIndexedOrdinaryCon :: DataCon -> Bool
isNativeIndexedOrdinaryCon con
  | (_, [], [], [], _, _) <- dataConFullSig con = isNativeIndexedGadtCon con
  | otherwise = False

-- | Separate the ordinary GADT equalities (and any post-field equality
-- coercions of a retained constructor) from the virtual branch proof.
-- Reject empty evidence lists and lists whose shape or CoVar binders cannot
-- hold the trailing proof before inspecting the constructor family.
-- See Note [Native indexed branch evidence].
splitNativeIndexedPatternEvidence :: DataCon -> [Var] -> Maybe ([Var], Var)
splitNativeIndexedPatternEvidence _ [] = Nothing
splitNativeIndexedPatternEvidence con dicts
  | (_, _, specs, [], _, _) <- dataConFullSig con
  , let tele = dataConTeleBndrs con
  , all (isCoVar . ctb_var) tele
  , (eqs, [proof]) <- splitAt (length tele + length specs) dicts
  , isCoVar proof
  , all isCoVar eqs
  , isJust (nativeIndexedGadtSpecs_maybe con)
  = Just (eqs, proof)
  | otherwise = Nothing

-- | Reconstruct the promoted constructor from the ordinary alternative binders.
-- See Note [Native indexed branch evidence] and
-- Note [Opaque evidence for retained constructors] in GHC.Core.DataCon.
nativeIndexedCon_maybe :: Type -> DataCon -> [Var] -> Maybe Type
nativeIndexedCon_maybe domain con binders
  | TyConApp tc args <- coreFullView domain
  , tc == dataConTyCon con
  , (univs, exs, specs, [], orig_args, _) <- dataConFullSig con
  , let tele = dataConTeleBndrs con
        (existentials, remaining) = splitAtList exs binders
  , univs `equalLength` args, exs `equalLength` existentials
  , all isTyVar existentials
  , isJust (nativeIndexedGadtSpecs_maybe con)
  , isNativeOpaqueValueType domain
  , Just (equalities, fields, body_args) <-
      if dataConHasLateEvidence con
      then do
        let (interleaved, eqs) = splitAt (length orig_args + length tele) remaining
        (fs, bargs) <- uninterleave 0 tele interleaved
        return (eqs, fs, bargs)
      else do
        let (eqs, fs) = splitAtList specs remaining
        guard (all isNativeOpaqueValueId fs)
        return (eqs, fs, map TermVarTy fs)
  , specs `equalLength` equalities
  , fields `equalLength` orig_args
  , all isCoVar equalities
  , let params = zip univs args
        substitution = params ++ zip exs (mkTyVarTys existentials)
        field_pairs = [ (template, TermVarTy actual)
                      | (Just template, actual) <- zip (dataConRepArgBinders con) fields ]
        instantiate ty = instRetainedFieldType field_pairs $
                         substTyWith (map fst substitution) (map snd substitution) ty
  , all (\tv -> all (not . anyFreeVarsOfType (== tv) . varType) (univs ++ exs))
        (map eqSpecTyVar specs)
  , and (zipWith (\tv actual -> instantiate (varType tv) `eqType` varType actual) exs existentials)
  , Just con_args <- traverse (`lookup` substitution) (dataConUserTyVars con)
  , Just refinements <- traverse (check_equality params instantiate) (zip specs equalities)
    -- Walk the binders of the promoted constructor. Each field binder takes
    -- the actual field (and each telescope CoVar takes its CoercionTy), so a
    -- later binder sees the actual earlier fields and equalities.
    -- See Note [Opaque evidence for retained constructors] in GHC.Core.DataCon.
  , let promoted = promoteDataCon con
        promoted_args = promotedDataConMatchabilityArgs con ++ con_args ++ body_args
  , Just con_kind <- foldM apply_binder (tyConKind promoted) promoted_args
  , let constructor = mkTyConApp promoted promoted_args
        param_cos = [fromMaybe (mkNomReflCo ty) (lookup tv refinements) | (tv, ty) <- params]
  , Just (expected_dom, kind_co) <- case tyConDataFamInstSig_maybe tc of
      Just (fam_tc, fam_pats, fam_ax)
        | let rep_tvs = tyConTyVars tc
        , rep_tvs `equalLength` param_cos ->
          let fam_ty = coercionLKind (mkUnbranchedAxInstCo Representational fam_ax args [])
              co = liftCoSubstWith Nominal rep_tvs param_cos (mkTyConApp fam_tc fam_pats)
          in Just (fam_ty, co)
        | otherwise -> Nothing
      Nothing -> Just (domain, mkTyConAppCo Nominal tc param_cos)
  , coercionLKind kind_co `eqType` expected_dom
  , coercionRKind kind_co `eqType` con_kind
  = Just (mkCastTy constructor (mkSymCo kind_co))
  | otherwise = Nothing
  where
    uninterleave pos (ConTeleBndr after _ _ : tl) (b : bs)
      | after == pos = do
          guard (isCoVar b)
          (fs, args) <- uninterleave pos tl bs
          return (fs, mkCoercionTy (mkCoVarCo b) : args)
    uninterleave pos tl (b : bs) = do
      guard (isNativeOpaqueValueId b)
      (fs, args) <- uninterleave (pos + 1) tl bs
      return (b : fs, TermVarTy b : args)
    uninterleave _ [] [] = Just ([], [])
    uninterleave _ _  _  = Nothing

    apply_binder kind arg = do
      (_, binder, _) <- splitPiTy_maybe kind
      guard (typeKind arg `eqType` piTyBinderType binder)
      return (piResultTy kind arg)

    check_equality params instantiate (spec, equality)
      | let refined = eqSpecTyVar spec
      , Just actual <- lookup refined params
      , isCoVar equality
      , let co = mkCoVarCo equality
      , coercionRole co == Nominal
      , coercionLKind co `eqType` actual
      , coercionRKind co `eqType` instantiate (eqSpecType spec)
      = Just (refined, co)
      | otherwise = Nothing

nativeIndexedGadtSpecs_maybe :: DataCon -> Maybe [EqSpec]
nativeIndexedGadtSpecs_maybe = dataConNativeIndexedGadtSpecs

{- Note [Native indexed branch evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A VCons alternative binds the existential m, the nominal co :: n ~# S m,
and the actual head and tail fields. Use the constructor's user argument
order to form the promoted constructor at Vec a (S m). Lift co through
Vec and cast the constructor back to the scrutinee kind Vec a n. A final
CoVar proves that the actual scrutinee is that constructor.

A constructor can also refine two or more universal indices at once, such as
TNil :: Thin Zero Zero or TKeep :: Thin m n -> Thin (Succ m) (Succ n). Each
EqSpec must be homogeneous, and no refined universal can occur in the kind of
any universal or existential binder. Lift every bound nominal EqSpec coercion
through the type constructor to build the single kind cast back to the
scrutinee domain.

Scope the ordinary binders before the virtual proof. Core Lint derives
both endpoints from the strict case and the exact ordinary binders.
Only lifted fields with their original boxed representation enter the
proof. The scrutinee is unrestricted. A field with multiplicity One in
the constructor becomes Many at that case multiplicity. CoreToStg removes the last proof binder. The case still
forces the scrutinee. It does not force the fields.

GHC.Tc.Gen.Pat keeps the ordinary equality in the GADT implication.
GHC.Tc.Gen.Match transports the expected result through the virtual
proof and casts the branch result back. Coverage uses the ordinary
GADT evidence. It does not treat the virtual proof as a constraint
on which constructors can match.

An indexed branch can bind erased arguments without binding any fields.
For FZ :: Fin (S n), the ordinary alternative binds n and the nominal
equality with S n. Form the promoted FZ at that n. The proof identifies
the matched value at the scrutinee kind and adds no runtime argument.

A nullary constructor can also refine one universal to another.
Refl refines the right endpoint to the left endpoint. Use the nominal
equality from the actual alternative to cast the promoted constructor
to the scrutinee kind. The case forces the equality proof itself.
Use a distinct interface feature for such alternatives. An older
reader cannot reconstruct the dependent case proof. Keep diagonal branches
out of the older simple indexed operand test. The general indexed operand
form already supports a constructed diagonal value, and a diagonal sibling
such as CHole :: UCtx n n also makes ordinary siblings such as
CLam :: UCtx m (Succ n) -> UCtx m n eligible for ordinary branch evidence
and promoted retained field indices.

An ordinary constructor can be a sibling of an eligible GADT constructor.
For example, Mu :: Term (Ext g a) a -> Term g a has no EqSpec or
existential arguments. Its branch still identifies the retained scrutinee
with Mu applied to the actual field. The kind conversion is reflexive.
Use the indexed representation for these mixed alternatives. Keep this
case disjoint from isNativeIndexDataAlt, which serves structural domains.

A datatype with a nonuniform recursive field can lack a structural
schema even when every constructor has an ordinary result. For example,
ULam :: UTerm (S n) -> UTerm n changes the field's parameter. Use the
indexed representation with an empty equality telescope. Instantiate the
field types at the scrutinee's parameters and check the exact field Ids.
The kind conversion is reflexive. Select this representation from the
declaration at its abstract parameters. A concrete instance can still
have a structural schema, as in Swap Bool Bool for a field Swap b a.
Accept an older structural proof tag at such an instance only after
checking the instantiated schema. Restrict the new path to ordinary
constructors without wrappers. Their
fields have the boxed representation of the declared field types.

Agda's indexed constructor split refines the indices and binds the
constructor fields in the branch context; see Weirich et al. (ICFP 2017) and
Cockx and Abel (ICFP 2018). The GHC case keeps Haskell's demand on the scrutinee.

Inlining can replace the scrutinee with a package payload cast from its
generated family type to Vec a n. exprToNativeIndex checks the nominal
coercion and returns the casted index. Use that whole index on the left
of the branch equality. The cast's endpoints alone do not identify the
value. See Note [Nominal native index casts].

For App :: Term g (TArr a b) -> Term g a -> Term g b, the alternative
binds the existential a and the two fields. Its result has the original
scrutinee kind, so no EqSpec or kind transport is necessary. Recover the
constructor index from the same existential and actual fields. The
existential distinguishes this shape from an ordinary structural case.

Inlining can also expose a checked indexed constructor as the scrutinee.
For example, the proof in a VNil alternative has the promoted VNil on the
left when the case scrutinizes the VNil worker. Check the original index
and reconstruct the right endpoint from the alternative binders in Lint
and when reading an interface.
-}

-- | Detect proof binders on a DEFAULT alternative, including malformed proofs.
-- Core Lint checks their count, scope, and exact nominal equality type.
isNativeIndexAliasAlt :: CoreAlt -> Bool
isNativeIndexAliasAlt (Alt DEFAULT args _) = any isCoVar args
isNativeIndexAliasAlt _ = False

-- | Check the binder of an alias for a supported runtime index.
-- See Notes [Indexed GADT constructor operands] and [Boxed character literal indices].
isNativeIndexAliasBinder :: CoreExpr -> Id -> Bool
isNativeIndexAliasBinder expr binder =
  isManyTy (idMult binder)
    && (isNativeIndexId binder
        || isNativeNewtypeId binder
        || (isNativeOpaqueValueId binder
            && (isJust (exprToNativeCaseIndex expr)
                || let (wrappers, inner) = peelNewtypeUnwrapCast expr
                   in not (null wrappers) && isJust (exprToNativeCaseIndex inner))))

-- | Convert a Boolean argument through the restricted frontend index language.
exprToBoolIndex :: CoreExpr -> Maybe Type
exprToBoolIndex expr
  | Just index <- exprToNativeIndex expr
  , TyConApp tc [] <- coreFullView (typeKind index)
  , tc `hasKey` boolTyConKey
  = Just index
  | otherwise = Nothing

-- | Convert a binder into its variable, type, or coercion expression.
varToCoreExpr :: CoreBndr -> Expr b
varToCoreExpr v | isTyVar v = Type (mkTyVarTy v)
                | isCoVar v = Coercion (mkCoVarCo v)
                | otherwise = assert (isId v) $ Var v

varsToCoreExprs :: [CoreBndr] -> [Expr b]
varsToCoreExprs vs = map varToCoreExpr vs

{-
************************************************************************
*                                                                      *
   Getting a result type
*                                                                      *
************************************************************************

These are defined here to avoid a module loop between GHC.Core.Utils and GHC.Core.FVs

-}

-- | If the expression is a 'Type', converts. Otherwise,
-- panics. NB: This does /not/ convert 'Coercion' to 'CoercionTy'.
exprToType :: CoreExpr -> Type
exprToType (Type ty)     = ty
exprToType _bad          = pprPanic "exprToType" empty

{-
************************************************************************
*                                                                      *
\subsection{Simple access functions}
*                                                                      *
************************************************************************
-}

-- | Extract every variable by this group
bindersOf  :: Bind b -> [b]
-- If you edit this function, you may need to update the GHC formalism
-- See Note [GHC Formalism] in GHC.Core.Lint
bindersOf (NonRec binder _) = [binder]
bindersOf (Rec pairs)       = [binder | (binder, _) <- pairs]

-- | 'bindersOf' applied to a list of binding groups
bindersOfBinds :: [Bind b] -> [b]
bindersOfBinds binds = foldr ((++) . bindersOf) [] binds

-- We inline this to avoid unknown function calls.
{-# INLINE foldBindersOfBindStrict #-}
foldBindersOfBindStrict :: (a -> b -> a) -> a -> Bind b -> a
foldBindersOfBindStrict f
  = \z bind -> case bind of
      NonRec b _rhs -> f z b
      Rec pairs -> foldl' f z $ map fst pairs

{-# INLINE foldBindersOfBindsStrict #-}
foldBindersOfBindsStrict :: (a -> b -> a) -> a -> [Bind b] -> a
foldBindersOfBindsStrict f = \z binds -> foldl' fold_bind z binds
  where
    fold_bind = (foldBindersOfBindStrict f)


rhssOfBind :: Bind b -> [Expr b]
rhssOfBind (NonRec _ rhs) = [rhs]
rhssOfBind (Rec pairs)    = [rhs | (_,rhs) <- pairs]

rhssOfBinds :: [Bind b] -> [Expr b]
rhssOfBinds []             = []
rhssOfBinds (NonRec _ rhs : bs) = rhs : rhssOfBinds bs
rhssOfBinds (Rec pairs    : bs) = map snd pairs ++ rhssOfBinds bs

rhssOfAlts :: [Alt b] -> [Expr b]
rhssOfAlts alts = [e | Alt _ _ e <- alts]

-- | Collapse all the bindings in the supplied groups into a single
-- list of lhs\/rhs pairs suitable for binding in a 'Rec' binding group
flattenBinds :: [Bind b] -> [(b, Expr b)]
flattenBinds (NonRec b r : binds) = (b,r) : flattenBinds binds
flattenBinds (Rec prs1   : binds) = prs1 ++ flattenBinds binds
flattenBinds []                   = []

-- | We often want to strip off leading lambdas before getting down to
-- business. Variants are 'collectTyBinders', 'collectValBinders',
-- and 'collectTyAndValBinders'
collectBinders         :: Expr b   -> ([b],     Expr b)
collectTyBinders       :: CoreExpr -> ([TyVar], CoreExpr)
collectValBinders      :: CoreExpr -> ([Id],    CoreExpr)
collectTyAndValBinders :: CoreExpr -> ([TyVar], [Id], CoreExpr)

-- | Strip off exactly N leading lambdas (type or value).
-- Good for use with join points.
-- Panic if there aren't enough
collectNBinders :: JoinArity -> Expr b -> ([b], Expr b)

collectBinders expr
  = go [] expr
  where
    go bs (Lam b e) = go (b:bs) e
    go bs e          = (reverse bs, e)

collectTyBinders expr
  = go [] expr
  where
    go tvs (Lam b e) | isTyVar b = go (b:tvs) e
    go tvs e                     = (reverse tvs, e)

collectValBinders expr
  = go [] expr
  where
    go ids (Lam b e) | isId b = go (b:ids) e
    go ids body               = (reverse ids, body)

collectTyAndValBinders expr
  = (tvs, ids, body)
  where
    (tvs, body1) = collectTyBinders expr
    (ids, body)  = collectValBinders body1

collectNBinders orig_n orig_expr
  = go orig_n [] orig_expr
  where
    go 0 bs expr      = (reverse bs, expr)
    go n bs (Lam b e) = go (n-1) (b:bs) e
    go _ _  _         = pprPanic "collectNBinders" $ int orig_n

-- | Strip off exactly N leading value lambdas
-- returning all the binders found up to that point
-- Return Nothing if there aren't enough
collectNValBinders_maybe :: Arity -> CoreExpr -> Maybe ([Var], CoreExpr)
collectNValBinders_maybe orig_n orig_expr
  = go orig_n [] orig_expr
  where
    go 0 bs expr      = Just (reverse bs, expr)
    go n bs (Lam b e) | isId b    = go (n-1) (b:bs) e
                      | otherwise = go n     (b:bs) e
    go _ _  _         = Nothing

-- | Takes a nested application expression and returns the function
-- being applied and the arguments to which it is applied
collectArgs :: Expr b -> (Expr b, [Arg b])
collectArgs expr
  = go expr []
  where
    go (App f a) as = go f (a:as)
    go e         as = (e, as)

-- | Takes a nested application expression and returns the function
-- being applied and the arguments to which it is applied
collectValArgs :: Expr b -> (Expr b, [Arg b])
collectValArgs expr
  = go expr []
  where
    go (App f a) as
      | isValArg a  = go f (a:as)
      | otherwise   = go f as
    go e         as = (e, as)

-- | Takes a nested application expression and returns the function
-- being applied. Looking through casts and ticks to find it.
collectFunSimple :: Expr b -> Expr b
collectFunSimple expr
  = go expr
  where
    go expr' =
      case expr' of
        App f _a    -> go f
        Tick _t e   -> go e
        Cast e _co  -> go e
        e           -> e

-- | fmap on the body of a lambda.
--   wrapLamBody f (\x -> body) == (\x -> f body)
wrapLamBody :: (CoreExpr -> CoreExpr) -> CoreExpr -> CoreExpr
wrapLamBody f expr = go expr
  where
  go (Lam v body) = Lam v $ go body
  go expr = f expr

-- | Attempt to remove the last N arguments of a function call.
-- Strip off any ticks or coercions encountered along the way and any
-- at the end.
stripNArgs :: Word -> Expr a -> Maybe (Expr a)
stripNArgs !n (Tick _ e) = stripNArgs n e
stripNArgs n (Cast f _) = stripNArgs n f
stripNArgs 0 e = Just e
stripNArgs n (App f _) = stripNArgs (n - 1) f
stripNArgs _ _ = Nothing

-- | Like @collectArgs@, but also looks through floatable
-- ticks if it means that we can find more arguments.
collectArgsTicks :: (CoreTickish -> Bool) -> Expr b
                 -> (Expr b, [Arg b], [CoreTickish])
collectArgsTicks skipTick expr
  = go expr [] []
  where
    go (App f a)  as ts = go f (a:as) ts
    go (Tick t e) as ts
      | skipTick t      = go e as (t:ts)
    go e          as ts = (e, as, reverse ts)


{-
************************************************************************
*                                                                      *
\subsection{Predicates}
*                                                                      *
************************************************************************

At one time we optionally carried type arguments through to runtime.
@isRuntimeVar v@ returns if (Lam v _) really becomes a lambda at runtime,
i.e. if type applications are actual lambdas because types are kept around
at runtime.  Similarly isRuntimeArg.
-}

-- | Will this variable exist at runtime?
isRuntimeVar :: Var -> Bool
isRuntimeVar = isId

-- | Will this argument expression exist at runtime?
isRuntimeArg :: CoreExpr -> Bool
isRuntimeArg = isValArg

-- | Returns @True@ for value arguments, false for type args
-- NB: coercions are value arguments (zero width, to be sure,
-- like State#, but still value args).
isValArg :: Expr b -> Bool
isValArg e = not (isTypeArg e)

-- | Returns @True@ iff the expression is a 'Type' or 'Coercion'
-- expression at its top level
isTyCoArg :: Expr b -> Bool
isTyCoArg (Type {})     = True
isTyCoArg (Coercion {}) = True
isTyCoArg _             = False

-- | Returns @True@ iff the expression is a 'Coercion'
-- expression at its top level
isCoArg :: Expr b -> Bool
isCoArg (Coercion {}) = True
isCoArg _             = False

-- | Returns @True@ iff the expression is a 'Type' expression at its
-- top level.  Note this does NOT include 'Coercion's.
isTypeArg :: Expr b -> Bool
isTypeArg (Type {}) = True
isTypeArg _         = False

-- | The number of binders that bind values rather than types
valBndrCount :: [CoreBndr] -> Int
valBndrCount = count isId

-- | The number of argument expressions that are values rather than types at their top level
valArgCount :: [Arg b] -> Int
valArgCount = count isValArg

{-
************************************************************************
*                                                                      *
\subsection{Annotated core}
*                                                                      *
************************************************************************
-}

-- | Annotated core: allows annotation at every node in the tree
type AnnExpr bndr annot = (annot, AnnExpr' bndr annot)

-- | A clone of the 'Expr' type but allowing annotation at every tree node
data AnnExpr' bndr annot
  = AnnVar      Id
  | AnnLit      Literal
  | AnnLam      bndr (AnnExpr bndr annot)
  | AnnApp      (AnnExpr bndr annot) (AnnExpr bndr annot)
  | AnnCase     (AnnExpr bndr annot) bndr Type [AnnAlt bndr annot]
  | AnnLet      (AnnBind bndr annot) (AnnExpr bndr annot)
  | AnnCast     (AnnExpr bndr annot) (annot, Coercion)
                   -- Put an annotation on the (root of) the coercion
  | AnnTick     CoreTickish (AnnExpr bndr annot)
  | AnnType     Type
  | AnnCoercion Coercion
  | AnnPack     Type Type (AnnExpr bndr annot)
  | AnnUnpack   bndr bndr (AnnExpr bndr annot) (AnnExpr bndr annot)
  deriving Data

-- | A clone of the 'Alt' type but allowing annotation at every tree node
data AnnAlt bndr annot = AnnAlt AltCon [bndr] (AnnExpr bndr annot)
  deriving Data

-- | A clone of the 'Bind' type but allowing annotation at every tree node
data AnnBind bndr annot
  = AnnNonRec bndr (AnnExpr bndr annot)
  | AnnRec    [(bndr, AnnExpr bndr annot)]
  deriving Data

-- | Takes a nested application expression and returns the function
-- being applied and the arguments to which it is applied
collectAnnArgs :: AnnExpr b a -> (AnnExpr b a, [AnnExpr b a])
collectAnnArgs expr
  = go expr []
  where
    go (_, AnnApp f a) as = go f (a:as)
    go e               as = (e, as)

collectAnnArgsTicks :: (CoreTickish -> Bool) -> AnnExpr b a
                       -> (AnnExpr b a, [AnnExpr b a], [CoreTickish])
collectAnnArgsTicks tickishOk expr
  = go expr [] []
  where
    go (_, AnnApp f a)  as ts = go f (a:as) ts
    go (_, AnnTick t e) as ts | tickishOk t
                              = go e as (t:ts)
    go e                as ts = (e, as, reverse ts)

deAnnotate :: AnnExpr bndr annot -> Expr bndr
deAnnotate (_, e) = deAnnotate' e

deAnnotate' :: AnnExpr' bndr annot -> Expr bndr
deAnnotate' (AnnType t)           = Type t
deAnnotate' (AnnCoercion co)      = Coercion co
deAnnotate' (AnnVar  v)           = Var v
deAnnotate' (AnnLit  lit)         = Lit lit
deAnnotate' (AnnLam  binder body) = Lam binder (deAnnotate body)
deAnnotate' (AnnApp  fun arg)     = App (deAnnotate fun) (deAnnotate arg)
deAnnotate' (AnnCast e (_,co))    = Cast (deAnnotate e) co
deAnnotate' (AnnTick tick body)   = Tick tick (deAnnotate body)

deAnnotate' (AnnPack schema witness payload)
  = Pack schema witness (deAnnotate payload)
deAnnotate' (AnnUnpack witness payload package body)
  = Unpack witness payload (deAnnotate package) (deAnnotate body)
deAnnotate' (AnnLet bind body)
  = Let (deAnnBind bind) (deAnnotate body)
deAnnotate' (AnnCase scrut v t alts)
  = Case (deAnnotate scrut) v t (map deAnnAlt alts)

deAnnAlt :: AnnAlt bndr annot -> Alt bndr
deAnnAlt (AnnAlt con args rhs) = Alt con args (deAnnotate rhs)

deAnnBind  :: AnnBind b annot -> Bind b
deAnnBind (AnnNonRec var rhs) = NonRec var (deAnnotate rhs)
deAnnBind (AnnRec pairs) = Rec [(v,deAnnotate rhs) | (v,rhs) <- pairs]

-- | As 'collectBinders' but for 'AnnExpr' rather than 'Expr'
collectAnnBndrs :: AnnExpr bndr annot -> ([bndr], AnnExpr bndr annot)
collectAnnBndrs e
  = collect [] e
  where
    collect bs (_, AnnLam b body) = collect (b:bs) body
    collect bs body               = (reverse bs, body)

-- | As 'collectNBinders' but for 'AnnExpr' rather than 'Expr'
collectNAnnBndrs :: Int -> AnnExpr bndr annot -> ([bndr], AnnExpr bndr annot)
collectNAnnBndrs orig_n e
  = collect orig_n [] e
  where
    collect 0 bs body               = (reverse bs, body)
    collect n bs (_, AnnLam b body) = collect (n-1) (b:bs) body
    collect _ _  _                  = pprPanic "collectNBinders" $ int orig_n
