{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1998

\section[DataCon]{@DataCon@: Data Constructors}
-}

module GHC.Core.DataCon (
        -- * Main data types
        DataCon, DataConRep(..),
        SrcStrictness(..), SrcUnpackedness(..),
        HsSrcBang(..), HsImplBang(..),
        StrictnessMark(..),
        ConTag,
        DataConEnv,

        -- ** Equality specs
        EqSpec, mkEqSpec, eqSpecTyVar, eqSpecType,
        ConTeleBndr(..), validConTeleBndrs, isValidRetainedConPred,
        interleaveAt, interleaveConTele, mkConTeleTys,
        eqSpecPair, eqSpecPreds, dataConEqSpecPreds, buildGadtProofs_maybe, dataConGadtProof_maybe,
        dataConGadtSourceCoercions_maybe,

        -- ** Field labels
        FieldLabel(..), flLabel, FieldLabelString,

        -- ** Type construction
        mkDataCon, mkDataConWithRetainedArgs, mkDataConWithTelescope, fIRST_TAG,

        -- ** Type deconstruction
        dataConRepType, dataConInstSig, dataConFullSig,
        dataConName, dataConIdentity, dataConTag, dataConTagZ,
        dataConTyCon, dataConOrigTyCon,
        dataConWrapperType,
        dataConUnivTyVars, dataConExTyCoVars, dataConUnivAndExTyCoVars,
        dataConConcreteTyVars,
        dataConUserTyVars, dataConUserTyVarBinders,
        dataConTerminalOrder, dataConLateTyVarCount, dataConUserTyVarGroups, dataConHasTrailingContext,
        dataConSourceOrder, dataConInteriorContext, dataConContextFieldCount, dataConInteriorForAll,
        orderedConArgsHaveScope,
        dataConTheta, dataConHasRetainedResult, validRetainedResultEqSpec,
        dataConLateEvidence, dataConHasLateEvidence,
        buildRetainedGadtProofs, dataConRetainedResultProofs,
        retainedResultFields_maybe, validRetainedResultKind, computedResultFields_maybe,
        dataConStupidTheta,
        dataConOtherTheta, validRetainedConTheta, validRetainedFamilyConTheta,
        dataConInstArgTys, dataConOrigArgTys, dataConOrigResTy,
        dataConInstOrigArgTys, dataConRepArgTys, dataConRepArgBinders, dataConTeleBndrs,
        canUnpackRetainedField, canUnpackRetainedBinder,
        dataConRepFieldCounts, dataConRepFieldBinders,
        dataConRepTeleBndrs, dataConSourceFieldTelescope,
        dataConInstArgTys_maybe, dataConInstOrigArgTys_maybe,
        dataConResRepTyArgs,
        dataConInstUnivs,
        dataConFieldLabels, dataConFieldType, dataConFieldType_maybe,
        dataConOtherFieldsAllMultMany,
        dataConSrcBangs,
        dataConSourceArity, dataConVisArity, dataConRepArity,
        dataConIsInfix,
        dataConWorkId, dataConWrapId, dataConWrapId_maybe,
        dataConImplicitTyThings,
        dataConRepStrictness,
        dataConImplBangs, dataConBoxer,

        splitDataProductType_maybe,

        -- ** Predicates on DataCons
        isNullarySrcDataCon, isNullaryRepDataCon,
        isLazyDataConRep,
        isTupleDataCon, isBoxedTupleDataCon, isUnboxedTupleDataCon,
        isUnboxedSumDataCon, isCovertGadtDataCon, isUnaryClassDataCon,
        isZeroPayloadProofDataCon, zeroPayloadProofDataCon_maybe,
        isVanillaDataCon, isNewDataCon, isTypeDataCon, isBoxingDataCon,
        dataConHasNoBinding,
        classDataCon, dataConCannotMatch,
        dataConUserTyVarBindersNeedWrapper, checkDataConTyVars,
        isBanged, isUnpacked, isMarkedStrict, cbvFromStrictMark, eqHsBang, isSrcStrict, isSrcUnpacked,
        specialPromotedDc,

        -- ** Promotion related functions
        promoteDataCon, promotedDataConMatchabilityArity,
        promotedDataConMatchabilityArgs, mkPromotedDataConApp,
        stripPromotedDataConMatchabilityArgs, splitPromotedDataConApp,
        promotedRetainedFields, promotedRetainedConFields,
        promotedRetainedRecordFields,
        retainedRecordWitnessSlots, retainedRecordWitnessLabels,
        isStrictRetainedRecordTyCon, dataConInStrictRetainedRecord,
        instRetainedFieldType, dataConCanPromote,
        dataConHasPromotedRetained, dataConHasPromotedRetainedCon,
        dataConHasPromotedRetainedTele,
        dataConHasPromotedRetainedSiblings, validRetainedRecordFields,
        dataConNativeIndexedGadtSpecs, isNativeOpaqueOrdinaryCon,
        isNativeOpaquePlainCon, isNativeIndexedRetainedCon,
        isNativeIndexedDiagonalCon
    ) where

import GHC.Prelude

import Language.Haskell.Syntax.Basic

import {-# SOURCE #-} GHC.Types.Id.Make ( DataConBoxer )
import GHC.Core.Type as Type
import GHC.Core.Coercion
import GHC.Core.Unify
import GHC.Core.TyCon
import GHC.Core.TyCo.Rep ( Type(..) )
import GHC.Core.TyCo.Subst
import GHC.Core.TyCo.Compare( eqType, eqTypes )
import GHC.Core.Multiplicity
import {-# SOURCE #-} GHC.Types.TyThing
import GHC.Types.FieldLabel
import GHC.Types.SourceText
import GHC.Core.Class
import GHC.Types.Name
import GHC.Types.Name.Set ( elemNameSet, extendNameSet, unitNameSet )
import GHC.Builtin.KnownKeys
import {-# SOURCE #-} GHC.Builtin.WiredIn.Types (heqTyCon, matchabilityTy, unmatchableDataConTy)
import GHC.Core.Predicate
import {-# SOURCE #-} GHC.Types.Id.Info ( inferredRetainedIdInfo, invisibleRetainedIdInfo )
import GHC.Types.Var
import GHC.Types.Var.Set
import GHC.Types.Var.Env
import GHC.Types.Basic
import GHC.Data.FastString
import GHC.Unit.Types
import GHC.Utils.Binary
import GHC.Types.Unique ( UniqueTag (BoxingTyConTag), unpkUnique )
import GHC.Types.Unique.FM ( UniqFM )
import GHC.Types.Unique.Set
import GHC.Types.Unique.Supply ( UniqSupply, takeUniqFromSupply )
import GHC.Builtin.Uniques( mkAlphaTyVarUnique )
import GHC.Data.Graph.UnVar  -- UnVarSet and operations

import {-# SOURCE #-} GHC.Tc.Utils.TcType ( ConcreteTyVars )

import GHC.Utils.Outputable
import GHC.Utils.Misc
import GHC.Utils.Panic

import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy    as LBS
import qualified Data.Data as Data
import Data.Char
import Data.List( find, mapAccumL )
import Data.Maybe ( catMaybes, fromMaybe, isJust, isNothing )

{-
Note [Data constructor representation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider the following Haskell data type declaration

        data T = T !Int ![Int]

Using the strictness annotations, GHC will represent this as

        data T = T Int# [Int]

That is, the Int has been unboxed.  Furthermore, the Haskell source construction

        T e1 e2

is translated to

        case e1 of { I# x ->
        case e2 of { r ->
        T x r }}

That is, the first argument is unboxed, and the second is evaluated.  Finally,
pattern matching is translated too:

        case e of { T a b -> ... }

becomes

        case e of { T a' b -> let a = I# a' in ... }

To keep ourselves sane, we name the different versions of the data constructor
differently, as follows in Note [Data Constructor Naming].

The `dcRepType` field of a `DataCon` contains the type of the representation of
the constructor /worker/, also called the Core representation.

The Core representation may differ from the type of the constructor /wrapper/
(built by `mkDataConRep`). Besides unpacking (as seen in the example above),
dictionaries and coercions become explict arguments in the Core representation
of a constructor.

Note that this representation is still *different* from runtime
representation. (Which is what STG uses after unarise).
See Note [Constructor applications in STG] in GHC.Stg.Syntax.


Note [Data Constructor Naming]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Each data constructor C has two, and possibly up to four, Names associated with it:

                   OccName   Name space   Name of   Notes
 ---------------------------------------------------------------------------
 The "data con itself"   C     DataName   DataCon   In dom( GlobalRdrEnv )
 The "worker data con"   C     VarName    Id        The worker
 The "wrapper data con"  $WC   VarName    Id        The wrapper
 The "newtype coercion"  :CoT  TcClsName  TyCon

EVERY data constructor (incl for newtypes) has the former two (the
data con itself, and its worker.  But only some data constructors have a
wrapper (see Note [The need for a wrapper]).

Each of these three has a distinct Unique.  The "data con itself" name
appears in the output of the renamer, and names the Haskell-source
data constructor.  The type checker translates it into either the wrapper Id
(if it exists) or worker Id (otherwise).

The data con has one or two Ids associated with it:

The "worker Id", is the actual data constructor.
* Every data constructor (newtype or data type) has a worker

* The worker is very like a primop, in that it has no binding.

* For a *data* type, the worker *is* the data constructor;
  it has no unfolding

* For a *newtype*, the worker has a compulsory unfolding which
  does a cast, e.g.
        newtype T = MkT Int
        The worker for MkT has unfolding
                \\(x:Int). x `cast` sym CoT
  Here CoT is the type constructor, witnessing the FC axiom
        axiom CoT : T = Int

The "wrapper Id", \$WC, goes as follows

* Its type is exactly what it looks like in the source program.

* It is an ordinary function, and it gets a top-level binding
  like any other function.

* The wrapper Id isn't generated for a data type if there is
  nothing for the wrapper to do.  That is, if its defn would be
        \$wC = C

Note [Data constructor workers and wrappers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
* Algebraic data types
  - Always have a worker, with no unfolding
  - May or may not have a wrapper; see Note [The need for a wrapper]

* Newtypes
  - Always have a worker, which has a compulsory unfolding (just a cast)
  - May or may not have a wrapper; see Note [The need for a wrapper]

* INVARIANT: the dictionary constructor for a class
             never has a wrapper.

* See Note [Data Constructor Naming] for how the worker and wrapper
  are named

* The workers don't take the dcStupidTheta dicts as arguments, while the
  wrappers currently do

* The wrapper (if it exists) takes dcOrigArgTys as its arguments.
  The worker takes dataConRepArgTys as its arguments
  If the wrapper is absent, dataConRepArgTys is the same as dcOrigArgTys

* The 'NoDataConRep' case of DataConRep is important. Not only is it
  efficient, but it also ensures that the wrapper is replaced by the
  worker (because it *is* the worker) even when there are no
  args. E.g. in
               f (:) x
  the (:) *is* the worker.  This is really important in rule matching,
  (We could match on the wrappers, but that makes it less likely that
  rules will match when we bring bits of unfoldings together.)

Note [The need for a wrapper]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Why might the wrapper have anything to do?  The full story is
in wrapper_reqd in GHC.Types.Id.Make.mkDataConRep.

* Unboxing strict fields (with -funbox-strict-fields)
        data T = MkT !(Int,Int)
        \$wMkT :: (Int,Int) -> T
        \$wMkT (x,y) = MkT x y
  Notice that the worker has two fields where the wrapper has
  just one.  That is, the worker has type
                MkT :: Int -> Int -> T

* Equality constraints for GADTs
        data T a where { MkT :: a -> T [a] }

  The worker gets a type with explicit equality
  constraints, thus:
        MkT :: forall a b. (a=[b]) => b -> T a

  The wrapper has the programmer-specified type:
        \$wMkT :: a -> T [a]
        \$wMkT a x = MkT [a] a [a] x
  The third argument is a coercion
        [a] :: [a]~[a]

* Data family instances may do a cast on the result

* Type variables may be permuted; see MkId
  Note [Data con wrappers and GADT syntax]

* Datatype contexts require dropping some dictionary arguments.
  See Note [Instantiating stupid theta].

Note [The stupid context]
~~~~~~~~~~~~~~~~~~~~~~~~~
Data types can have a context:

        data (Eq a, Ord b) => T a b = T1 a b | T2 a

And that makes the constructors have a context too. A constructor's context
isn't necessarily the same as the data type's context, however. Per the
Haskell98 Report, the part of the datatype context that is used in a data
constructor is the largest subset of the datatype context that constrains
only the type variables free in the data constructor's field types. For
example, here are the types of T1 and T2:

        T1 :: (Eq a, Ord b) => a -> b -> T a b
        T2 :: (Eq a) => a -> T a b

Notice that T2's context is "thinned". Since its field is of type `a`, only
the part of the datatype context that mentions `a`—that is, `Eq a`—is
included in T2's context. On the other hand, T1's fields mention both `a`
and `b`, so T1's context includes all of the datatype context.

Furthermore, this context pops up when pattern matching
(though GHC hasn't implemented this, but it is in H98, and
I've fixed GHC so that it now does):

        f (T2 x) = x
gets inferred type
        f :: Eq a => T a b -> a

I say the context is "stupid" because the dictionaries passed
are immediately discarded -- they do nothing and have no benefit.
(See Note [Instantiating stupid theta].)
It's a flaw in the language.

GHC has made some efforts to correct this flaw. In GHC, datatype contexts
are not available by default. Instead, one must explicitly opt in to them by
using the DatatypeContexts extension. To discourage their use, GHC has
deprecated DatatypeContexts.

Some other notes about stupid contexts:

* Stupid contexts can interact badly with `deriving`. For instance, it's
  unclear how to make this derived Functor instance typecheck:

    data Eq a => T a = MkT a
      deriving Functor

  This is because the derived instance would need to look something like
  `instance Functor T where ...`, but there is nowhere to mention the
  requisite `Eq a` constraint. For this reason, GHC will throw an error if a
  user attempts to derive an instance for Functor (or a Functor-like class)
  where the last type variable is used in a datatype context. For Generic(1),
  the requirements are even harsher, as stupid contexts are not allowed at all
  in derived Generic(1) instances. (We could consider relaxing this requirement
  somewhat, although no one has asked for this yet.)

  Stupid contexts are permitted when deriving instances of non-Functor-like
  classes, or when deriving instances of Functor-like classes where the last
  type variable isn't mentioned in the stupid context. For example, the
  following is permitted:

    data Show a => T a = MkT deriving Eq

  Note that because of the "thinning" behavior mentioned above, the generated
  Eq instance should not mention `Show a`, as the type of MkT doesn't require
  it. That is, the following should be generated (#20501):

    instance Eq (T a) where
      (MkT == MkT) = True

* It's not obvious how stupid contexts should interact with GADTs. For this
  reason, GHC disallows combining datatype contexts with GADT syntax. As a
  result, dcStupidTheta is always empty for data types defined using GADT
  syntax.

Note [Instantiating stupid theta]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider a data type with a "stupid theta" (see
Note [The stupid context]):

  data Ord a => T a = MkT (Maybe a)

We want to generate an Ord constraint for every use of MkT; but
we also want to allow visible type application, such as

   MkT @Int

To achieve this, the wrapper for a data (or newtype) constructor
with a datatype context contains a lambda which drops the dictionary
argments corresponding to the datatype context:

   /\a \(_d:Ord a). MkT @a

Notice that the wrapper discards the dictionary argument d.
We don't need it; it was only there to generate a Wanted constraint.
(That is why it is stupid.)

This all happens in GHC.Types.Id.Make.mkDataConRep.

************************************************************************
*                                                                      *
\subsection{Data constructors}
*                                                                      *
************************************************************************
-}

-- | A data constructor
data DataCon
  = MkData {
        dcName    :: Name,      -- This is the name of the *source data con*
                                -- (see "Note [Data Constructor Naming]" above)
        dcUnique :: Unique,     -- Cached from Name
        dcTag    :: ConTag,     -- ^ Tag, used for ordering 'DataCon's

        -- Running example:
        --
        --      *** As declared by the user
        --  data T a b c where
        --    MkT :: forall c y x b. (x~y,Ord x) => x -> y -> T (x,y) b c

        --      *** As represented internally
        --  data T a b c where
        --    MkT :: forall a b c. forall x y. (a~(x,y),x~y,Ord x)
        --        => x -> y -> T a b c
        --
        -- The next six fields express the type of the constructor, in pieces
        -- e.g.
        --
        --      dcUnivTyVars       = [a,b,c]
        --      dcExTyCoVars       = [x,y]
        --      dcUserTyVarBinders = [c,y,x,b]
        --      dcEqSpec           = [a~(x,y)]
        --      dcOtherTheta       = [x~y, Ord x]
        --      dcOrigArgTys       = [x,y]
        --      dcRepTyCon         = T

        -- In general, the dcUnivTyVars are NOT NECESSARILY THE SAME AS THE
        -- TYVARS FOR THE PARENT TyCon. (This is a change (Oct05): previously,
        -- vanilla datacons guaranteed to have the same type variables as their
        -- parent TyCon, but that seems ugly.) They can be different in the case
        -- where a GADT constructor uses different names for the universal
        -- tyvars than does the tycon. For example:
        --
        --   data H a where
        --     MkH :: b -> H b
        --
        -- Here, the tyConTyVars of H will be [a], but the dcUnivTyVars of MkH
        -- will be [b].

        dcVanilla :: Bool,      -- True <=> This is a vanilla Haskell 98 data constructor
                                --          Its type is of form
                                --              forall a1..an . t1 -> ... tm -> T a1..an
                                --          No existentials, no coercions, nothing.
                                -- That is: dcExTyCoVars = dcEqSpec = dcOtherTheta = []
                -- NB 1: newtypes always have a vanilla data con
                -- NB 2: a vanilla constructor can still be declared in GADT-style
                --       syntax, provided its type looks like the above.
                --       The declaration format is held in the TyCon (algTcGadtSyntax)

        -- dcUnivTyVars: Universally-quantified type vars [a,b,c]
        -- INVARIANT: length matches arity of the dcRepTyCon
        -- INVARIANT: result type of data con worker is exactly (T a b c)
        -- COROLLARY: The dcUnivTyVars are always in one-to-one correspondence with
        --            the tyConTyVars of the parent TyCon
        dcUnivTyVars     :: [TyVar],

        -- Existentially-quantified type and coercion vars [x,y]
        -- For an example involving coercion variables,
        -- Why TyCoVars? See Note [Existential coercion variables]
        dcExTyCoVars     :: [TyCoVar],

        -- INVARIANT: the UnivTyVars and ExTyCoVars all have distinct OccNames
        -- Reason: less confusing, and easier to generate Iface syntax

        -- The type variables of this data constructor that must be
        -- instantiated to concrete types. For example: the RuntimeRep
        -- variables of unboxed tuples and unboxed sums.
        --
        -- See Note [Representation-polymorphism checking built-ins]
        -- in GHC.Tc.Utils.Concrete.
        dcConcreteTyVars :: ConcreteTyVars,

        -- The type/coercion vars in the order the user wrote them [c,y,x,b]
        -- INVARIANT(dataConTyVars): the set of tyvars in dcUserTyVarBinders is
        --    exactly the set of tyvars (*not* covars) of dcExTyCoVars unioned
        --    with the set of dcUnivTyVars whose tyvars do not appear in dcEqSpec
        -- So dcUserTyVarBinders is a subset of (dcUnivTyVars ++ dcExTyCoVars)
        -- See Note [DataCon user type variable binders]
        dcSourceOrder :: !ConSourceOrder,
        dcUserTyVarBinders :: [TyVarBinder],

        dcEqSpec :: [EqSpec],   -- Equalities derived from the result type,
                                -- _as written by the programmer_.
                                -- Only non-dependent GADT equalities (dependent
                                -- GADT equalities are in the covars of
                                -- dcExTyCoVars).

                -- This field allows us to move conveniently between the two ways
                -- of representing a GADT constructor's type:
                --      MkT :: forall a b. (a ~ [b]) => b -> T a
                --      MkT :: forall b. b -> T [b]
                -- Each equality is of the form (a ~ ty), where 'a' is one of
                -- the universally quantified type variables. Moreover, the
                -- only place in the DataCon where this 'a' will occur is in
                -- dcUnivTyVars. See [The dcEqSpec domain invariant].

                -- The next two fields give the type context of the data constructor
                --      (aside from the GADT constraints,
                --       which are given by the dcExpSpec)
                -- In GADT form, this is *exactly* what the programmer writes, even if
                -- the context constrains only universally quantified variables
                --      MkT :: forall a b. (a ~ b, Ord b) => a -> T a b
        dcOtherTheta :: ThetaType,  -- The other constraints in the data con's type
                                    -- other than those in the dcEqSpec

        dcStupidTheta :: ThetaType,     -- The context of the data type declaration
                                        --      data Eq a => T a = ...
                                        -- or, rather, a "thinned" version thereof
                -- "Thinned", because the Report says
                -- to eliminate any constraints that don't mention
                -- tyvars free in the arg types for this constructor.
                -- See Note [The stupid context].
                --
                -- INVARIANT: the free tyvars of dcStupidTheta are a subset of dcUnivTyVars
                -- Reason: dcStupidTeta is gotten by thinning the stupid theta from the tycon
                --
                -- "Stupid", because the dictionaries aren't used for anything.
                -- Indeed, [as of March 02] they are no longer in the type of
                -- the wrapper Id, because that makes it harder to use the wrap-id
                -- to rebuild values after record selection or in generics.

        dcOrigArgBinders :: [Maybe Id], -- Retained field binders; [] for ordinary fields
                                       -- See Note [Retained constructor field telescopes].
        dcTeleBndrs :: [ConTeleBndr],   -- Binders from the source telescope; usually []
                                       -- See Note [Constructor telescope after the fields].
        dcRetainedResultProofs :: [CoVar], -- Worker-only suffix; usually []
                                       -- See Note [Retained constructor result equality].
        dcOrigArgTys :: [Scaled Type],  -- Original argument types
                                        -- (before unboxing and flattening of strict fields)
        dcOrigResTy :: Type,            -- Original result type, as seen by the user
                -- NB: for a data instance, the original user result type may
                -- differ from the DataCon's representation TyCon.  Example
                --      data instance T [a] where MkT :: a -> T [a]
                -- The dcOrigResTy is T [a], but the dcRepTyCon might be R:TList

        -- Now the strictness annotations and field labels of the constructor
        dcSrcBangs :: [HsSrcBang],
                -- See Note [Bangs on data constructor arguments]
                --
                -- The [HsSrcBang] as written by the programmer.
                --
                -- Matches 1-1 with dcOrigArgTys
                -- Hence length = dataConSourceArity dataCon

        dcImplBangs :: [HsImplBang],
                -- The actual decisions made (including failures)
                -- about the original arguments; 1-1 with orig_arg_tys
                -- See Note [Bangs on data constructor arguments]

        dcStricts :: [StrictnessMark],
                -- One mark for every field of the DataCon worker;
                -- if it's empty, then all fields are lazy,
                -- otherwise 1-1 with dataConRepArgTys.
                -- See also Note [Strict fields in Core] in GHC.Core
                -- for the effect on the strictness signature

        dcFields  :: [FieldLabel],
                -- Field labels for this constructor, in the
                -- same order as the dcOrigArgTys;
                -- length = 0 (if not a record) or dataConSourceArity.

        -- The curried worker function that corresponds to the constructor:
        -- It doesn't have an unfolding; the code generator saturates these Ids
        -- and allocates a real constructor when it finds one.
        dcWorkId :: Id,

        -- Constructor representation
        dcRep      :: DataConRep,

        -- Cached; see Note [DataCon arities]
        -- INVARIANT: dcRepArity    == length dataConRepArgTys + count isCoVar (dcExTyCoVars)
        -- INVARIANT: dcSourceArity == length dcOrigArgTys
        dcRepArity    :: Arity,
        dcSourceArity :: Arity,

        -- Result type of constructor is T t1..tn
        dcRepTyCon  :: TyCon,           -- Result tycon, T

        dcRepType   :: Type,    -- Type of the constructor
                                --      forall a x y. (a~(x,y), x~y, Ord x) =>
                                --        x -> y -> T a
                                -- (this is *not* of the constructor wrapper Id:
                                --  see Note [Data constructor representation])
        -- Notice that the existential type parameters come *second*.
        -- Reason: in a case expression we may find:
        --      case (e :: T t) of
        --        MkT x y co1 co2 (d:Ord x) (v:r) (w:F s) -> ...
        -- It's convenient to apply the rep-type of MkT to 't', to get
        --      forall x y. (t~(x,y), x~y, Ord x) => x -> y -> T t
        -- and use that to check the pattern.  Mind you, this is really only
        -- used in GHC.Core.Lint.


        dcInfix :: Bool,        -- True <=> declared infix
                                -- Used for Template Haskell and 'deriving' only
                                -- The actual fixity is stored elsewhere

        dcPromoted :: TyCon,   -- The promoted TyCon
                               -- See Note [Promoted data constructors] in GHC.Core.TyCon

        dcNativeIndexedGadtSpecs :: Maybe [EqSpec]
                               -- Lazy cache of 'dataConNativeIndexedGadtSpecs'.
                               -- See Note [Native indexed branch evidence] in "GHC.Core".
  }


{- Note [Existential coercion variables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For now (Aug 2018) we can't write coercion quantifications in source Haskell, but
we can in Core. Consider having:

  data T :: forall k. k -> k -> Constraint where
    MkT :: forall k (a::k) (b::k).
           forall k' (c::k') (co::k'~k).
           (b ~# (c|>co)) => T k a b

  dcUnivTyVars       = [k,a,b]
  dcExTyCoVars       = [k',c,co]
  dcUserTyVarBinders = [k,a,k',c]
  dcEqSpec           = [b ~# (c|>co)]
  dcOtherTheta       = []
  dcOrigArgTys       = []
  dcRepTyCon         = T

Function call 'dataConKindEqSpec' returns [k'~k]

Note [DataCon arities]
~~~~~~~~~~~~~~~~~~~~~~
A `DataCon`'s source and core representation may differ, meaning the source
arity (`dcSourceArity`) and the core representation arity (`dcRepArity`) may
differ too.

Note that the source arity isn't exactly the number of arguments the data con
/wrapper/ has, since `dcSourceArity` doesn't count constraints -- which may
appear in the wrapper through `DatatypeContexts`, or if the constructor stores a
dictionary. In this sense, the source arity counts the number of non-constraint
arguments that appear at the source level.
  On the other hand, the Core representation arity is the number of arguments
of the data constructor in its Core representation, which is also the number
of arguments of the data con /worker/.

The arity might differ since `dcRepArity` takes into account arguments such as
quantified dictionaries and coercion arguments, lifted and unlifted (despite
the unlifted coercion arguments having a zero-width runtime representation).
For example:
   MkT :: Ord a => a -> T a
    dcSourceArity = 1
    dcRepArity    = 2

   MkU :: (b ~ '[]) => U b
    dcSourceArity = 0
    dcRepArity    = 1

The arity might also differ due to unpacking, for example, consider the
following datatype and its wrapper and worker's type:
   data V = MkV !() !Int
   $WMkV :: () -> Int -> V
     MkV :: Int# -> V
As you see, because of unpacking we have both dropped the unit argument and
unboxed the Int. In this case, the source arity (which is the arity of the
wrapper) is 2, while the Core representation arity (the arity of the worker) is 1.


Note [DataCon user type variable binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A DataCon has two different sets of type variables:

* dcUserTyVarBinders, for the type variables binders in the order in which they
  originally arose in the user-written type signature, and with user-specified
  visibilities.

  - They are the forall'd binders of the data con /wrapper/, which the user calls.

  - With RequiredTypeArguments, some of the foralls may be visible, e.g.
      MkT :: forall a b. forall c -> (a, b, c) -> T a b c
    so the binders are full TyVarBinders, complete with visibilities.

  - Even if we only consider invisible foralls, the order and specificity of
    binders matter for TypeApplications.

* dcUnivTyVars and dcExTyCoVars, for the "true underlying" (i.e. of the data
  con worker) universal type variable and existential type/coercion variables,
  respectively.

  - They (i.e. univ ++ ex) are the forall'd variables of the data con /worker/

  - They do not come equipped with visibilities:
        dcUnivTyVars :: [TyVar]     -- not [TyVarBinder]
        dcExTyCoVars :: [TyCoVar]   -- not [ForAllTyBinder]
    Instead, we treat them as having the Specified (coreTyLamForAllTyFlag)
    visibility. For example:
        wrapper type: forall {a} b. forall c -> ...
        worker type:  forall a b c. ...
    This is a design choice. Reasons:
      * Workers are never called by the user. They are part of the Core
        language where visibilities don't matter as much.
      * Consistency with type lambdas in Core. As Note [Required foralls in Core]
        in GHC.Core.TyCo.Rep explains, (/\a. e) :: (forall a. e_ty), and we need
        a coercion to cast it to (forall a -> e_ty).
    As a consequence, we may need to adjust visibilities with a cast in the
    wrapper. See Note [Flag cast in data con wrappers].

Often (dcUnivTyVars ++ dcExTyCoVars) = binderVars dcUserTyVarBinders; but they
may differ for two reasons, coming next:

--- Reason (R1): Order of quantification in GADT syntax ---

In System FC, data constructor type signatures always quantify over all of
their universal type variables, followed by their existential type variables.
Normally, this isn't a problem, as most datatypes naturally quantify their type
variables in this order anyway. For example:

  data T a b = forall c. MkT b c

Here, we have `MkT :: forall {k} (a :: k) (b :: *) (c :: *). b -> c -> T a b`,
where k, a, and b are universal and c is existential. (The inferred variable k
isn't available for TypeApplications, hence why it's in braces.) This is a
perfectly reasonable order to use, as the syntax of H98-style datatypes
(+ ExistentialQuantification) suggests it.

Things become more complicated when GADT syntax enters the picture. Consider
this example:

  data X a where
    MkX :: forall b a. b -> Proxy a -> X a

If we adopt the earlier approach of quantifying all the universal variables
followed by all the existential ones, GHC would come up with this type
signature for MkX:

  MkX :: forall {k} (a :: k) (b :: *). b -> Proxy a -> X a

But this is not what we want at all! After all, if a user were to use
TypeApplications on MkX, they would expect to instantiate `b` before `a`,
as that's the order in which they were written in the `forall`. (See #11721.)
Instead, we'd like GHC to come up with this type signature:

  MkX :: forall {k} (b :: *) (a :: k). b -> Proxy a -> X a

In fact, even if we left off the explicit forall:

  data X a where
    MkX :: b -> Proxy a -> X a

Then a user should still expect `b` to be quantified before `a`, since
according to the rules of TypeApplications, in the absence of `forall` GHC
performs a stable topological sort on the type variables in the user-written
type signature, which would place `b` before `a`.

--- Reason (R2): GADT constructors quantify over different variables ---

GADT constructors may quantify over different variables than the worker
would.  Consider
   data T a b where
      MkT :: forall c d. c -> T [c] d

The dcUserTyVarBinders must be [c, d] -- that's what the user quantified over.
But c is actually existential, as it is not equal to either of the two
universal variables.

Here is what we'll get:

  dcUserTyVarBinders = [c, d]
  dcUnivTyVars = [a, d]
  dcExTyCoVars = [c]

Note that dcUnivTyVars contains `a` from the type header (the `data T a b`)
and `d` from the signature for MkT. This is done because d is used in place
of b in the result of MkT, and so we use the name d for the universal, as that
might improve error messages. On the other hand, we need to use a fresh name
for the first universal (recalling that the result of a worker must be the
type constructor applied to a sequence of plain variables), so we use `a`, from
the header. This choice of universals is made in GHC.Tc.TyCl.mkGADTVars.

Because c is not a universal, it is an existential. Here, we see that (even
ignoring order) dcUserTyVarBinders is not dcUnivTyVars ⋃ dcExTyCoVars, because
the latter has `a` while the former does not. To understand this better, let's
look at this type for the "true underlying" worker data con:

      MkT :: forall a d. forall c. (a ~# [c]) => c -> T a d

We see here that the `a` universal is connected with the `c` existential via
an equality constraint. It will always be the case (see the code in mkGADTVars)
that the universals not mentioned in dcUserTyVarBinders will be used in a
GADT equality -- that is, used on the left-hand side of an element of dcEqSpec:

  dcEqSpec = [a ~# [c]]

Putting this all together, all variables used on the left-hand side of an
equation in the dcEqSpec will be in dcUnivTyVars but *not* in
dcUserTyVarBinders.

--- End of Reasons ---

INVARIANT(dataConTyVars): the set of tyvars in dcUserTyVarBinders
consists of:

* The set of tyvars in dcUnivTyVars whose type variables do not appear in
  dcEqSpec, unioned with:

* The set of tyvars (*not* covars) in dcExTyCoVars
  No covars here because because they're not user-written

When comparing for equality, we ignore differences concerning type variables
whose kinds have kind Constraint.

The word "set" is used above because the order in which the tyvars appear in
dcUserTyVarBinders can be completely different from the order in dcUnivTyVars or
dcExTyCoVars. That is, the tyvars in dcUserTyVarBinders are a permutation of
(tyvars of dcExTyCoVars + a subset of dcUnivTyVars). But aside from the
ordering, they in fact share the same type variables (with the same Uniques). We
sometimes refer to this as "the dcUserTyVarBinders invariant". It is checked
in checkDataConTyVars.

dcUserTyVarBinders, as the name suggests, is the one that users will
see most of the time. It's used when computing the type signature of a
data constructor wrapper (see dataConWrapperType), and as a result,
it's what matters from a TypeApplications perspective.

Note [The dcEqSpec domain invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this example of a GADT constructor:

  data Y a where
    MkY :: Bool -> Y Bool

The user-written type of MkY is `Bool -> Y Bool`, but what is the underlying
Core type for MkY? There are two conceivable possibilities:

1. MkY :: forall a. (a ~# Bool) => Bool -> Y a
2. MkY :: forall a. (a ~# Bool) => a    -> Y a

In practice, GHC picks (1) as the Core type for MkY. This is because we
maintain an invariant that the type variables in the domain of dcEqSpec will
only ever appear in the dcUnivTyVars. As a consequence, the type variables in
the domain of dcEqSpec will /never/ appear in the dcExTyCoVars, dcOtherTheta,
dcOrigArgTys, or dcOrigResTy; these can only ever mention variables from
dcUserTyVarBinders, which excludes things in the domain of dcEqSpec.
(See Note [DataCon user type variable binders].) This explains why GHC would
not pick (2) as the Core type, since the argument type `a` mentions a type
variable in the dcEqSpec.

There are certain parts of the codebase where it is convenient to apply the
substitution arising from the dcEqSpec to the dcUnivTyVars in order to obtain
the user-written return type of a GADT constructor. A consequence of the
dcEqSpec domain invariant is that you /never/ need to apply the substitution
to any other part of the constructor type, as they don't require it.
-}

-- | Data Constructor Representation
-- See Note [Data constructor workers and wrappers]
data DataConRep
  = -- NoDataConRep means that the data con has no wrapper
    NoDataConRep

    -- DCR means that the data con has a wrapper
  | DCR { dcr_wrap_id :: Id   -- Takes src args, unboxes/flattens,
                              -- and constructs the representation

        , dcr_boxer   :: DataConBoxer

        , dcr_arg_tys :: [Scaled Type]    -- Final, representation argument types,
                                          -- after unboxing and flattening,
                                          -- and *including* all evidence args

        , dcr_field_counts :: [Int]       -- Number of worker representation slots
                                          -- produced by each source field in
                                          -- dcOrigArgTys.
                                          -- See Note [Unpacked ordinary fields in retained constructors].

    }

type DataConEnv a = UniqFM DataCon a     -- Keyed by DataCon

-------------------------

-- | Haskell Source Bang
--
-- Bangs on data constructor arguments as written by the user, including the
-- source code for exact-printing.
--
-- @(HsSrcBang _ SrcUnpack SrcLazy)@ and
-- @(HsSrcBang _ SrcUnpack NoSrcStrict)@ (without StrictData) makes no sense, we
-- emit a warning (in checkValidDataCon) and treat it like
-- @(HsSrcBang _ NoSrcUnpack SrcLazy)@
--
-- In the AST, the @SourceText@ is hidden inside the extension point
-- 'Language.Haskell.Syntax.Extension.XConDeclField'.
data HsSrcBang
  = HsSrcBang SourceText SrcUnpackedness SrcStrictness -- See Note [Pragma source text] in "GHC.Types.SourceText"
  deriving Data.Data

-- | Haskell Implementation Bang
--
-- Bangs of data constructor arguments as generated by the compiler
-- after consulting HsSrcBang, flags, etc.
data HsImplBang
  = HsLazy    -- ^ Lazy field, or one with an unlifted type
  | HsStrict Bool -- ^ Strict but not unpacked field
                  -- True <=> we could have unpacked, but opted not to
                  -- because of -O0.
                  -- See Note [Detecting useless UNPACK pragmas]
  | HsUnpack (Maybe Coercion)
    -- ^ Strict and unpacked field
    -- co :: arg-ty ~ product-ty HsBang
  deriving Data.Data



-------------------------
-- StrictnessMark is used to indicate strictness
-- of the DataCon *worker* fields
data StrictnessMark = MarkedStrict | NotMarkedStrict
    deriving Eq

-- | An 'EqSpec' is a tyvar/type pair representing an equality made in
-- rejigging a GADT constructor
data EqSpec = EqSpec TyVar Type

-- | Make a non-dependent 'EqSpec'
mkEqSpec :: TyVar -> Type -> EqSpec
mkEqSpec tv ty = EqSpec tv ty

eqSpecTyVar :: EqSpec -> TyVar
eqSpecTyVar (EqSpec tv _) = tv

eqSpecType :: EqSpec -> Type
eqSpecType (EqSpec _ ty) = ty

eqSpecPair :: EqSpec -> (TyVar, Type)
eqSpecPair (EqSpec tv ty) = (tv, ty)

eqSpecPreds :: [EqSpec] -> ThetaType
eqSpecPreds spec = [ mkNomEqPred (mkTyVarTy tv) ty
                   | EqSpec tv ty <- spec ]

-- | Logical constraints from the result type, for source analysis only.
-- A heterogeneous constraint has no primitive equality predicate.
dataConEqSpecPreds :: DataCon -> ThetaType
dataConEqSpecPreds (MkData { dcOrigArgBinders = binders, dcEqSpec = spec })
  | null binders = eqSpecPreds spec
  | otherwise = map source_pred spec
  where
    source_pred (EqSpec tv rhs)
      | lhs_kind `eqType` rhs_kind = mkNomEqPred lhs rhs
      | otherwise = mkTyConApp heqTyCon [lhs_kind, rhs_kind, lhs, rhs]
      where
        lhs = mkTyVarTy tv
        lhs_kind = tyVarKind tv
        rhs_kind = typeKind rhs

-- | A binder of the constructor worker telescope that follows source fields.
-- See Note [Constructor telescope after the fields].
data ConTeleBndr = ConTeleBndr
  { ctb_after :: !Arity         -- ^ Number of source fields before this binder
  , ctb_var   :: TyCoVar        -- ^ The binder
  , ctb_vis   :: !ForAllTyFlag  -- ^ Specified or Required for a type variable,
                                --   Inferred for a coercion variable
  }

-- | Check the binders that follow the fields of a retained constructor.
-- Each binder is a nominal equality coercion, a class or quantified
-- dictionary, or a type variable. The positions do not decrease. The type or
-- kind of a binder can mention the prefix type variables, the retained fields
-- before it, and the earlier type binders.
-- See Note [Constructor telescope after the fields].
validConTeleBndrs :: [TyVar] -> [Maybe Id] -> [ConTeleBndr] -> Bool
validConTeleBndrs prefix_tvs arg_binders bndrs
  = not (null arg_binders)
    && and (zipWith (<=) positions (drop 1 positions))
    && and (snd (mapAccumL check [] bndrs))
    && sizeVarSet (mkVarSet vars) == length vars
  where
    vars = map ctb_var bndrs
    positions = map ctb_after bndrs
    fields = [b | Just b <- arg_binders]
    -- Each binder sees the type binders before it.
    check earlier b@(ConTeleBndr _ v _)
      = (if isTyVar v then v : earlier else earlier, valid earlier b)
    scope_at n earlier = mkVarSet (prefix_tvs ++ earlier ++ [b | Just b <- take n arg_binders])
    valid earlier (ConTeleBndr after var vis)
      = after >= 0 && after <= length arg_binders
        && var `notElem` prefix_tvs && var `notElem` fields
        && if isTyVar var
           then (isSpecifiedForAllTyFlag vis || isVisibleForAllTyFlag vis)
                && tyCoVarsOfType (tyVarKind var) `subVarSet` scope_at after earlier
           else isInferredForAllTyFlag vis
                && tyCoVarsOfType (varType var) `subVarSet` scope_at after earlier
                && if isCoVar var
                   then case getEqPredTys_maybe (varType var) of
                          Just (Nominal, _, _) -> True
                          _                    -> False
                   else isId var && isManyTy (idMult var)
                        && isValidRetainedConPred (varType var)

-- | Test whether a post-field predicate of a retained constructor is a class
-- constraint or a quantified constraint with no implicit parameter.
-- Inspects syntax directly without calling 'isPredTy' so unzonked meta-kinds
-- during datatype kind inference do not trigger 'typeOrConstraint'.
isValidRetainedConPred :: PredType -> Bool
isValidRetainedConPred pred_ty
  | Just (cls, args) <- getClassPredTys_maybe pred_ty
  = not (isIPClass cls)
    && (not (isCTupleClass cls) || all isValidRetainedConPred args)
  | (tvs, rho) <- splitForAllTyCoVars pred_ty
  , (theta, head_pred) <- split_pred_args rho
  , not (null tvs && null theta)
  = all isValidRetainedConPred theta && isValidRetainedConPred head_pred
  | otherwise = False
  where
    split_pred_args t
      | Just (af, _, _, arg, res) <- splitFunTy_maybe t
      , isInvisibleFunArg af
      = let (args, body) = split_pred_args res in (arg : args, body)
      | otherwise = ([], t)

-- | Put each entry after the given number of elements of the list.
-- The positions do not decrease. See Note [Constructor telescope after the fields].
interleaveAt :: [(Arity, a)] -> [a] -> [a]
interleaveAt = go 0
  where
    go n ((p, x) : ps) ys | p <= n = x : go n ps ys
    go n ps (y : ys) = y : go (n + 1) ps ys
    go _ ps [] = map snd ps

-- | Put the image of each telescope binder at its position among the fields.
interleaveConTele :: [ConTeleBndr] -> (ConTeleBndr -> a) -> [a] -> [a]
interleaveConTele tele f = interleaveAt [(ctb_after b, f b) | b <- tele]

-- | Remove the entries that 'interleaveAt' inserted at the given non-decreasing
-- positions.
stripInterleaved :: [Arity] -> [a] -> [a]
stripInterleaved = go 0
  where
    go n (p : ps) (_ : ys) | p <= n = go n ps ys
    go n ps (y : ys) = y : go (n + 1) ps ys
    go _ _ [] = []

-- | Rebuild a retained field telescope with the telescope coercions at their
-- positions. See Note [Constructor telescope after the fields].
mkConTeleTys :: [Maybe Id] -> [Scaled Type] -> [ConTeleBndr] -> Type -> Type
mkConTeleTys [] args [] res = mkRetainedArgTys [] args res
mkConTeleTys binders args tele res = go 0 binders args tele
  where
    go n bs as (b : bs')
      | ctb_after b <= n, isTyVar (ctb_var b)
      = mkForAllTys [(unmatchableDataConTy, Bndr (ctb_var b) (ctb_vis b))] (go n bs as bs')
      | ctb_after b <= n = mkInvisFunTy (varType (ctb_var b)) (go n bs as bs')
    go n (b : bs) (a : as) tl = mkRetainedArgTys [b] [a] (go (n + 1) bs as tl)
    go _ [] [] [] = res
    go _ _ _ _ = panic "mkConTeleTys: misaligned telescope"

-- | A worker field and any coercion needed to recover the source endpoints.
type GadtProofField = (PredType, Maybe (Either Coercion Coercion))

-- | Build a proof field using evidence from earlier worker binders.
type GadtProofStep = LiftingContext -> GadtProofField

-- | Build the worker binders for a source GADT. See Note [Kind evidence in GADT workers].
buildGadtProofs_maybe :: UniqSupply -> [EqSpec] -> Maybe ([CoVar], UniqSupply)
buildGadtProofs_maybe us spec = do
  (lc, binders, _) <- gadtKindTransport_maybe spec
  return (buildGadtProofs us lc binders)

-- | Build named proofs after the fields and late erased binders. An empty
-- list selects the existing anonymous suffix for homogeneous EqSpecs.
buildRetainedGadtProofs :: UniqSupply -> [EqSpec] -> ([CoVar], UniqSupply)
buildRetainedGadtProofs us spec
  | Just (lc, binders, fields) <- gadtKindTransport_maybe spec
  = buildGadtProofs us lc
      (binders ++ zip (map eqSpecTyVar (dropList binders spec)) fields)
  | otherwise
  = ([], us)

-- | Build the binders in EqSpec order so each proof sees the earlier proofs.
buildGadtProofs :: UniqSupply -> LiftingContext -> [(TyVar, GadtProofStep)]
                -> ([CoVar], UniqSupply)
buildGadtProofs us lc binders = (cvs, rest)
  where
    ((rest, _), cvs) = mapAccumL build (us, lc) binders
    build (supply, lc) (tv, step) =
      let (unique, rest) = takeUniqFromSupply supply
          field = step lc
          cv = mkCoVar (mkSystemVarName unique (fsLit "ck")) (fst field)
      in ((rest, extendGadtProof lc tv field cv), cv)

-- | The initial lifting context, ordered binder steps, and remaining fields.
gadtKindTransport_maybe
  :: [EqSpec] -> Maybe (LiftingContext, [(TyVar, GadtProofStep)], [GadtProofStep])
gadtKindTransport_maybe spec@(_:_:_)
  | not (null prefix), not (null indices)
  = do { binders <- sequence binder_steps
       ; fields <- traverse (transport prefix) indices
       ; return (emptyLiftingContext in_scope, binders, fields) }
  where
    (homogeneous, suffix) = span isHomogeneousEqSpec spec
    needed = tyCoVarsOfTypes [tyVarKind (eqSpecTyVar eq) | eq <- suffix, not (isHomogeneousEqSpec eq)]
    last_needed = last (0 : [i | (i, eq) <- zip [1..] suffix, eqSpecTyVar eq `elemVarSet` needed])
    (extra, indices) = splitAt last_needed suffix
    prefix = homogeneous ++ extra

    (_, binder_steps) = mapAccumL plan_step [] prefix
    plan_step prev eq = (eq : prev, (,) (eqSpecTyVar eq) <$> transport prev eq)
    in_scope = mkInScopeSet (tyCoVarsOfTypes (map eqSpecType spec ++ map (tyVarKind . eqSpecTyVar) spec))

    transport earlier (EqSpec tv rhs_index)
      | lhs_kind `eqType` rhs_kind
      = Just (const (mkNomEqPred lhs_index rhs_index, Nothing))
      | canLiftGadtKind lhs_kind
      , allVarSet independent (tyCoVarsOfType lhs_kind)
      , substTyWithInScope in_scope kvs rhses lhs_kind `eqType` rhs_kind
      = Just $ \lc ->
          let kind_co = liftCoSubst Nominal lc lhs_kind
          in if isTyVarTy rhs_index
             then ( mkNomEqPred (mkCastTy lhs_index kind_co) rhs_index
                  , Just (Left (mkGReflRightCo Nominal lhs_index kind_co)) )
             else ( mkNomEqPred lhs_index (mkCastTy rhs_index (mkSymCo kind_co))
                  , Just (Right (mkGReflLeftCo Nominal rhs_index (mkSymCo kind_co))) )
      | otherwise
      = Nothing
      where
        (kvs, rhses) = unzip (map eqSpecPair earlier)
        refined = mkVarSet kvs
        independent v = isTyVar v &&
          (v `elemVarSet` refined || disjointVarSet refined (expandedTyVars (tyVarKind v)))
        lhs_index = mkTyVarTy tv
        lhs_kind = tyVarKind tv
        rhs_kind = typeKind rhs_index

        canLiftGadtKind (TyVarTy {}) = True
        canLiftGadtKind (LitTy {}) = True
        canLiftGadtKind (AppTy f a) = canLiftGadtKind f && canLiftGadtKind a
        canLiftGadtKind (TyConApp _ args) = all canLiftGadtKind args
        canLiftGadtKind (FunTy _ ma mult arg res) =
          canLiftGadtKind ma && canLiftGadtKind mult && canLiftGadtKind arg && canLiftGadtKind res
        canLiftGadtKind (ForAllTy ma (Bndr b _) body) =
          isTyVar b && canLiftGadtKind ma && canLiftGadtKind (varType b) && canLiftGadtKind body
        canLiftGadtKind (CastTy ty co) =
          canLiftGadtKind ty && allVarSet independent (tyCoVarsOfCo co)
        canLiftGadtKind _ = False

        expandedTyVars ty
          | Just ty' <- coreView ty = expandedTyVars ty'
        expandedTyVars (TyVarTy v) = unitVarSet v
        expandedTyVars (AppTy f a) = expandedTyVars f `unionVarSet` expandedTyVars a
        expandedTyVars (TyConApp _ args) = mapUnionVarSet expandedTyVars args
        expandedTyVars (FunTy _ ma mult arg res) =
          expandedTyVars ma `unionVarSet` expandedTyVars mult
            `unionVarSet` expandedTyVars arg `unionVarSet` expandedTyVars res
        expandedTyVars (ForAllTy ma (Bndr b _) body) =
          expandedTyVars ma `unionVarSet` expandedTyVars (varType b)
            `unionVarSet` delVarSet (expandedTyVars body) b
        expandedTyVars (CastTy ty co) = expandedTyVars ty `unionVarSet` tyCoVarsOfCo co
        expandedTyVars (CoercionTy co) = tyCoVarsOfCo co
        expandedTyVars ty = tyCoVarsOfType ty
gadtKindTransport_maybe _ = Nothing

-- | Can this EqSpec be represented directly by a homogeneous primitive
-- equality?
isHomogeneousEqSpec :: EqSpec -> Bool
isHomogeneousEqSpec (EqSpec tv rhs) = tyVarKind tv `eqType` typeKind rhs

-- | Extend a lifting context with the original equality represented by a binder.
extendGadtProof :: LiftingContext -> TyVar -> GadtProofField -> CoVar -> LiftingContext
extendGadtProof lc tv field cv =
  extendLiftingContextAndInScope lc tv (restoreGadtProof id field (mkCoVarCo cv))

-- | Use the inverse transport to recover the original endpoints.
restoreGadtProof :: (Coercion -> Coercion) -> GadtProofField -> Coercion -> Coercion
restoreGadtProof _ (_, Nothing) co = co
restoreGadtProof inst (_, Just (Left before)) co = inst before `mkTransCo` co
restoreGadtProof inst (_, Just (Right after)) co = co `mkTransCo` inst after

-- | The worker proof binders and the types of its remaining proof fields.
dataConGadtProof_maybe :: DataCon -> Maybe ([CoVar], ThetaType)
dataConGadtProof_maybe con = do
  (_, cvs, _, fields) <- dataConGadtFields_maybe con
  return (cvs, map fst fields)

-- | Validate the stored binders in worker order and reconstruct each field.
dataConGadtFields_maybe :: DataCon -> Maybe ([TyVar], [CoVar], [GadtProofField], [GadtProofField])
dataConGadtFields_maybe (MkData { dcExTyCoVars = exs, dcEqSpec = spec })
  | (source_exs, cvs@(_:_)) <- span isTyVar exs
  = do { (initial, binders, fields) <- gadtKindTransport_maybe spec
       ; (lc, bound_fields) <- check initial binders cvs
       ; return (source_exs, cvs, bound_fields, map ($ lc) fields) }
  where
    check lc [] [] = Just (lc, [])
    check lc ((tv, step) : bs) (cv : rest)
      | isCoVar cv, let field = step lc, varType cv `eqType` fst field
      = do { (lc', fields) <- check (extendGadtProof lc tv field cv) bs rest
           ; return (lc', field : fields) }
    check _ _ _ = Nothing
dataConGadtFields_maybe _ = Nothing

-- | Recover the source equalities from the proofs bound in a GADT pattern.
-- The caller supplies the instantiated universal and source existential
-- arguments in order and the Givens in worker order. The result only
-- contains the restored EqSpec proofs.
-- See Note [Kind evidence in GADT workers].
dataConGadtSourceCoercions_maybe :: DataCon -> [Type] -> [EvVar] -> Maybe [Coercion]
dataConGadtSourceCoercions_maybe con source_tys evs = do
  (source_exs, cvs, bound_fields, fields) <- dataConGadtFields_maybe con
  let (prefix_evs, rest_evs) = splitAtList cvs evs
      (index_evs, context_evs) = splitAtList fields rest_evs
      proof_evs = prefix_evs ++ index_evs
      subst = foldl2 extendCvSubstWithClone
                (zipTvSubst (dataConUnivTyVars con ++ source_exs) source_tys)
                cvs prefix_evs
  assertPpr (all isCoVar proof_evs && prefix_evs `equalLength` cvs
             && index_evs `equalLength` fields
             && context_evs `equalLength` dataConOtherTheta con)
            (ppr con $$ ppr evs) $
    return (zipWith (restoreGadtProof (substCo subst))
                    (bound_fields ++ fields) (map mkCoVarCo proof_evs))

{- Note [Kind evidence in GADT workers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A source GADT can have earlier EqSpecs that relate the kinds of its
later index EqSpecs. The source EqSpecs follow the order of the
universal binders. Bind the initial homogeneous proofs as existential
CoVars. If a later kind mentions a refined index, extend this prefix
through the proof for that index. Build each binder using earlier
binders only. The wrapper supplies reflexive proofs in source order.

Check that substituting earlier EqSpecs into each heterogeneous
index kind gives the kind of the other index. Lift their nominal
proofs over the kind. A transported binder supplies a homogeneous
proof. Compose it with its inverse transport to extend the lifting
context with the original endpoints. For a later kind At a, the
lift can then use the proof for a as well as the proof for its kind.

When the right index is a type variable, keep the existing
left-hand cast. Otherwise use the symmetry of the kind proof to
cast the right index. The endpoint opposite the cast stays a
canonical left-hand side for the solver. See (EIK3) in Note
[Equalities with heterogeneous kinds] in GHC.Tc.Solver.Equality.
Pattern synonym inference composes the worker proof with the inverse
transport. The resulting coercion can use the local kind proof, but its
endpoints are the source EqSpec endpoints and can appear in a signature.

Preserve source existential TyVars before the synthesized CoVars.
A proof can mention a source existential, so the wrapper and the
matcher instantiate source existentials first. Put the proof fields
before the source context dictionaries and ordinary fields. The
wrapper skips the remaining proof fields before applying unboxers to
the dictionaries and fields. Pattern synonym inference restores the
proof prefix and retains the source context evidence verbatim.
The index kind can contain nested type-variable foralls, arrows, and
type constructor applications. ForAllCo relates each binder kind with an
earlier proof and uses that proof at occurrences of the binder in the
body. See Note [ForAllCo] in GHC.Core.TyCo.Rep.
The free variables of the index kind must be type variables. Each variable
must have an earlier proof in scope or an expanded kind independent of
those proofs.

Keep the source EqSpecs for the source constructor signature and
pattern-match oracle. The interface records the worker binders in
ifConExTCvs. They must have the predicates of the supported prefix in
order. The reader uses the EqSpecs to reconstruct the same index proof
fields. HEq# has its own wired-in telescope and has no EqSpecs.
See 'GHC.Settings.Constants.hiVersion' for the interface gate.
-}

instance Outputable EqSpec where
  ppr (EqSpec tv ty) = ppr (tv, ty)

instance Outputable ConTeleBndr where
  ppr (ConTeleBndr after var vis)
    = ppr after <> colon <+> ppr vis <+> ppr var <+> dcolon <+> ppr (varType var)

{- Note [Bangs on data constructor arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  data T = MkT !Int {-# UNPACK #-} !Int Bool

When compiling the module, GHC will decide how to represent
MkT, depending on the optimisation level, and settings of
flags like -funbox-small-strict-fields.

Terminology:
  * HsSrcBang:  What the user wrote
                Constructors: HsSrcBang

  * HsImplBang: What GHC decided
                Constructors: HsLazy, HsStrict, HsUnpack

* If T was defined in this module, MkT's dcSrcBangs field
  records the [HsSrcBang] of what the user wrote; in the example
    [ HsSrcBang _ NoSrcUnpack SrcStrict
    , HsSrcBang _ SrcUnpack SrcStrict
    , HsSrcBang _ NoSrcUnpack NoSrcStrictness]

* However, if T was defined in an imported module, the importing module
  must follow the decisions made in the original module, regardless of
  the flag settings in the importing module.
  Also see Note [Bangs on imported data constructors] in GHC.Types.Id.Make

* The dcImplBangs field records the [HsImplBang]
  If T was defined in this module, Without -O the dcImplBangs might be
    [HsStrict _, HsStrict _, HsLazy]
  With -O it might be
    [HsStrict _, HsUnpack _, HsLazy]
  With -funbox-small-strict-fields it might be
    [HsUnpack, HsUnpack _, HsLazy]
  With -XStrictData it might be
    [HsStrict _, HsUnpack _, HsStrict _]

* Core passes will often need to know whether the DataCon worker or wrapper in
  an application is strict in some (lifted) field or not. This is tracked in the
  demand signature attached to a DataCon's worker resp. wrapper Id.

  So if you've got a DataCon dc, you can get the demand signature by
  `idDmdSig (dataConWorkId dc)` and make out strict args by testing with
  `isStrictDmd`. Similarly, `idDmdSig <$> dataConWrapId_maybe dc` gives
  you the demand signature of the wrapper, if it exists.

  These demand signatures are set in GHC.Types.Id.Make.mkDataConWorkId,
  computed from the single source of truth `dataConRepStrictness`, which is
  generated from `dcStricts`.
  Note that `dataConRepStrictness` lines up 1-1 with `idDmdSig (dataConWorkId dc)`.

Note [Detecting useless UNPACK pragmas]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We want to issue a warning when there's an UNPACK pragma in the source code,
but we decided not to unpack.
However, when compiling with -O0, we never unpack, and that'd generate
spurious warnings.
Therefore, we remember in HsStrict a boolean flag, whether we _could_
have unpacked. This flag is set in GHC.Types.Id.Make.dataConSrcToImplBang.
Then, in GHC.Tc.TyCl.checkValidDataCon (sub-function check_bang),
if the user wrote an `{-# UNPACK #-}` pragma (i.e. HsSrcBang contains SrcUnpack)
we consult HsImplBang:

  HsUnpack _     => field unpacked, no warning
                    Example: data T = MkT {-# UNPACK #-} !Int   [with -O]
  HsStrict True  => field not unpacked because -O0, no warning
                    Example: data T = MkT {-# UNPACK #-} !Int   [with -O0]
  HsStrict False => field not unpacked, warning
                    Example: data T = MkT {-# UNPACK #-} !(Int -> Int)
  HsLazy         => field not unpacked, warning
                    This can happen in two scenarios:

                    1) UNPACK without a bang
                    Example: data T = MkT {-# UNPACK #-} Int
                    This will produce a warning about missing ! before UNPACK.

                    2) UNPACK of an unlifted datatype
                    Because of bug #20204, we currently do not unpack type T,
                    and therefore issue a warning:
                    type IntU :: UnliftedType
                    data IntU = IntU Int#
                    data T = Test {-# UNPACK #-} IntU

The boolean flag is used only for this warning.
See #11270 for motivation.

************************************************************************
*                                                                      *
\subsection{Instances}
*                                                                      *
************************************************************************
-}

instance Eq DataCon where
    a == b = getUnique a == getUnique b
    a /= b = getUnique a /= getUnique b

instance Uniquable DataCon where
    getUnique = dcUnique

instance NamedThing DataCon where
    getName = dcName

instance Outputable DataCon where
    ppr con = ppr (dataConName con)

instance OutputableBndr DataCon where
    pprInfixOcc con = pprInfixName (dataConName con)
    pprPrefixOcc con = pprPrefixName (dataConName con)

instance Data.Data DataCon where
    -- don't traverse?
    toConstr _   = abstractConstr "DataCon"
    gunfold _ _  = error "gunfold"
    dataTypeOf _ = mkNoRepType "DataCon"

instance Outputable HsSrcBang where
    ppr (HsSrcBang _ prag mark) = ppr prag <+> ppr mark

instance Outputable HsImplBang where
    ppr HsLazy                  = text "Lazy"
    ppr (HsUnpack Nothing)      = text "Unpacked"
    ppr (HsUnpack (Just co))    = text "Unpacked" <> parens (ppr co)
    ppr (HsStrict b)            = text "StrictNotUnpacked" <> parens (ppr b)

instance Outputable StrictnessMark where
    ppr MarkedStrict    = text "!"
    ppr NotMarkedStrict = empty

instance Binary StrictnessMark where
    put_ bh NotMarkedStrict = putByte bh 0
    put_ bh MarkedStrict    = putByte bh 1
    get bh =
      do h <- getByte bh
         case h of
           0 -> return NotMarkedStrict
           1 -> return MarkedStrict
           _ -> panic "Invalid binary format"

-- | Compare strictness annotations
eqHsBang :: HsImplBang -> HsImplBang -> Bool
eqHsBang HsLazy               HsLazy              = True
eqHsBang (HsStrict _)         (HsStrict _)        = True
eqHsBang (HsUnpack Nothing)   (HsUnpack Nothing)  = True
eqHsBang (HsUnpack (Just c1)) (HsUnpack (Just c2))
  = eqType (coercionType c1) (coercionType c2)
eqHsBang _ _                                       = False

isBanged :: HsImplBang -> Bool
isBanged (HsUnpack {}) = True
isBanged (HsStrict {}) = True
isBanged HsLazy        = False

isUnpacked :: HsImplBang -> Bool
isUnpacked (HsUnpack {}) = True
isUnpacked (HsStrict {}) = False
isUnpacked HsLazy        = False

isSrcStrict :: SrcStrictness -> Bool
isSrcStrict SrcStrict = True
isSrcStrict _ = False

isSrcUnpacked :: SrcUnpackedness -> Bool
isSrcUnpacked SrcUnpack = True
isSrcUnpacked _ = False

isMarkedStrict :: StrictnessMark -> Bool
isMarkedStrict NotMarkedStrict = False
isMarkedStrict _               = True   -- All others are strict

cbvFromStrictMark :: StrictnessMark -> CbvMark
cbvFromStrictMark NotMarkedStrict = NotMarkedCbv
cbvFromStrictMark MarkedStrict = MarkedCbv


{- *********************************************************************
*                                                                      *
\subsection{Construction}
*                                                                      *
********************************************************************* -}

-- | Build a new data constructor
mkDataCon :: Name
          -> Bool               -- ^ Is the constructor declared infix?
          -> TyConRepName       -- ^  TyConRepName for the promoted TyCon
          -> [HsSrcBang]        -- ^ Strictness/unpack annotations, from user
          -> [HsImplBang]       -- ^ Strictness/unpack annotations, as inferred by the compiler
          -> [StrictnessMark]   -- ^ Strictness marks for the DataCon worker's fields in Core
          -> [FieldLabel]       -- ^ Field labels for the constructor,
                                -- if it is a record, otherwise empty
          -> [TyVar]            -- ^ Universals.
          -> [TyCoVar]          -- ^ Existentials.
          -> ConcreteTyVars
                                -- ^ TyVars which must be instantiated with
                                -- concrete types
          -> [TyVarBinder]      -- ^ User-written 'TyVarBinder's
          -> [EqSpec]           -- ^ GADT equalities
          -> KnotTied ThetaType -- ^ Theta-type occurring before the arguments proper
          -> [KnotTied (Scaled Type)]    -- ^ Original argument types
          -> KnotTied Type      -- ^ Original result type
          -> PromDataConInfo    -- ^ See comments on 'GHC.Core.TyCon.PromDataConInfo'
          -> KnotTied TyCon     -- ^ Representation type constructor
          -> ConTag             -- ^ Constructor tag
          -> ThetaType          -- ^ The "stupid theta", context of the data
                                -- declaration e.g. @data Eq a => T a ...@
          -> Id                 -- ^ Worker Id
          -> DataConRep         -- ^ Representation
          -> DataCon
  -- Can get the tag from the TyCon

mkDataCon = mkDataConWithRetainedArgs []

-- | Build a constructor with its existing retained-field layout.
mkDataConWithRetainedArgs :: [Maybe Id] -- ^ Retained binders, aligned with original fields
          -> Name
          -> Bool               -- ^ Is the constructor declared infix?
          -> TyConRepName       -- ^  TyConRepName for the promoted TyCon
          -> [HsSrcBang]        -- ^ Strictness/unpack annotations, from user
          -> [HsImplBang]       -- ^ Strictness/unpack annotations, as inferred by the compiler
          -> [StrictnessMark]   -- ^ Strictness marks for the DataCon worker's fields in Core
          -> [FieldLabel]       -- ^ Field labels for the constructor,
                                -- if it is a record, otherwise empty
          -> [TyVar]            -- ^ Universals.
          -> [TyCoVar]          -- ^ Existentials.
          -> ConcreteTyVars
                                -- ^ TyVars which must be instantiated with
                                -- concrete types
          -> [TyVarBinder]      -- ^ User-written 'TyVarBinder's
          -> [EqSpec]           -- ^ GADT equalities
          -> KnotTied ThetaType -- ^ Theta-type occurring before the arguments proper
          -> [KnotTied (Scaled Type)]    -- ^ Original argument types
          -> KnotTied Type      -- ^ Original result type
          -> PromDataConInfo    -- ^ See comments on 'GHC.Core.TyCon.PromDataConInfo'
          -> KnotTied TyCon     -- ^ Representation type constructor
          -> ConTag             -- ^ Constructor tag
          -> ThetaType          -- ^ The "stupid theta", context of the data
                                -- declaration e.g. @data Eq a => T a ...@
          -> Id                 -- ^ Worker Id
          -> DataConRep         -- ^ Representation
          -> DataCon
  -- Can get the tag from the TyCon

mkDataConWithRetainedArgs binders = mkDataConWithTelescope (LegacyConOrder 0) binders [] []

-- | Build a constructor with an ordered source telescope.
-- See Notes [Terminal constructor type arguments] and [Retained constructor field telescopes].
mkDataConWithTelescope :: ConSourceOrder -- ^ Constructor argument order
          -> [Maybe Id]               -- ^ Retained binders, aligned with original fields
          -> [ConTeleBndr]            -- ^ Binders from the source telescope
          -> [CoVar]                  -- ^ Worker-only EqSpec proof suffix
          -> Name
          -> Bool               -- ^ Is the constructor declared infix?
          -> TyConRepName       -- ^  TyConRepName for the promoted TyCon
          -> [HsSrcBang]        -- ^ Strictness/unpack annotations, from user
          -> [HsImplBang]       -- ^ Strictness/unpack annotations, as inferred by the compiler
          -> [StrictnessMark]   -- ^ Strictness marks for the DataCon worker's fields in Core
          -> [FieldLabel]       -- ^ Field labels for the constructor,
                                -- if it is a record, otherwise empty
          -> [TyVar]            -- ^ Universals.
          -> [TyCoVar]          -- ^ Existentials.
          -> ConcreteTyVars
                                -- ^ TyVars which must be instantiated with
                                -- concrete types
          -> [TyVarBinder]      -- ^ User-written 'TyVarBinder's
          -> [EqSpec]           -- ^ GADT equalities
          -> KnotTied ThetaType -- ^ Theta-type occurring before the arguments proper
          -> [KnotTied (Scaled Type)]    -- ^ Original argument types
          -> KnotTied Type      -- ^ Original result type
          -> PromDataConInfo    -- ^ See comments on 'GHC.Core.TyCon.PromDataConInfo'
          -> KnotTied TyCon     -- ^ Representation type constructor
          -> ConTag             -- ^ Constructor tag
          -> ThetaType          -- ^ The "stupid theta", context of the data
                                -- declaration e.g. @data Eq a => T a ...@
          -> Id                 -- ^ Worker Id
          -> DataConRep         -- ^ Representation
          -> DataCon
  -- Can get the tag from the TyCon

mkDataConWithTelescope source_order arg_binders tele_bndrs result_proofs name declared_infix prom_info
          arg_stricts  -- Must match orig_arg_tys 1-1
          impl_bangs   -- Must match orig_arg_tys 1-1
          str_marks    -- Must be empty or match dataConRepArgTys 1-1
          fields
          univ_tvs ex_tvs conc_tvs user_tvbs
          eq_spec theta
          orig_arg_tys orig_res_ty rep_info rep_tycon tag
          stupid_theta work_id rep
-- Warning: mkDataCon is not a good place to check certain invariants.
-- If the programmer writes the wrong result type in the decl, thus:
--      data T a where { MkT :: S }
-- then it's possible that the univ_tvs may hit an assertion failure
-- if you pull on univ_tvs.  This case is checked by checkValidDataCon,
-- so the error is detected properly... it's just that assertions here
-- are a little dodgy.

  = con
  where
    valid_retained_args
      = arg_binders `equalLength` orig_arg_tys
        && all isTyVar ex_tvs && valid_theta && null stupid_theta
        && (null tele_bndrs
            || validConTeleBndrs (univ_tvs ++ ex_tvs) arg_binders tele_bndrs)
        && (case source_order of
              LegacyConOrder 0 -> True
              _ -> False)
        && valid_record && (isVanillaAlgTyCon rep_tycon || isDataFamInstTyCon rep_tycon)
        && not (isTypeDataTyCon rep_tycon)
        && isLiftedTypeKind (tyConResKind rep_tycon)
        && valid_unpacks
        && valid_fields emptyVarSet arg_binders orig_arg_tys
        && valid_result

    family_inst = isDataFamInstTyCon rep_tycon

    valid_theta
      | family_inst = validRetainedFamilyConTheta theta
      | otherwise   = validRetainedConTheta theta

    valid_record
      | null fields = True
      | any isJust arg_binders
      , any isNothing arg_binders
      = fields `equalLength` orig_arg_tys
        && all (isValidRetainedRecordParamKind . varType) univ_tvs
        && map binderVar user_tvbs == univ_tvs && null ex_tvs && null eq_spec && null theta
      | otherwise = False

    valid_result
      | null eq_spec
      = not (anyFreeVarsOfType isId orig_res_ty)
        && valid_universals
           -- A family wrapper casts the worker result to the public family.
           -- Other wrappers reorder, bind a telescope, or unbox fields.
           -- See Note [Retained constructor field telescopes] and
           -- Note [Unpacked ordinary fields in retained constructors].
        && case rep of
             NoDataConRep -> not (isDataFamInstTyCon rep_tycon) && null tele_bndrs
                             && binderVars user_tvbs == univ_tvs ++ ex_tvs
                             && not (any isUnpacked impl_bangs)
                             && all isCoreTyLamForAllTyFlag (binderFlags user_tvbs)
             _ -> isDataFamInstTyCon rep_tycon || binderVars user_tvbs /= univ_tvs ++ ex_tvs
                  || not (null tele_bndrs)
                  || any isUnpacked impl_bangs
                  || any (not . isCoreTyLamForAllTyFlag) (binderFlags user_tvbs)
      | otherwise
      = validRetainedResultEqSpec family_inst
          univ_tvs [b | Just b <- arg_binders] late_tvs eq_spec
        && valid_result_ty
        && valid_universals
        && (not (dataConHasRetainedResult con)
            || all (not . anyFreeVarsOfType isId . scaledMult) orig_arg_tys)
        && case rep of { DCR {} -> True; _ -> False }
      where
        result_subst = mkTvSubstPrs (map eqSpecPair eq_spec)
        result_args = substTyCoVars result_subst univ_tvs
        valid_result_ty
          | family_inst = orig_res_ty `eqType` mkFamilyTyConApp rep_tycon result_args
          | Just (parent, args) <- splitTyConApp_maybe orig_res_ty
          = parent == rep_tycon && eqTypes args result_args
          | otherwise = False
        late_tvs = mkVarSet [tv | ConTeleBndr _ tv _ <- tele_bndrs, isTyVar tv]

    valid_universals
      = ((null theta && (null ex_tvs || (not family_inst && null eq_spec)))
         || user_tvs == expected_user_tvs || not (null tele_bndrs))
        && all isTyVar univ_tvs && all isTyVar ex_tvs && all isTyVar user_tvs
        && sizeVarSet univ_set == length univ_tvs
        && sizeVarSet ex_set == length ex_tvs
        && disjointVarSet univ_set ex_set
        && sizeVarSet (mkVarSet user_tvs) == length user_tvs
        && checkDataConTyVars con
      where
        user_tvs = binderVars user_tvbs
        expected_user_tvs = filter (`notElem` map eqSpecTyVar eq_spec) univ_tvs ++ ex_tvs
        univ_set = mkVarSet univ_tvs
        ex_set   = mkVarSet ex_tvs

    valid_unpacks
      = all valid_src_bang (zip arg_binders arg_stricts)
        && all valid_impl_bang (zip3 arg_binders orig_arg_tys impl_bangs)
    valid_src_bang (Just _, HsSrcBang _ unpack _) = not (isSrcUnpacked unpack)
    valid_src_bang _ = True
    valid_impl_bang (mb, Scaled _ ty, HsUnpack{})
      = canUnpackRetainedField con mb ty
    valid_impl_bang _ = True

    valid_fields _ [] [] = True
    valid_fields scope (mb : bs) (Scaled mult ty : tys)
      = isLiftedTypeKind (typeKind ty)
        && not (anyFreeVarsOfType (\v -> isId v && not (v `elemVarSet` scope)) ty)
        && case mb of
             Nothing -> valid_fields scope bs tys
             Just b  -> isNativeRetainedField b && isManyTy mult
                        && valid_indexed_field ty
                        && varType b `eqType` ty
                        && not (b `elemVarSet` mkVarSet (univ_tvs ++ ex_tvs))
                        && not (b `elemVarSet` scope)
                        && valid_fields (extendVarSet scope b) bs tys
    valid_fields _ _ _ = False

    valid_indexed_field ty
      | isNativeIndexType ty || isTyVarTy ty = True
      | isNativeIndexedFieldDomain ty
      , TyConApp tc _ <- coreFullView ty
      = all (valid_indexed_con tc) (tyConDataCons tc)
      | otherwise = True

    valid_indexed_con tc dc
      | (univs, exs, specs, [], fields, _) <- dataConFullSig dc
      , all isTyVar exs
      , null (dataConStupidTheta dc)
      , dataConRepArity dc == length specs + length fields
      , all (not . isBanged) (dataConImplBangs dc)
      , all (\spec -> tyVarKind (eqSpecTyVar spec) `eqType` typeKind (eqSpecType spec)) specs
      , all (\tv -> all (not . anyFreeVarsOfType (== tv) . varType) (univs ++ exs))
            (map eqSpecTyVar specs)
      = case specs of
          [] -> not (null exs)
                || any (\c -> not (null (dcEqSpec c)) || not (null (dataConExTyCoVars c)))
                       (tyConDataCons tc)
                || (all (\c -> isVanillaDataCon c && null (dataConRepArgBinders c)
                               && isNothing (dataConWrapId_maybe c)) (tyConDataCons tc)
                    && not (isNativeIndexGenericTyCon tc))
          _  -> not (null fields) || not (null exs)
                || all (noFreeVarsOfType . eqSpecType) specs
                || is_diagonal dc
      | otherwise = False

    is_diagonal dc
      | (univs, [], specs@(_ : _), [], [], _) <- dataConFullSig dc
      , let eq_tvs = map eqSpecTyVar specs
            non_eq_univs = [tv | tv <- univs, tv `notElem` eq_tvs]
            mentions_univ spec
              = not (noFreeVarsOfType (eqSpecType spec))
                && not (anyFreeVarsOfType (`notElem` non_eq_univs) (eqSpecType spec))
      = any mentions_univ specs
        && all (\spec -> noFreeVarsOfType (eqSpecType spec) || mentions_univ spec) specs
      | otherwise = False

    is_vanilla = null ex_tvs && null eq_spec && null theta && null tele_bndrs
    str_marks' | not $ any isMarkedStrict str_marks = []
               | otherwise = replicate (count isCoVar ex_tvs) NotMarkedStrict ++ str_marks

    con = MkData {dcName = name, dcUnique = nameUnique name,
                  dcVanilla = is_vanilla, dcInfix = declared_infix,
                  dcUnivTyVars = univ_tvs,
                  dcExTyCoVars = ex_tvs,
                  dcConcreteTyVars = conc_tvs,
                  dcUserTyVarBinders = user_tvbs,
                  dcSourceOrder = source_order,
                  dcEqSpec = eq_spec,
                  dcOtherTheta = theta,
                  dcStupidTheta = stupid_theta,
                  dcOrigArgBinders = arg_binders,
                  dcTeleBndrs = tele_bndrs,
                  dcRetainedResultProofs = result_proofs,
                  dcOrigArgTys = orig_arg_tys, dcOrigResTy = orig_res_ty,
                  dcRepTyCon = rep_tycon,
                  dcSrcBangs = arg_stricts, dcImplBangs = impl_bangs,
                  dcStricts = str_marks',
                  dcFields = fields, dcTag = tag, dcRepType = rep_ty,
                  dcWorkId = work_id,
                  dcRep = rep,
                  dcSourceArity = length orig_arg_tys,
                  dcRepArity = length rep_arg_tys + count isCoVar ex_tvs,
                  dcPromoted = promoted,
                  dcNativeIndexedGadtSpecs = nativeIndexedGadtSpecsUncached con }

        -- The 'arg_stricts' passed to mkDataCon are simply those for the
        -- source-language arguments.  We add extra ones for the
        -- dictionary arguments right here.

    rep_arg_tys = dataConRepArgTys con

    bind_result_proofs
      | null result_proofs = mkScaledFunctionTysU (map unrestricted (eqSpecPreds eq_spec))
      | otherwise = mkTyCoInvForAllTys [(unmatchableDataConTy, cv) | cv <- result_proofs]

    rep_ty
      | not (null arg_binders), not valid_retained_args
      = pprPanic "mkDataConWithTelescope: invalid retained telescope" (ppr name)
      | null arg_binders, not (null tele_bndrs)
      = pprPanic "mkDataConWithTelescope: telescope binders without retained fields" (ppr name)
      | dataConHasLateEvidence con
      = mkInfForAllTys [(unmatchableDataConTy, tv) | tv <- univ_tvs] $
        mkTyCoInvForAllTys [(unmatchableDataConTy, tv) | tv <- ex_tvs] $
        mkInvisFunTys theta $
        -- The worker binds a required type binder with a Specified forall.
        -- See Note [Flag cast in data con wrappers].
        let rep_tele = dataConRepTeleBndrs con
            rep_ev_positions = [ctb_after b | b <- rep_tele, not (isTyVar (ctb_var b))]
            non_eq_rep_tys = drop (length theta) (take (length rep_arg_tys - length eq_spec) rep_arg_tys)
            rep_field_tys = stripInterleaved rep_ev_positions non_eq_rep_tys
        in mkConTeleTys (dataConRepFieldBinders con) rep_field_tys
             [b { ctb_vis = coreTyLamForAllTyFlag } | b <- rep_tele] $
           bind_result_proofs $
           mkTyConApp rep_tycon (mkTyVarTys univ_tvs)
      | NoDataConRep <- rep, not (name `hasKey` heqDataConKey)
      = dataConWrapperTypeUnchecked con
        -- With no wrapper, the worker usually has the user-facing type.
      | not (null arg_binders)
      = mkInfForAllTys [(unmatchableDataConTy, tv) | tv <- univ_tvs] $
        mkTyCoInvForAllTys [(unmatchableDataConTy, tv) | tv <- ex_tvs] $
        mkInvisFunTys theta $
        mkRetainedArgTys (dataConRepFieldBinders con) (drop (length theta) rep_arg_tys) $
        mkTyConApp rep_tycon (mkTyVarTys univ_tvs)
      | otherwise
      = mkInfForAllTys [(unmatchableDataConTy, tv) | tv <- univ_tvs] $
        mkTyCoInvForAllTys [(unmatchableDataConTy, tv) | tv <- ex_tvs] $
        mkScaledFunctionTysU rep_arg_tys $
        mkTyConApp rep_tycon (mkTyVarTys univ_tvs)
        -- HEq# uses the worker telescope without a wrapper.
        -- See Note [The HEq# evidence telescope] in GHC.Builtin.WiredIn.Types.

      -- See Note [Promoted data constructors] in GHC.Core.TyCon
      -- and Note [Matchability of promoted constructor function fields].
    prom_tv_bndrs = [ mkNamedTyConBinder vis tv
                    | Bndr tv vis <- user_tvbs ]

    fresh_names = freshNames (map getName user_tvbs ++ map getName (univ_tvs ++ ex_tvs))
      -- fresh_names: make sure that the "anonymous" tyvars and promoted
      -- matchability tyvars don't clash in name or unique with the
      -- universal/existential ones.
    can_gen_prom_matchability
      = null arg_binders
        && null theta
        && not (isWiredInName name)
        && not (isTypeDataCon con)
        && not (isClassTyCon rep_tycon)
        && case source_order of
             LegacyConOrder 0 -> True
             _                -> False
    non_dep_lifted_univs
      = [ isLiftedTypeKind (tyVarKind tv)
          && not (any (elemVarSet tv . tyCoVarsOfType . tyVarKind) univ_tvs)
        | tv <- univ_tvs ]
    (prom_ma_tvs, prom_arg_tys, prom_res_kind, arg_fresh_names)
      | can_gen_prom_matchability
      = let (arg_tvs, prom_args, ns1) =
              generalisePromotedArgTys (dropList theta fresh_names) (map scaledThing orig_arg_tys)
            (res_tvs, res_kind, ns2) = case orig_res_ty of
              TyConApp tc res_args
                | not (null eq_spec)
                , length res_args == length non_dep_lifted_univs
                -> let go_res ns acc [] = (reverse acc, [], ns)
                       go_res ns acc ((ok, arg) : rest)
                         | ok = let (tvs1, [arg'], ns') = generalisePromotedArgTys ns [arg]
                                    (tvs2, args', ns'') = go_res ns' (reverse tvs1 ++ acc) rest
                                in (tvs2, arg' : args', ns'')
                         | otherwise =
                                let (tvs2, args', ns'') = go_res ns acc rest
                                in (tvs2, arg : args', ns'')
                       (rtvs, rargs, ns') = go_res ns1 [] (zip non_dep_lifted_univs res_args)
                   in (rtvs, mkTyConApp tc rargs, ns')
              _ -> ([], orig_res_ty, ns1)
        in (arg_tvs ++ res_tvs, prom_args, res_kind, ns2)
      | otherwise
      = ([], map scaledThing orig_arg_tys, orig_res_ty, dropList theta fresh_names)
    prom_ma_bndrs    = mkNamedTyConBinders Inferred prom_ma_tvs
    prom_arg_bndrs   = [ mkAnonTyConBinder (mkTyVar n t)
     {- Visible -}     | (n,t) <- arg_fresh_names `zip` prom_arg_tys ]
    late_tyvar_count = legacyConOrder source_order
    (early_prom_bndrs, late_prom_bndrs)
      | late_tyvar_count <= 0 = (prom_tv_bndrs, [])
      | otherwise = splitAt (length prom_tv_bndrs - late_tyvar_count) prom_tv_bndrs
    prom_bndrs
      | OrderedConArgs groups <- source_order
      = foldConSourceGroups (++) (const id) (++) groups prom_tv_bndrs theta prom_arg_bndrs []
      | otherwise = prom_ma_bndrs ++ early_prom_bndrs ++ prom_arg_bndrs ++ late_prom_bndrs
    promoted
      | null arg_binders
      = mkPromotedDataCon con name prom_info prom_bndrs
                         prom_res_kind (roles Representational) rep_info
      | Just telescope <- case promotedRetainedConFields con of
                            Just t  -> Just t
                            Nothing -> promotedRetainedRecordFields con
      , let (res_pairs, tele_bndrs) = telescope_binders [] telescope fresh_names
            all_bndrs = prom_tv_bndrs ++ tele_bndrs
            res_kind' = instRetainedFieldType res_pairs prom_res_kind
      = mkPromotedDataCon con name prom_info
          all_bndrs res_kind' (replicate (length all_bndrs) Nominal) rep_info
      | Just (bndrs, res_k, rls) <- promotedRetainedConTelescope con
      = mkPromotedDataCon con name prom_info bndrs res_k rls rep_info
      | otherwise
      = pprPanic "promoteDataCon: retained field telescope" (ppr name)

    -- Each retained field binds a named type variable that replaces its
    -- runtime Id in the kinds of later fields and in the result kind.
    -- See Note [Promoting one retained witness] and
    -- Note [Promoting retained constructors].
    telescope_binders pairs [] _ = (pairs, [])
    telescope_binders pairs ((mb_binder, ty) : rest) (n : ns)
      | Just binder <- mb_binder
      , let tv = mkTyVar n (instRetainedFieldType pairs ty)
            (res_pairs, rest_bndrs) = telescope_binders ((binder, mkTyVarTy tv) : pairs) rest ns
      = (res_pairs, mkNamedTyConBinder (retained_prom_vis binder) tv : rest_bndrs)
      | otherwise
      , let tv = mkTyVar n (instRetainedFieldType pairs ty)
            (res_pairs, rest_bndrs) = telescope_binders pairs rest ns
      = (res_pairs, mkAnonTyConBinder tv : rest_bndrs)
    telescope_binders _ _ [] = pprPanic "promoteDataCon: out of fresh names" (ppr name)

    retained_prom_vis binder
      | isInferredRetainedBinder binder  = Inferred
      | isInvisibleRetainedBinder binder = Specified
      | otherwise                        = Required

    roles field_role
      | OrderedConArgs groups <- source_order
      = foldConSourceGroups (\ts -> (replicate (length ts) Nominal ++)) (const id)
          (\fs -> (replicate (length fs) field_role ++)) groups prom_tv_bndrs theta prom_arg_bndrs []
      | late_tyvar_count > 0
      = map (const Nominal) early_prom_bndrs
        ++ map (const field_role) prom_arg_bndrs
        ++ map (const Nominal) late_prom_bndrs
      | otherwise
      = replicate (length prom_ma_tvs) Nominal
        ++ map (\tv -> if isTyVar tv then Nominal else Phantom) (univ_tvs ++ ex_tvs)
        ++ map (const field_role) (theta ++ map scaledThing orig_arg_tys)

{- Note [Promoting one retained witness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Keep the runtime witness as an Id in the worker and in patterns. The
promoted constructor instead binds a fresh required type variable of
the witness's domain. All the payload argument kinds use this variable.
Ordinary kind application substitutes the first argument into each
following argument kind.

The source and interface readers use the same shape check. A payload
type can mention the witness anywhere, as in `Vec a n`, `p n` or
`List (Ty n)`, and no other runtime Id. GHC Proposal #378 (section
4.9) puts no limit on where a later field mentions a retained binder.
promotedRetainedFields returns the source telescope itself: each
field's retained binder, if any, and its type. Each user replaces the
witness with instRetainedFieldType: the promoted kind uses the required
type variable, CorePrep uses a marker Id, and a record selector uses the
witness projection. The substitution is well kinded, because the
original field type is well typed. The result contains no runtime Ids.
The supported payload multiplicities affect the runtime constructor
only. Promotion does not supply any evidence that a runtime scrutinee
equals this promoted constructor.

This package shape has one retained binder, in the first field. Its users
take the first field as the only witness: pattern checking (check_fields in
GHC.Tc.Gen.Pat), nativeIndexType in GHC.Core.Type and the retained witness
tables in GHC.Tc.Gen.SourceTable. Records use the same shape. A constructor
with several retained fields is not a package, but it can still appear in
types. See Note [Promoting retained constructors].
-}

-- | Can this retained constructor use a checked promoted telescope?
-- See Note [Promoting one retained witness].
dataConHasPromotedRetained :: DataCon -> Bool
dataConHasPromotedRetained = isJust . promotedRetainedFields

{- Note [Promoting retained constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'promotedRetainedFields' checks the narrow 1-witness + 1+-payload package
shape with no result equalities, used by structural index domains
('isNativeIndexType'), records, CorePrep field naming, closed evaluation,
and the 'IfaceRetainedSiblings' interface tag.

'promotedRetainedConFields' generalizes pure type-level promotion to any
lazy retained constructor that has no post-field telescope binders
('dcTeleBndrs'), no class context, and no stupid theta. Each field type can
mention only the earlier retained fields. This admits:

  * Single-retained-field constructors with zero payloads (for example
    @MkSingle :: foreach (n :: Nat) -> Single@ and
    @MkWrap :: foreach (n :: Nat) -> Wrap n@).
  * Constructors with several retained fields, in any position (for example
    @PNode :: foreach (a :: Nat) -> foreach (b :: Nat) -> V a -> V b -> P@
    and @QNode :: foreach (a :: Nat) -> Nat -> foreach (b :: Nat) -> V b -> Q@).
  * Retained constructors with result equalities or computed result
    indices (for example @LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))@).

'promoteDataCon' replaces each retained field 'Id' by a fresh named type
variable in all later field kinds and in the result kind, so the promoted
kind contains no runtime 'Id's and no constraints. This path does not take
a constructor with equality contexts after a retained field ('dcTeleBndrs'
non-empty). 'promotedRetainedConTelescope' promotes those; see
Note [Promoting constructor telescopes with equalities].
-}

-- | Can this retained constructor be promoted into a type?
-- See Note [Promoting retained constructors].
dataConHasPromotedRetainedCon :: DataCon -> Bool
dataConHasPromotedRetainedCon = isJust . promotedRetainedConFields

-- | The source telescope of a retained constructor that can be promoted into
-- a type. See Note [Promoting retained constructors].
promotedRetainedConFields :: DataCon -> Maybe [(Maybe Id, Type)]
promotedRetainedConFields con
  | Just telescope <- promotedRetainedFields con
  = Just telescope
  | let binders = dataConRepArgBinders con
  , any isJust binders
  , null (dcTeleBndrs con)
  , all (not . isBanged) (dataConImplBangs con)
  , (univs, exs, eq_spec, [], fields, result) <- dataConFullSig con
  , binders `equalLength` fields
  , all isTyVar univs && all isTyVar exs
  , null (dataConStupidTheta con)
  , valid_user_tvbs univs exs eq_spec (dataConUserTyVarBinders con)
  , valid_fields [] (zip binders fields)
  , not (anyFreeVarsOfType (\v -> isId v && v `notElem` catMaybes binders) result)
  = Just (zip binders (map scaledThing fields))
  | otherwise = Nothing
  where
    -- A field type can mention only the earlier retained fields.
    valid_fields _ [] = True
    valid_fields earlier ((mb_binder, Scaled mult ty) : rest) =
      not (anyFreeVarsOfType (\v -> isId v && v `notElem` earlier) ty) &&
      case mb_binder of
        Just binder -> isManyTy mult && isLiftedTypeKind (typeKind ty)
                       && ty `eqType` varType binder
                       && valid_fields (binder : earlier) rest
        Nothing -> (isOneTy mult || isManyTy mult)
                   && not (hasHigherRankField ty)
                   && valid_fields earlier rest
    valid_user_tvbs univs exs eq_spec user_tvbs
      | null eq_spec
      = let expected = univs ++ exs
            actual = binderVars user_tvbs
        in actual `equalLength` expected && all (`elem` expected) actual
           && sizeVarSet (mkVarSet actual) == length actual
      | otherwise
      = let eq_tvs = map eqSpecTyVar eq_spec
            expected = filter (`notElem` eq_tvs) univs
            actual = binderVars user_tvbs
        in null exs && actual `equalLength` expected && all (`elem` expected) actual
           && sizeVarSet (mkVarSet actual) == length actual

{- Note [Promoting constructor telescopes with equalities]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor with post-field type or equality binders (dcTeleBndrs)
or a retained result EqSpec (dcEqSpec) promotes to a PromotedDataCon whose
TyConBinders mirror the constructor telescope:

  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n
  ==>
  'LTNat :: forall {m :: Nat} {n :: Nat} (z :: Nat) ->
            forall {cv :: n ~# plus m (S z)}. Cmp m n

  Framed :: foreach (k :: Nat) -> (n ~ S k) => Vec n Char -> Framed n
  ==>
  'Framed :: forall {n :: Nat} (k :: Nat) ->
             forall {cv :: n ~# S k}. Vec n Char -> Framed n

  LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))
  ==>
  'LTNatA :: forall {m :: Nat} (z :: Nat) -> CmpA m (plus m (S z))

Each retained field binds a fresh TyVar (Required for visible foreach,
Specified for invisible foreach, Inferred for inferred foreach) that replaces
its runtime Id in all later binder kinds, field types, and the result kind.
Each post-field TyVar binds a fresh TyVar with its substituted kind and source
visibility. Each post-field nominal equality CoVar binds an Inferred CoVar
with role Phantom. Core Lint permits vacuous matchable CoVar foralls
(see Note [Unused coercion variable in ForAllTy] in GHC.Core.TyCo.Rep).

At a type-level application of the promoted constructor, GHC instantiates
each invisible CoVar binder by emitting a Wanted nominal equality (via
unifyType), or in a type-family LHS pattern (HM_FamPat) by allocating a fresh
pattern CoVar quantified in CoAxBranch.cab_cvs. Ill-typed promotions fail to
solve the Wanted equality. Constructors with prefix contexts (dcOtherTheta)
or post-field class constraints remain unpromotable per GHC Proposal #547.
-}

-- | Can this retained constructor be promoted via its general telescope
-- (post-field type or equality binders, or a retained result EqSpec)?
-- See Note [Promoting constructor telescopes with equalities].
dataConHasPromotedRetainedTele :: DataCon -> Bool
dataConHasPromotedRetainedTele = isJust . promotedRetainedConTelescope

-- | Build promoted TyConBinders, result kind, and roles for a retained
-- constructor that has post-field type/equality binders or a retained result
-- EqSpec. Rejects prefix contexts and post-field class constraints.
-- See Note [Promoting constructor telescopes with equalities].
promotedRetainedConTelescope :: DataCon -> Maybe ([TyConBinder], Type, [Role])
promotedRetainedConTelescope con
  | not (null arg_binders)
  , not (null tele) || not (null eq_spec)
  , all (not . isBanged) (dataConImplBangs con)
  , null theta
  , null stupid_theta
  , all isTyVar ex_tvs
  , all (\b -> isTyVar (ctb_var b) || isCoVar (ctb_var b)) tele
  , all (not . hasHigherRankField . scaledThing) orig_arg_tys
  , let (bndrs, rls, res_k) = build_tele
  , not (anyFreeVarsOfType is_runtime_id res_k)
  , all (not . anyFreeVarsOfType is_runtime_id . varType . binderVar) bndrs
  = Just (bndrs, res_k, rls)
  | otherwise = Nothing
  where
    (univ_tvs, ex_tvs, eq_spec, theta, orig_arg_tys, orig_res_ty) = dataConFullSig con
    user_tvbs    = dataConUserTyVarBinders con
    stupid_theta = dataConStupidTheta con
    arg_binders  = dataConRepArgBinders con
    tele         = dataConTeleBndrs con

    is_runtime_id v = isId v && not (isCoVar v)

    prom_tv_bndrs = [mkNamedTyConBinder vis tv | Bndr tv vis <- user_tvbs]
    prom_tv_roles = map (const Nominal) prom_tv_bndrs

    fresh_names = freshNames (map getName user_tvbs
                              ++ map getName (univ_tvs ++ ex_tvs)
                              ++ map (getName . ctb_var) tele)

    build_tele =
      let init_subst = mkEmptySubst $ mkInScopeSet $
                         mkVarSet (binderVars user_tvbs ++ univ_tvs ++ ex_tvs)
          (pairs, tv_subst, body_bndrs, body_rls)
            = go 0 [] init_subst arg_binders (map scaledThing orig_arg_tys) tele fresh_names
          res_k = substTy tv_subst (instRetainedFieldType pairs orig_res_ty)
      in (prom_tv_bndrs ++ body_bndrs, prom_tv_roles ++ body_rls, res_k)

    go :: Int -> [(Id, Type)] -> Subst -> [Maybe Id] -> [Type] -> [ConTeleBndr] -> [Name]
       -> ([(Id, Type)], Subst, [TyConBinder], [Role])
    go n pairs tv_subst bs tys (ConTeleBndr after v vis : tl) (nm : nms)
      | after <= n
      , isTyVar v
      = let k' = substTy tv_subst (instRetainedFieldType pairs (tyVarKind v))
            tv' = mkTyVar nm k'
            tv_subst' = extendTvSubstAndInScope tv_subst v (mkTyVarTy tv')
            (pairs', tv_subst'', rest_bs, rest_rls)
              = go n pairs tv_subst' bs tys tl nms
        in (pairs', tv_subst'', mkNamedTyConBinder vis tv' : rest_bs, Nominal : rest_rls)
      | after <= n
      = let pred' = substTy tv_subst (instRetainedFieldType pairs (varType v))
            cv' = mkCoVar nm pred'
            (pairs', tv_subst', rest_bs, rest_rls)
              = go n pairs tv_subst bs tys tl nms
        in (pairs', tv_subst', mkNamedTyConBinder Inferred cv' : rest_bs, Phantom : rest_rls)
    go n pairs tv_subst (mb : bs) (ty : tys) tl (nm : nms)
      = let ty' = substTy tv_subst (instRetainedFieldType pairs ty)
            tv  = mkTyVar nm ty'
        in case mb of
             Just b ->
               let vis | inferredRetainedIdInfo (idInfo b)  = Inferred
                       | invisibleRetainedIdInfo (idInfo b) = Specified
                       | otherwise                          = Required
                   pairs' = (b, mkTyVarTy tv) : pairs
                   tv_subst' = extendSubstInScope tv_subst tv
                   (pairs'', tv_subst'', rest_bs, rest_rls)
                     = go (n + 1) pairs' tv_subst' bs tys tl nms
               in (pairs'', tv_subst'', mkNamedTyConBinder vis tv : rest_bs, Nominal : rest_rls)
             Nothing ->
               let (pairs', tv_subst', rest_bs, rest_rls)
                     = go (n + 1) pairs tv_subst bs tys tl nms
               in (pairs', tv_subst', mkAnonTyConBinder tv : rest_bs, Nominal : rest_rls)
    go _ pairs tv_subst [] [] [] _ = (pairs, tv_subst, [], [])
    go _ _ _ _ _ _ _ = pprPanic "promotedRetainedConTelescope: misaligned telescope" (ppr con)

-- | Does the promoted constructor need the sibling-field interface feature?
dataConHasPromotedRetainedSiblings :: DataCon -> Bool
dataConHasPromotedRetainedSiblings con =
    dataConSourceArity con > 2 && dataConHasPromotedRetained con

-- | Can 'con' be promoted into a type via 'promoteDataCon'?
-- Ordinary constructors (no retained binders) always promote. Retained
-- constructors promote when they have a supported field, record, or general
-- post-field telescope.
dataConCanPromote :: DataCon -> Bool
dataConCanPromote con
  = null (dataConRepArgBinders con)
    || dataConHasPromotedRetainedCon con
    || isJust (promotedRetainedRecordFields con)
    || dataConHasPromotedRetainedTele con

-- | True when 'dc' is the sole constructor of a non-newtype algebraic
-- datatype (not an unboxed tuple or sum) whose representation arguments are
-- non-empty and all coercion predicates ('isCoVarType').
-- See Note [Sizing zero-payload proof types] in GHC.Core.Unfold.
isZeroPayloadProofDataCon :: DataCon -> Bool
isZeroPayloadProofDataCon dc =
  isAlgTyCon tc
  && not (isNewTyCon tc)
  && not (isUnboxedTupleDataCon dc)
  && not (isUnboxedSumDataCon dc)
  && tyConSingleDataCon_maybe tc == Just dc
  && not (null rep_args)
  && all (isCoVarType . scaledThing) rep_args
  where
    tc       = dataConTyCon dc
    rep_args = dataConRepArgTys dc

-- | If 'ty' is headed by a single-constructor non-newtype algebraic 'TyCon'
-- whose sole constructor satisfies 'isZeroPayloadProofDataCon', return it.
-- Callers with stricter admissibility rules (for example rejecting family or
-- class TyCons) check those conditions explicitly on the returned 'DataCon'.
zeroPayloadProofDataCon_maybe :: Type -> Maybe DataCon
zeroPayloadProofDataCon_maybe ty = case splitTyConApp_maybe (coreFullView ty) of
  Just (tc, _)
    | Just dc <- tyConSingleDataCon_maybe tc
    , isZeroPayloadProofDataCon dc
    -> Just dc
  _ -> Nothing

-- | The source telescope of a retained constructor that can be promoted:
-- each field's retained binder, if any, and its type over the earlier
-- binders. See Note [Promoting one retained witness].
promotedRetainedFields :: DataCon -> Maybe [(Maybe Id, Type)]
promotedRetainedFields = promotedRetainedWitnessFields False

-- | The source telescope of a retained record constructor, including records
-- whose ordinary fields are strict or unpacked.
-- See Note [Unpacked ordinary fields in retained constructors].
promotedRetainedRecordFields :: DataCon -> Maybe [(Maybe Id, Type)]
promotedRetainedRecordFields = promotedRetainedWitnessFields True

-- | Shared telescope check for 'promotedRetainedFields' (lazy, any constructor)
-- and 'promotedRetainedRecordFields' (record constructor, strict fields allowed).
promotedRetainedWitnessFields :: Bool -> DataCon -> Maybe [(Maybe Id, Type)]
promotedRetainedWitnessFields allow_strict_record con
  | let binders = dataConRepArgBinders con
        is_record = not (null (dataConFieldLabels con))
  , any isJust binders
  , any isNothing binders
  -- Keep positional constructors on the single leading-witness shape so their
  -- promoted IfaceTyConSort tag stays unchanged in existing interfaces.
  -- Record constructors support witnesses at any position and multiple witnesses.
  , is_record || case binders of { Just _ : rest -> all isNothing rest; _ -> False }
  , (if allow_strict_record
       then is_record
            && all (\(mb, b) -> isNothing mb || not (isBanged b))
                   (zip binders (dataConImplBangs con))
       else all (not . isBanged) (dataConImplBangs con))
  , null (dcTeleBndrs con)
  , (univs, [], [], [], fields, result) <- dataConFullSig con
  , binders `equalLength` fields
  , map binderVar (dataConUserTyVarBinders con) == univs
  , not (anyFreeVarsOfType isId result)
  , valid_fields univs [] (zip binders fields)
  = Just (zip binders (map scaledThing fields))
  | otherwise = Nothing
  where
    valid_fields _ _ [] = True
    valid_fields univs earlier ((Just witness, Scaled mult ty) : rest) =
      isManyTy mult
      && not (anyFreeVarsOfType isId ty)
      && (isNativeClosedIndexType ty
          || isNativeClosedNewtypeDomain ty
          || maybe False (`elem` univs) (getTyVar_maybe ty))
      && ty `eqType` varType witness
      && valid_fields univs (witness : earlier) rest
    valid_fields univs earlier ((Nothing, Scaled mult ty) : rest) =
      (isOneTy mult || isManyTy mult)
      && isNativeOpaqueValueType ty
      && not (anyFreeVarsOfType (\v -> isId v && v `notElem` earlier) ty)
      && not (hasHigherRankField ty)
      && valid_fields univs earlier rest

-- | Return @(field_label, source_index, worker_slot_index)@ for each retained
-- witness field of a record constructor, in declaration order.
-- See Note [Unpacked ordinary fields in retained constructors].
retainedRecordWitnessSlots :: DataCon -> [(FieldLabel, Int, Int)]
retainedRecordWitnessSlots con
  | let src = [ (fl, src_idx)
              | (src_idx, fl, Just _) <- zip3 [0..] (dataConFieldLabels con) (dataConRepArgBinders con) ]
        rep = [ rep_idx
              | (rep_idx, Just _) <- zip [0..] (dataConRepFieldBinders con) ]
  , src `equalLength` rep
  = zipWith (\(fl, src_idx) rep_idx -> (fl, src_idx, rep_idx)) src rep
  | otherwise = []

-- | Witness field labels of a retained record constructor, in declaration order.
retainedRecordWitnessLabels :: DataCon -> Maybe [FieldLabelString]
retainedRecordWitnessLabels con
  | isJust (promotedRetainedRecordFields con)
  , let lbls = [ flLabel fl
               | (fl, Just _) <- zip (dataConFieldLabels con) (dataConRepArgBinders con) ]
  , not (null lbls)
  = Just lbls
  | otherwise = Nothing

-- | Does this datatype define a retained record where at least one
-- constructor has a strict or unpacked field?
-- See Note [Unpacked ordinary fields in retained constructors].
isStrictRetainedRecordTyCon :: TyCon -> Bool
isStrictRetainedRecordTyCon tc
  | cons@(con0 : _) <- tyConDataCons tc
  , Just ws0 <- retainedRecordWitnessLabels con0
  = all (\con -> case retainedRecordWitnessLabels con of
                   Just ws -> length ws == length ws0 && all (`elem` ws0) ws
                   Nothing -> False) cons
    && any (any isBanged . dataConImplBangs) cons
  | otherwise = False

-- | Does this constructor belong to a strict or unpacked retained record?
-- See Note [Unpacked ordinary fields in retained constructors].
dataConInStrictRetainedRecord :: DataCon -> Bool
dataConInStrictRetainedRecord con = isStrictRetainedRecordTyCon (dataConTyCon con)

-- | Replace each earlier retained binder in a field type by the given type.
-- See Note [Promoting one retained witness].
instRetainedFieldType :: [(Id, Type)] -> Type -> Type
instRetainedFieldType pairs ty
  = foldl' (\t (binder, replacement) -> replaceTermVarInType binder replacement t) ty pairs

-- | Test whether a constructor field type contains a higher-rank quantifier
-- that prevents promoting a retained constructor.
hasHigherRankField :: Type -> Bool
hasHigherRankField ty = case Type.coreFullView ty of
  ForAllTy {}                      -> True
  DepFunTy {}                      -> True
  DepDictTy {}                     -> True
  FunTy { ft_arg = a, ft_res = r } -> hasHigherRankField a || hasHigherRankField r
  TyConApp _ args                  -> any hasHigherRankField args
  AppTy f a                        -> hasHigherRankField f || hasHigherRankField a
  CastTy t _                       -> hasHigherRankField t
  _                                -> False

-- | Check that a retained record has closed, newtype, or quantified witness
-- fields and promoted payloads referencing only earlier witnesses.
-- See Note [Retained constructor field telescopes].
validRetainedRecordFields :: [Maybe Id] -> [Scaled Type] -> Bool
validRetainedRecordFields binders fields
  | binders `equalLength` fields
  , any isJust binders
  , any isNothing binders
  = go [] (zip binders fields)
  | otherwise = False
  where
    go _ [] = True
    go earlier ((Just witness, Scaled mult ty) : rest) =
      isManyTy mult
      && not (anyFreeVarsOfType isId ty)
      && (isNativeClosedIndexType ty
          || isNativeClosedNewtypeDomain ty
          || isJust (getTyVar_maybe ty))
      && ty `eqType` varType witness
      && any (\(_, Scaled _ fty) -> anyFreeVarsOfType (== witness) fty) rest
      && go (witness : earlier) rest
    go earlier ((Nothing, Scaled mult ty) : rest) =
      (isOneTy mult || isManyTy mult)
      && isNativeOpaqueValueType ty
      && not (anyFreeVarsOfType (\v -> isId v && v `notElem` earlier) ty)
      && go earlier rest

freshNames :: [Name] -> [Name]
-- Make an infinite list of Names whose Uniques and OccNames
-- differ from those in the 'avoid' list
freshNames avoids
  = [ mkSystemName uniq occ
    | n <- [0..]
    , let uniq = mkAlphaTyVarUnique n
          occ = mkTyVarOccFS (mkFastString ('x' : show n))

    , not (uniq `memberUniqueSet` avoid_uniqs)
    , not (occ `elemOccSet` avoid_occs) ]

  where
    avoid_uniqs :: UniqueSet
    avoid_uniqs = fromListUniqueSet (map getUnique avoids)

    avoid_occs :: OccSet
    avoid_occs = mkOccSet (map getOccName avoids)

-- | The 'Name' of the 'DataCon', giving it a unique, rooted identification
dataConName :: DataCon -> Name
dataConName = dcName

-- | The tag used for ordering 'DataCon's
dataConTag :: DataCon -> ConTag
dataConTag  = dcTag

dataConTagZ :: DataCon -> ConTagZ
dataConTagZ con = dataConTag con - fIRST_TAG

-- | The type constructor that we are building via this data constructor
dataConTyCon :: DataCon -> TyCon
dataConTyCon = dcRepTyCon

-- | The original type constructor used in the definition of this data
-- constructor.  In case of a data family instance, that will be the family
-- type constructor.
dataConOrigTyCon :: DataCon -> TyCon
dataConOrigTyCon dc
  | Just (tc, _) <- tyConDataFamInst_maybe (dcRepTyCon dc) = tc
  | otherwise                                          = dcRepTyCon dc

-- | The representation type of the data constructor, i.e. the sort
-- type that will represent values of this type at runtime
dataConRepType :: DataCon -> Type
dataConRepType = dcRepType

-- | Should the 'DataCon' be presented infix?
dataConIsInfix :: DataCon -> Bool
dataConIsInfix = dcInfix

-- | The universally-quantified type variables of the constructor
dataConUnivTyVars :: DataCon -> [TyVar]
dataConUnivTyVars (MkData { dcUnivTyVars = tvbs }) = tvbs

-- | The existentially-quantified type/coercion variables of the constructor
-- including dependent (kind-) GADT equalities
dataConExTyCoVars :: DataCon -> [TyCoVar]
dataConExTyCoVars (MkData { dcExTyCoVars = tvbs }) = tvbs

-- | Both the universal and existential type/coercion variables of the constructor
dataConUnivAndExTyCoVars :: DataCon -> [TyCoVar]
dataConUnivAndExTyCoVars (MkData { dcUnivTyVars = univ_tvs, dcExTyCoVars = ex_tvs })
  = univ_tvs ++ ex_tvs

-- | Which type variables of this data constructor that must be
-- instantiated to concrete types?
-- For example: the RuntimeRep variables of unboxed tuples and unboxed sums.
--
-- See Note [Representation-polymorphism checking built-ins]
-- in GHC.Tc.Utils.Concrete
dataConConcreteTyVars :: DataCon -> ConcreteTyVars
dataConConcreteTyVars (MkData { dcConcreteTyVars = concs }) = concs

-- See Note [DataCon user type variable binders]
-- | The type variables of the constructor, in the order the user wrote them
dataConUserTyVars :: DataCon -> [TyVar]
dataConUserTyVars (MkData { dcUserTyVarBinders = tvbs }) = binderVars tvbs

-- See Note [DataCon user type variable binders]
-- | 'TyVarBinder's for the type variables of the constructor, in the order the
-- user wrote them
dataConUserTyVarBinders :: DataCon -> [TyVarBinder]
dataConUserTyVarBinders = dcUserTyVarBinders

-- | Source order attached to the constructor's existing argument arrays.
-- See Note [Interior constructor telescopes].
dataConSourceOrder :: DataCon -> ConSourceOrder
dataConSourceOrder = dcSourceOrder

-- | The historical terminal order.
dataConTerminalOrder :: DataCon -> Int
dataConTerminalOrder = legacyConOrder . dataConSourceOrder

-- | Number of fields checked before an interior context.
dataConInteriorContext :: DataCon -> Maybe Int
dataConInteriorContext = conInteriorContext . dataConSourceOrder

-- | Position of a written context after at least one field.
dataConContextFieldCount :: DataCon -> Maybe Int
dataConContextFieldCount con
  | dataConHasTrailingContext con = Just (dataConSourceArity con)
  | otherwise = dataConInteriorContext con

-- | The field and binder counts for the interior forall groups.
dataConInteriorForAll :: DataCon -> Maybe [(Int, Int)]
dataConInteriorForAll con
  | OrderedConArgs groups <- dataConSourceOrder con
  , type_groups@(_ : _) <- orderedConTypeGroups groups
  = Just type_groups
  | otherwise = Nothing

-- | Check each argument against the binders still to come.
-- See Note [Interior constructor telescopes].
orderedConArgsHaveScope :: [ConSourceGroup] -> [TyVarBinder] -> ThetaType -> [Scaled Type] -> Bool
orderedConArgsHaveScope groups binders theta fields =
  snd (foldConSourceGroups add_binders check_context check_fields
         groups binders theta fields (emptyVarSet, True))
  where
    add_binders bs (late, valid) =
      (extendVarSetList late (binderVars bs),
       valid && disjointVarSet late (tyCoVarsOfTypes (map (varType . binderVar) bs)))
    check_context theta (late, valid) =
      (late, valid && disjointVarSet late (tyCoVarsOfTypes theta))
    check_fields fs = check_context (concatMap (\(Scaled m ty) -> [m, ty]) fs)

-- | Number of type arguments after the initial value fields.
dataConLateTyVarCount :: DataCon -> Int
dataConLateTyVarCount con = case dataConInteriorForAll con of
  Just groups -> sum (map snd groups)
  Nothing -> max 0 (dataConTerminalOrder con)

-- | Does the context follow the fields and any late type binders?
-- See Note [Terminal constructor type arguments].
dataConHasTrailingContext :: DataCon -> Bool
dataConHasTrailingContext con
  | dataConTerminalOrder con == gadtTrailingContextOnly = True
  | dataConTerminalOrder con > 0
  , (_, Bndr _ vis : _) <- dataConUserTyVarGroups con = isSpecifiedForAllTyFlag vis
  | otherwise = False

-- | The type binders before and after the initial value fields.
dataConUserTyVarGroups :: DataCon -> ([TyVarBinder], [TyVarBinder])
dataConUserTyVarGroups con
  | late == 0 = (binders, [])
  | otherwise = splitAt (length binders - late) binders
  where
    binders = dataConUserTyVarBinders con
    late = dataConLateTyVarCount con

-- | Dependent (kind-level) equalities in a constructor.
-- There are extracted from the existential variables.
-- See Note [Existential coercion variables]
dataConKindEqSpec :: DataCon -> [EqSpec]
dataConKindEqSpec con
  | Just _ <- dataConGadtProof_maybe con = []
dataConKindEqSpec (MkData {dcExTyCoVars = ex_tcvs})
  -- It is used in 'dataConEqSpec' (maybe also 'dataConFullSig' in the future),
  -- which are frequently used functions.
  -- For now (Aug 2018) this function always return empty set as we don't really
  -- have coercion variables.
  -- In the future when we do, we might want to cache this information in DataCon
  -- so it won't be computed every time when aforementioned functions are called.
  = [ EqSpec tv ty
    | cv <- ex_tcvs
    , isCoVar cv
    , let (ty1, ty, _) = coVarTypesRole cv
          tv = getTyVar ty1
    ]

-- | The logical constraints of the constructor, including dependent GADT
-- equalities. These are source predicates, in particular for a retained
-- constructor with a transported result. Use the worker type for evidence slots.
dataConTheta :: DataCon -> ThetaType
dataConTheta con
  = eqSpecPreds (dataConKindEqSpec con) ++ dataConEqSpecPreds con ++ dataConOtherTheta con

-- | Get the Id of the 'DataCon' worker: a function that is the "actual"
-- constructor and has no top level binding in the program. The type may
-- be different from the obvious one written in the source program. Panics
-- if there is no such 'Id' for this 'DataCon'
dataConWorkId :: DataCon -> Id
dataConWorkId dc = dcWorkId dc

-- | Get the Id of the 'DataCon' wrapper: a function that wraps the "actual"
-- constructor so it has the type visible in the source program: c.f.
-- 'dataConWorkId'.
-- Returns Nothing if there is no wrapper, which occurs for an algebraic data
-- constructor and also for a newtype (whose constructor is inlined
-- compulsorily)
dataConWrapId_maybe :: DataCon -> Maybe Id
dataConWrapId_maybe dc = case dcRep dc of
                           NoDataConRep -> Nothing
                           DCR { dcr_wrap_id = wrap_id } -> Just wrap_id

-- | Returns an Id which looks like the Haskell-source constructor by using
-- the wrapper if it exists (see 'dataConWrapId_maybe') and failing over to
-- the worker (see 'dataConWorkId')
dataConWrapId :: DataCon -> Id
dataConWrapId dc = case dcRep dc of
                     NoDataConRep-> dcWorkId dc    -- worker=wrapper
                     DCR { dcr_wrap_id = wrap_id } -> wrap_id

-- | Find all the 'Id's implicitly brought into scope by the data constructor. Currently,
-- the union of the 'dataConWorkId' and the 'dataConWrapId'
dataConImplicitTyThings :: DataCon -> [TyThing]
dataConImplicitTyThings (MkData { dcWorkId = work, dcRep = rep })
  = [mkAnId work] ++ wrap_ids
  where
    wrap_ids = case rep of
                 NoDataConRep               -> []
                 DCR { dcr_wrap_id = wrap } -> [mkAnId wrap]

-- | The labels for the fields of this particular 'DataCon'
dataConFieldLabels :: DataCon -> [FieldLabel]
dataConFieldLabels = dcFields

-- | Extract the type for any given labelled field of the 'DataCon'
dataConFieldType :: DataCon -> FieldLabelString -> Type
dataConFieldType con label = case dataConFieldType_maybe con label of
      Just (_, ty) -> ty
      Nothing      -> pprPanic "dataConFieldType" (ppr con <+> ppr label)

-- | Extract the label and type for any given labelled field of the
-- 'DataCon', or return 'Nothing' if the field does not belong to it
dataConFieldType_maybe :: DataCon -> FieldLabelString
                       -> Maybe (FieldLabel, Type)
dataConFieldType_maybe con label
  = find ((== label) . flLabel . fst) (dcFields con `zip` (scaledThing <$> dcOrigArgTys con))

-- | Check if all the fields of the 'DataCon' have multiplicity 'Many',
-- except for the given labelled field. In this case the selector
-- of the given field can be a linear function, since it is allowed
-- to discard all the other fields.
dataConOtherFieldsAllMultMany :: DataCon -> FieldLabelString -> Bool
dataConOtherFieldsAllMultMany con label
  = all (\(fld, mult) -> flLabel fld == label || isManyTy mult)
      (dcFields con `zip` (scaledMult <$> dcOrigArgTys con))

-- | Strictness/unpack annotations, from user; or, for imported
-- DataCons, from the interface file
-- The list is in one-to-one correspondence with the arity of the 'DataCon'

dataConSrcBangs :: DataCon -> [HsSrcBang]
dataConSrcBangs = dcSrcBangs

-- | Number of value arguments of the data constructor
dataConSourceArity :: DataCon -> Arity
dataConSourceArity (MkData { dcSourceArity = arity }) = arity

-- | Number of visible arguments of the data constructor
dataConVisArity :: DataCon -> VisArity
dataConVisArity (MkData { dcUserTyVarBinders = tvbs
                        , dcOrigArgBinders = arg_binders
                        , dcTeleBndrs = tele
                        , dcSourceArity = arity })
  = n_of_required_ty_args + n_of_val_args
  where
    n_of_invis_retained   = count (maybe False (invisibleRetainedIdInfo . idInfo)) arg_binders
    n_of_val_args         = arity - n_of_invis_retained
    n_of_required_ty_args = count isVisibleForAllTyBinder tvbs
                          + count (isVisibleForAllTyFlag . ctb_vis) tele

-- | Gives the number of value arguments (including zero-width coercions)
-- stored by the given `DataCon`'s worker in its Core representation. This may
-- differ from the number of arguments that appear in the source code; see also
-- Note [DataCon arities]
dataConRepArity :: DataCon -> Arity
dataConRepArity (MkData { dcRepArity = arity }) = arity

-- | Return whether there are any argument types for this 'DataCon's original source type
-- See Note [DataCon arities]
isNullarySrcDataCon :: DataCon -> Bool
isNullarySrcDataCon dc = dataConSourceArity dc == 0

-- | Return whether this `DataCon`'s worker, in its Core representation, takes
-- any value arguments.
--
-- In particular, remember that we include coercion arguments in the arity of
-- the Core representation of the `DataCon` -- both lifted and unlifted
-- coercions, despite the latter having zero-width runtime representation.
--
-- See also Note [DataCon arities].
isNullaryRepDataCon :: DataCon -> Bool
isNullaryRepDataCon dc = dataConRepArity dc == 0

isLazyDataConRep :: DataCon -> Bool
-- ^ True <==> All fields are lazy
isLazyDataConRep dc = null (dcStricts dc)

dataConRepStrictness :: DataCon -> [StrictnessMark]
-- ^ Give the demands on the runtime arguments of a Core DataCon worker
-- application.
-- There is one mark per worker argument, including each existential
-- coercion binder.
dataConRepStrictness dc
  | isLazyDataConRep dc
  = replicate (dataConRepArity dc) NotMarkedStrict
  | otherwise
  = dcStricts dc

dataConImplBangs :: DataCon -> [HsImplBang]
-- The implementation decisions about the strictness/unpack of each
-- source program argument to the data constructor
dataConImplBangs dc = dcImplBangs dc

dataConBoxer :: DataCon -> Maybe DataConBoxer
dataConBoxer (MkData { dcRep = DCR { dcr_boxer = boxer } }) = Just boxer
dataConBoxer _ = Nothing

dataConInstSig
  :: DataCon
  -> [Type]    -- Instantiate the *universal* tyvars with these types
  -> ([TyCoVar], ThetaType, [Type])  -- Return instantiated existentials
                                     -- theta and arg tys
-- ^ Instantiate the universal tyvars of a data con,
--   returning
--     ( instantiated existentials
--     , instantiated constraints including dependent GADT equalities
--         which are *also* listed in the instantiated existentials
--     , instantiated args)
dataConInstSig con@(MkData { dcUnivTyVars = univ_tvs
                           , dcOrigArgTys = arg_tys })
               univ_tys
  | not (null (dataConRepArgBinders con))
  = pprPanic "dataConInstSig: retained constructor field telescope" (ppr con)
    -- See Note [Retained constructor field telescopes].
  | otherwise
  = ( ex_tvs'
    , substTheta subst (dataConTheta con)
    , substTys subst (map scaledThing arg_tys))
  where
    (_, ex_tvs, _, _, _, _) = dataConFullSig con
    univ_subst = zipTvSubst univ_tvs univ_tys
    (subst, ex_tvs') = Type.substVarBndrs univ_subst ex_tvs


-- | The \"full signature\" of the 'DataCon' returns, in order:
--
-- 1) The result of 'dataConUnivTyVars'
--
-- 2) The source existential variables. See Note [Kind evidence in GADT workers].
--
-- 3) The non-dependent GADT equalities.
--    Dependent GADT equalities are implied by coercion variables in
--    return value (2).
--
-- 4) The other constraints of the data constructor type, excluding GADT
-- equalities
--
-- 5) The original argument types to the 'DataCon' (i.e. before
--    any change of the representation of the type) with linearity
--    annotations
--
-- 6) The original result type of the 'DataCon'
dataConFullSig :: DataCon
               -> ([TyVar], [TyCoVar], [EqSpec], ThetaType, [Scaled Type], Type)
dataConFullSig con@(MkData {dcUnivTyVars = univ_tvs, dcExTyCoVars = ex_tvs,
                        dcEqSpec = eq_spec, dcOtherTheta = theta,
                        dcOrigArgTys = arg_tys, dcOrigResTy = res_ty})
  = (univ_tvs, source_exs, eq_spec, theta, arg_tys, res_ty)
  where
    source_exs | Just (source_tvs, _, _, _) <- dataConGadtFields_maybe con = source_tvs
               | otherwise = ex_tvs

dataConOrigResTy :: DataCon -> Type
dataConOrigResTy dc = dcOrigResTy dc

-- | The \"stupid theta\" of the 'DataCon', such as @data Eq a@ in:
--
-- > data Eq a => T a = ...
--
-- See @Note [The stupid context]@.
dataConStupidTheta :: DataCon -> ThetaType
dataConStupidTheta dc = dcStupidTheta dc

{-
Note [Displaying linear fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor with a linear field can be written either as
MkT :: a %1 -> T a (with -XLinearTypes)
or
MkT :: a  -> T a (with -XNoLinearTypes)

The type of the wrapper in Core is given by dataConWrapperType.
For example, dataConWrapperType for Maybe is a %1 -> Just a.

However, we might not want to show these linear types in error messages, e.g.
if the user has not enabled LinearTypes, or in haddock.
This is handled by the sdocLinearTypes option: linear arrows are displayed
as regular arrows if sdocLinearTypes is False.
-}

dataConWrapperType :: DataCon -> Type
-- ^ The user-declared type of the data constructor
-- in the nice-to-read form:
--
-- > T :: forall a b. a -> b -> T [a]
--
-- rather than:
--
-- > T :: forall a c. forall b. (c~[a]) => a -> b -> T c
--
-- The type variables are quantified in the order that the user wrote them.
-- See @Note [DataCon user type variable binders]@.
--
-- NB: If the constructor is part of a data instance, the result type
-- mentions the family tycon, not the internal one.
dataConWrapperType con
  | con `hasKey` heqDataConKey
  = dataConRepType con
  | not (null (dataConRepArgBinders con))
  = dataConRepType con `seq` dataConWrapperTypeUnchecked con
  | otherwise
  = dataConWrapperTypeUnchecked con

-- | Rebuild the user type after the retained representation check.
dataConWrapperTypeUnchecked :: DataCon -> Type
dataConWrapperTypeUnchecked con@(MkData { dcOtherTheta = theta, dcOrigArgTys = arg_tys,
                                 dcOrigArgBinders = arg_binders,
                                 dcOrigResTy = res_ty,
                                 dcStupidTheta = stupid_theta })
  | OrderedConArgs groups <- dataConSourceOrder con
  = mkInvisFunTys stupid_theta $
    foldConSourceGroups bind_types mkInvisFunTys (mkRetainedArgTys [])
      groups (dataConUserTyVarBinders con) theta arg_tys res_ty
  | otherwise
  = mkForAllTys [(unmatchableDataConTy, bndr) | bndr <- early] $
    mkInvisFunTys (stupid_theta ++ early_theta) $
    mkConTeleTys arg_binders arg_tys (dcTeleBndrs con) $
    mkForAllTys [(unmatchableDataConTy, bndr) | bndr <- late] $
    mkInvisFunTys late_theta res_ty
  where
    (early, late) = dataConUserTyVarGroups con
    bind_types bs = mkForAllTys [(unmatchableDataConTy, b) | b <- bs]
    (early_theta, late_theta)
      | dataConHasTrailingContext con = ([], theta)
      | otherwise = (theta, [])

{- Note [Terminal constructor type arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The source type can put a required or specified type group after its fields.
Keep its position in the wrapper and in pattern checking. The worker still
binds all type variables and evidence before its representation fields.

The supported terminal groups are distinct. A required group can have a
context before the fields. A specified group has its context after its
binders and has no context before the fields. A context alone can also
follow the fields. It uses the context-only marker in the terminal order
field. The wrapper and pattern operations use the decoded binder count
and context position. A pattern receives the Givens from a trailing context after its earlier
field and type patterns. The wrapper takes each dictionary in the same
place as its source constraint. The promoted constructor follows source
argument order when it has a promotable context.
Its term wrapper disqualifies it from structural native index domains.
See Note [Algebraic runtime index domains] in GHC.Core.Type.
-}

{- Note [Interior constructor telescopes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A prefix GADT constructor can have contexts and specified forall
groups between fields.

  Two  :: forall a. Tag a -> (a ~ Int) => Tag a -> Two a
  Pack :: Int -> forall a. a -> Pack
  Parcel :: Int -> forall a. a -> forall a. a -> Parcel
  Stored :: Int -> forall a. Eq a => a -> Stored a

Store the source order in groups of type binders, fields and predicates.
Each group consumes its entries from the existing DataCon arrays. The
wrapper takes its arguments in this order. Its demand signature uses
the same order. The worker still takes its type arguments and evidence
before its representation fields.

Pattern checking introduces each context after its preceding fields.
The following fields can use its evidence. Zonking and desugaring
bind the solved evidence at that boundary. See Note [Trailing
constructor evidence] in GHC.HsToCore.Match.Constructor.

The kind or type of an earlier argument must be independent of a later
type binder. For an interior forall, pattern checking allocates the
existential skolems in the constructor case. A written type pattern
introduces its source binders after the preceding field patterns. Their
Givens are available at that type pattern. The two binders in Parcel
have different Names. The scope check walks the same groups from right
to left to find the binders that are unavailable at each argument.
Check a context against exactly those binders that follow it. See
GHC.Tc.Gen.Pat.tcDataConPatWithIndex.

Ordinary and terminal forms still use LegacyConOrder. Their interface
tags and payloads are the same. An interface with an interior group
stores the full group order for that constructor and checks it against
its decoded arrays. See GHC.IfaceToCore.tcIfaceDataCons.
-}

-- | Return retained binders for the source fields. An empty list denotes
-- ordinary fields. Dictionaries precede these fields. A retained result
-- adds its equalities after these fields.
dataConRepArgBinders :: DataCon -> [Maybe Id]
dataConRepArgBinders = dcOrigArgBinders

-- | The worker binders that follow the source fields.
-- See Note [Constructor telescope after the fields].
dataConTeleBndrs :: DataCon -> [ConTeleBndr]
dataConTeleBndrs = dcTeleBndrs

{- Note [Unpacked ordinary fields in retained constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor can unpack a strict field if the worker
slots contain ordinary fields or equality evidence. If the source field type
mentions a retained Id, require an ordinary product. The product's field
types can refer to an earlier retained Id. Their multiplicities must be
independent of it. A newtype can wrap that product. Its unpacking coercion
must match the source type and the product type after newtype reduction.
GHC.IfaceToCore reads the coercion in the source field's lexical scope.
The DataConBoxer in GHC.Types.Id.Make substitutes earlier retained and
telescope binders with binders from the alternative. The substitution
applies to worker field types, product arguments, and newtype casts.
Retained fields that scope later types stay boxed. Under -XStrictData, an
unannotated dependent retained field (where 'canUnpackRetainedBinder' is False)
stays 'HsLazy' because it must stay boxed and 'foreach' domains do not take a
laziness (~) annotation. This lets retained constructors with no strict ordinary
fields (such as @LTNat@ or @MkBox :: foreach (n :: Nat) -> ~(Vec n Int) -> Box@)
promote cleanly under -XStrictData, while ordinary strict fields stay strict and
rejected from promotion. In a positional
constructor with no result equalities or post-field telescope, a strict
retained field can unpack if no field type or multiplicity mentions its Id.
The source telescope still binds that Id. The worker takes ordinary
representation fields. The boxer reconstructs the source Id in the
alternative body, where source expressions can use it in dependent calls.

Unpacking can turn one source field into 0, 1, or more worker fields.
'DCR' stores 'dcr_field_counts' (one count per source field in
'dcOrigArgTys') in memory without changing the interface format.
'dataConRepFieldBinders' expands 'dcOrigArgBinders' to worker field slots,
and 'dataConRepTeleBndrs' remaps each 'ctb_after' index from source fields
to worker field slots.

For a dependent record whose constructors include a strict or unpacked field,
the branch proof in a dependent match cannot mention boxed source fields
reconstructed inside the alternative body. Instead, the alternative binds one
trailing witness-projection CoVar @cv_i :: T:w_i ty_args scrut ~# witness_i@
for each retained witness field (in constructor declaration order), where
@witness_i@ is the corresponding boxed worker field ('retainedRecordWitnessSlots')
and @T:w_i@ is that witness's closed source family. Core Lint validates each
@T:w_i@ directly from its axiom branches, and interface serialization reuses
'IfaceDataAltWithProof' without changing the interface format.
-}

-- | Can an unpacked worker field omit its retained binder?
-- See Note [Unpacked ordinary fields in retained constructors].
canUnpackRetainedBinder :: DataCon -> Id -> Bool
canUnpackRetainedBinder con b
  = null (dcFields con) && null (dcEqSpec con) && null (dcTeleBndrs con)
    && not (any mentions (dcOrigArgTys con))
  where
    mentions (Scaled mult ty) = anyFreeVarsOfType (== b) mult
                            || anyFreeVarsOfType (== b) ty

-- | Can a field of a retained constructor be unpacked in the worker?
-- Keep a binder that the worker needs boxed. Products can expose coercion slots
-- for equalities. Other dictionary fields keep their boxed representation.
-- See Note [Unpacked ordinary fields in retained constructors].
canUnpackRetainedField :: DataCon -> Maybe Id -> Type -> Bool
canUnpackRetainedField con mb ty
  = maybe True (canUnpackRetainedBinder con) mb
    && not (has_dictionary (unitNameSet (tyConName (dcRepTyCon con))) ty)
  where
    has_dictionary seen t
      | isPredTy t = not (isEqPred t || isEqClassPred t)
      | Just (tc, args) <- splitTyConApp_maybe t
      , let tc_name = tyConName tc
      , not (tc_name `elemNameSet` seen)
      , let seen' = extendNameSet seen tc_name
      = if isNewTyCon tc
          then args `lengthAtLeast` tyConArity tc
               && has_dictionary seen' (newTyConInstRhs tc args)
          else case tyConDataCons_maybe tc of
                 Just [con] ->
                   any (\pred_ty -> not (isEqPred pred_ty || isEqClassPred pred_ty)) (dataConOtherTheta con)
                   || any (has_dictionary seen' . scaledThing) (dataConOrigArgTys con)
                 _ -> False
      | otherwise = False

-- | Number of worker representation slots for each source field in
-- 'dcOrigArgTys'.
dataConRepFieldCounts :: DataCon -> [Int]
dataConRepFieldCounts con = case dcRep con of
  DCR { dcr_field_counts = counts } -> counts
  NoDataConRep -> replicate (dataConSourceArity con) 1

-- | Retained binders expanded to align 1-1 with the worker field slots.
-- See Note [Unpacked ordinary fields in retained constructors].
dataConRepFieldBinders :: DataCon -> [Maybe Id]
dataConRepFieldBinders con = case dcOrigArgBinders con of
  [] -> []
  binders -> concat (zipWith3 expand binders (dataConImplBangs con) (dataConRepFieldCounts con))
  where
    expand (Just b) bang n
      | not (isUnpacked bang) = assert (n == 1) [Just b]
    expand _ _ n = replicate n Nothing

-- | Telescope binders with 'ctb_after' remapped to worker field slots.
-- See Note [Unpacked ordinary fields in retained constructors].
dataConRepTeleBndrs :: DataCon -> [ConTeleBndr]
dataConRepTeleBndrs con = case dcTeleBndrs con of
  [] -> []
  tele ->
    let offsets = scanl (+) 0 (dataConRepFieldCounts con)
    in [b { ctb_after = offsets !! ctb_after b } | b <- tele]

-- | Source field telescope of a constructor (source fields interleaved with
-- telescope binders, excluding leading quantifiers, theta, and EqSpec).
dataConSourceFieldTelescope :: DataCon -> Type
dataConSourceFieldTelescope con
  = mkConTeleTys (dcOrigArgBinders con) (dcOrigArgTys con) (dcTeleBndrs con) (dcOrigResTy con)

-- | A constructor whose result indices refer to its retained fields.
-- See Note [Retained constructor result equality].
dataConHasRetainedResult :: DataCon -> Bool
dataConHasRetainedResult con
  = not (null (dcOrigArgBinders con))
    && any (anyFreeVarsOfType isId . eqSpecType) (dcEqSpec con)

-- | The anonymous evidence that the worker takes after source fields.
-- Use 'dataConRetainedResultProofs' for the named EqSpec binders.
-- See Note [Constructor telescope after the fields].
dataConLateEvidence :: DataCon -> ThetaType
dataConLateEvidence con
  | null (dcOrigArgBinders con) = []
  | otherwise = [varType v | ConTeleBndr _ v _ <- dcTeleBndrs con, not (isTyVar v)]
                ++ [ pred_ty | null (dataConRetainedResultProofs con)
                             , pred_ty <- eqSpecPreds (dcEqSpec con) ]

-- | Named, scoped worker proofs for retained result refinements, in EqSpec
-- order. They follow all the source fields and telescope binders.
dataConRetainedResultProofs :: DataCon -> [CoVar]
dataConRetainedResultProofs = dcRetainedResultProofs

-- | Does the worker take binders after the source fields?
dataConHasLateEvidence :: DataCon -> Bool
dataConHasLateEvidence con
  = not (null (dcTeleBndrs con))
    || (not (null (dcOrigArgBinders con)) && not (null (dcEqSpec con)))

-- | Find the retained fields in a supported result argument.
-- See Note [Retained constructor result equality].
retainedResultFields_maybe :: Type -> Maybe [Id]
retainedResultFields_maybe (TermVarTy field) = Just [field]
retainedResultFields_maybe (TyConApp tc args)
  | isPromotedDataCon tc
  , Just fields <- concat <$> traverse field_arg args
  , not (null fields)
  = Just fields
  where
    field_arg (TermVarTy field) = Just [field]
    field_arg ty
      | not (anyFreeVarsOfType isId ty) = Just []
      | otherwise = Nothing
retainedResultFields_maybe _ = Nothing

-- | Find the retained fields in a computed result argument, such as
-- plus m (S z). The argument has a closed structural kind, and it mentions
-- at least one local runtime Id. See Note [Retained constructor result equality].
computedResultFields_maybe :: Type -> Maybe [Id]
computedResultFields_maybe ty
  | fields@(_ : _) <- filter (\v -> isId v && isLocalId v) (nonDetEltsUniqSet (tyCoVarsOfType ty))
  , isNativeClosedIndexType kind || isNativeClosedNewtypeDomain kind
    || isNativeIndexedFieldDomain kind
  = Just fields
  | otherwise = Nothing
  where kind = typeKind ty

-- | Check each argument against the instantiated promoted telescope.
-- See Note [Retained constructor result equality].
validRetainedResultKind :: Type -> Bool
validRetainedResultKind (TermVarTy _) = True
validRetainedResultKind (TyConApp tc args)
  | isPromotedDataCon tc = check_args (tyConKind tc) args
  where
    check_args kind []
      = isNativeClosedIndexType kind || isNativeClosedNewtypeDomain kind
        || isNativeIndexedFieldDomain kind
    check_args kind (arg : rest)
      | Just (_, binder, result) <- splitPiTy_maybe kind
      = case (binder, arg) of
          (Named (Bndr tv vis), _)
            | isTyVar tv, isInvisibleForAllTyFlag vis
            , not (anyFreeVarsOfType (\v -> isId v || isCoVar v) arg)
            , isTauTy arg, not (hasCoercionHole arg)
            , varType tv `eqType` typeKind arg
            -> check_args (piResultTy kind arg) rest
          (Anon (Scaled _ domain) FTF_T_T, TermVarTy field)
            -> domain `eqType` varType field && check_args result rest
          _ -> False
      | otherwise = False
validRetainedResultKind _ = False

-- | Check each result equality and its use of telescope binders.
-- See Note [Retained constructor result equality].
validRetainedResultEqSpec :: Bool -> [TyVar] -> [Id] -> VarSet -> [EqSpec] -> Bool
validRetainedResultEqSpec _family_inst univs fields late_tvs eq_spec
  = pairs `equalLength` eq_spec
    && sizeVarSet (mkVarSet result_tvs) == length pairs
    && all (`elemVarSet` universal_set) result_tvs
    && disjointVarSet (tyCoVarsOfTypes (map eqSpecType eq_spec)) (mkVarSet result_tvs)
    && result_fields `subVarSet` field_set
    && (null transported ||
          (all (late_index . eqSpecType) transported && isJust (gadtKindTransport_maybe eq_spec)))
  where
    transported = filter (not . isHomogeneousEqSpec) eq_spec
    field_set = mkVarSet fields
    direct_late_index result
      | Just tv <- getTyVar_maybe result = tv `elemVarSet` late_tvs
      | otherwise = False
    late_index result
      | direct_late_index result = True
      | let fvs = tyCoVarsOfType result
      = fvs `intersectsVarSet` late_tvs
        && allVarSet (\v -> isTyVar v || v `elemVarSet` field_set) fvs
        && isTauTy result && not (hasCoercionHole result)
    pairs = [(tv, retained) | EqSpec tv result <- eq_spec
                            , Just retained <- [fields_of result]]
    fields_of result
      -- A direct late type variable or a monotype mentioning a late type
      -- variable can mention retained fields in its kind or type arguments.
      -- Scope is checked by validConTeleBndrs and kind transport by
      -- gadtKindTransport_maybe.
      | direct_late_index result = Just []
      | Just retained <- retainedResultFields_maybe result
      , validRetainedResultKind result
      = Just retained
      | Just retained <- computedResultFields_maybe result
      = Just retained
      | late_index result = Just []
      | let fvs = tyCoVarsOfType result
      , allVarSet isTyVar fvs
      , isTauTy result, not (hasCoercionHole result)
      = Just []
      | otherwise = Nothing
    result_tvs = map fst pairs
    result_fields = mkVarSet (concatMap snd pairs)
    universal_set = mkVarSet univs

{- Note [Retained constructor result equality]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor with this source type:

  SomeVec :: foreach (n :: Nat) -> Vec a n -> SomeVec a n

has a worker with a uniform result:

  SomeVec :: forall a i. foreach (n :: Nat) -> Vec a n %1 -> (i ~# n) -> SomeVec a i

The data constructor's EqSpec records i ~# n. The worker places that
coercion argument after the source fields, in the scope of the retained
field. The wrapper applies the worker at a and n. It passes the fields
in source order and supplies reflexivity. A case alternative binds the
fields, then the coercion at the fresh retained field Id. The coercion
has no runtime representation. Building the constructor or binding its
fields leaves the fields unevaluated.

A type variable bound after a field also stays in its source position:

  Mk :: foreach (n :: Nat) -> forall a. Vec n a -> T a

The worker quantifies a fresh result index before the fields. It binds a
after n and takes the equality between the index and a after the fields.
An erased result equality can also use a monotype that mentions a. The
index and its refinement can have different kinds after rejigging:

  At :: foreach (n :: Nat) -> forall (i :: Fin n) -> At n i

An earlier EqSpec gives c :: m ~# n. Lift c through Fin and cast the
universal index before comparing it with i. Bind c and then the second
proof after n and i in the worker. The second proof's type refers to c,
so c needs a CoVar forall. A proof that no later type uses can remain
an anonymous arrow. The wrapper supplies reflexivity for both proofs.
The interface reader regenerates the binders from the ordered EqSpecs
in the scope of the decoded fields and types. The promoted constructor
uses the source telescope and result, which already bind n and i.

Only a late type variable or a monotype mentioning a late type variable
(for example `Just i` or `FS i`) can use this transport. For a non-variable
right-hand side, `gadtKindTransport_maybe` casts the right-hand side by the
inverse lifted kind coercion (`m ~# (Just i |> sym (Maybe (Fin c)))`). Each
mismatched kind must be related by nominal lifting of the earlier EqSpecs.
Result equalities can fix datatype parameters to erased monotypes (for
example ground promoted constructors such as 'R or 'B, or types mentioning
erased universals or existentials), and a constructor need not mention every
retained field in its result. Retained result equalities can coexist with
leading and post-field existentials and constructor contexts because the
worker places all EqSpec proofs after the source fields and telescope binders.

Do not put this proof in the ordinary EqSpec prefix. The source field Id
would be out of scope there. Keep the same order when copying alternative
binders in GHC.Core.Utils and when checking them in GHC.Core.Lint. An
interface decodes the proof's type in the scope of the decoded fields and
the late type binders.

Each retained field has a closed structural index type, an indexed GADT
domain, or (when the field occurs directly as a result argument) a lifted
universal type variable. It occurs as a
result argument or as a direct visible argument of one promoted
constructor, or anywhere in a computed result argument (see below). The
application of a promoted constructor may carry closed erased types for the
invisible type binders. For example, 'Just @Bool flag determines Bool
before checking the stored flag against the instantiated field kind.
The saturated application must have a closed structural result kind.
This kind can differ from every field kind.
For Tile, the EqSpec records shape ~# 'Rectangle rows columns.
GHC's nominal equality solver can recover both dimensions from that
one equality. Kind inference checks only the shape of the application.
If it has unsolved kind casts, report any kind errors first. The full
check uses the promoted telescope after the constructor knot is
available.
See Note [Decomposing TyConApp equalities] in
GHC.Tc.Solver.Equality. The other arguments are unchanged universal
variables. There are no contexts or existentials. The wrapper binds the
unchanged variables. An ordinary field type can refer to earlier retained
fields. Its multiplicity must be independent of the retained fields.

A computed result argument is any other type with a closed structural kind:

  LTNat :: foreach (z :: Nat) -> CmpA m (plus m (S z))

Its EqSpec is n ~# plus m (S z), as for an ordinary GADT result
(rejigConRes). This gives parity with an ordinary GADT that takes a
singleton field. A match gives the equality, but no injectivity: it does
not determine z from n. Code that inspects the shape of a result argument
(for example addSharedRetainedResultEqs in GHC.HsToCore.Pmc.Solver) matches
only the structural forms.

A retained data family constructor can also refine an erased index,
as an ordinary data family constructor can. Check its result by applying
the public family instance header to the refined representation arguments.
The wrapper casts the worker result at those arguments.

The EqSpecs follow the result argument order. The fields follow the
constructor telescope. For example, the telescope can bind columns before
rows and return Matrix a rows columns. Validate the association by field Id.
A square can use one field for two different result parameters. Its
worker still binds that field once. Each EqSpec has a distinct universal
on the left. All result equalities enter scope together after the fields.
-}

-- | Rebuild a constructor field telescope without erasing runtime binders.
mkRetainedArgTys :: [Maybe Id] -> [Scaled Type] -> Type -> Type
mkRetainedArgTys [] args res = mkScaledFunctionTysU args res
mkRetainedArgTys (mb : bs) (arg : args) res
  = case mb of
      Nothing -> mkScaledFunctionTysU [arg] body
      Just b  -> mkDepFunTyWithVis
                   (setDepFunTermMode (varTermMode b) $
                      if invisibleRetainedIdInfo (idInfo b) then DepFunInvisible else DepFunVisible)
                   b body
  where
    body = mkRetainedArgTys bs args res
mkRetainedArgTys _ _ _ = panic "mkRetainedArgTys: misaligned telescope"

{- Note [Retained constructor field telescopes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained field binds its actual runtime Id in the types of later fields.
The original argument types alone cannot record this scope. Store a parallel
list of optional binders. An empty list preserves the ordinary representation
and its lazy construction. Validate only the new, nonempty representation.

Keep the constructor and its metadata available before checking field domains.
Validate the retained telescope when its worker or user type is demanded. An
imported field domain can refer recursively to this TyCon. Domain validation
must inspect the nonempty metadata and reject it without reentering the same
field-type thunk. See Note [Retained constructor fields in interfaces] in
GHC.Iface.Syntax. The ordinary constructor path keeps its existing laziness.

The ordinary retained package has no wrapper. Its user quantifiers name
the universal and existential type variables in order, with no duplicates.
When the user quantifiers have another order, for example by first use in
MkR :: foreach (v :: Nat) -> P e v -> P a v -> R a e
the constructor gets a wrapper that reorders them, as an ordinary GADT
constructor does; see Note [Data con wrappers and GADT syntax] in
GHC.Types.Id.Make. The worker then quantifies in datatype order, which is
the order that a case alternative uses to instantiate it.
An ordinary non-record constructor with no prefix context and an unrefined
result can reorder prefix existential type variables too. The wrapper binds
the user quantifiers in source order. It passes the universals and then the
existentials to the worker. A Core alternative binds the existentials before
the runtime fields.
A retained result uses a wrapper and its own EqSpec, with no existential
binders or class context. See Note [Retained constructor result equality].

Neither form permits newtypes or type data. For strict and unpacked
fields, see Note [Unpacked ordinary fields in retained constructors]. For
data family instances, see Note [Retained data family constructor operands]
in GHC.Core.
The parent and all fields are lifted. A named field has a checked
domain and multiplicity Many. Its Id must be fresh. Only earlier retained
fields can occur free in a field type. Rebuild the worker and wrapper types
with DepFunTy (preserving DepFunVisible or DepFunInvisible) at each dependent
field. Each runtime field remains an ordinary lazy constructor payload slot.
See Note [Retained constructor equality contexts].

A retained package can have record fields and ordinary lifted type
parameters in datatype order. The labels must align with the arguments.
The first field is the only retained binder. A later field can mention
it anywhere in its type. See Note [Promoting one retained witness].
Check the payload types after the parent TyCon is available.
See Note [Source retained constructor declarations] in GHC.Tc.TyCl.

A function field has an ordinary Many arrow. Its endpoints are supported
closed scalar domains or lifted erased type parameters. The actual field Id
scopes the head of TermAppTy in later fields. Keep the function and its
argument as separate runtime fields. No call equality
implies function or argument equality. See Note [Function-valued retained
binders] in GHC.Core.Type, GHC Proposal #378 (§4.9), and GHC Proposal #402.

The promoted kind must bind each index used in a later field. See
Note [Promoting one retained witness]. Reject other retained telescopes
before requesting their promoted TyCon. Anonymous promoted binders would
leave the original runtime Id out of scope.

The flat instantiated-field APIs cannot return fresh runtime field binders.
dataConInstSig rejects retained constructors. dataConInstArgTys and
dataConInstOrigArgTys instantiate a retained constructor only when none of
the returned types mentions a retained field and the constructor binds no
type variable after a field: then the field binders are not needed, as for
MkR :: foreach (n :: Nat) -> Int -> R or LTNat :: foreach (z :: Nat) ->
(n ~ plus m (S z)) => Cmp m n (its field type Nat). Otherwise the _maybe
variants return Nothing and the plain functions panic. Use dataConRepInstPat
for scoped Core patterns. Raw argument-type accessors must be used with
dataConRepArgBinders. Most compiler passes decline retained constructors
before they ask for flat field types (null dataConRepArgBinders). The large
elimination tables (GHC.Tc.Gen.SourceTable) read the fields of a promotable
constructor as a telescope with dataConSourceTelescope (GHC.Core.OpenWhnf).
See Note [Large eliminations over retained constructors] in
GHC.Tc.Gen.SourceTable. The Char case tables (GHC.Core.CharCase) check a
result against the promoted telescope. See Note [Retained constructors in
character case results] in GHC.Core.CharCase.
The product splitter declines retained constructors for the same reason.
Constructor impossibility checking returns False without calling the flat
signature API. The coverage checker must arrange its own field scope
before it can use a retained result equality.

Agda constructor telescopes scope earlier fields over later field types
(Norell, 2007; Eisenberg, 2016, §5). This guides the binding representation,
not the evaluation rules for lazy Haskell.

Note [Retained constructor equality contexts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An explicit class context (including boxed (~)) is a prefix of lazy dictionary
fields in the worker. Each dictionary is an ordinary Id. Keep the constructor
wrapper-free. Core case alternatives bind existential type variables and
dictionaries before the source fields. Only the source fields have retained
binder metadata.

The context precedes every retained binder. Its scope contains only the
constructor's universal and existential type variables. Require the user
quantifiers to follow the universal-then-existential order so the constructor
worker and its case alternatives instantiate the same dictionary types. Pattern
checking supplies the prefix as local Givens. The coverage checker uses their
predicates separately from the constructor's source fields.

Neither promotion nor EqSpec refinement uses this representation. Both
would need a separate rule for the retained field telescope.
-}

{- Note [Constructor telescope after the fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor with a retained field can have an equality context after its
fields:

  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

The equality mentions the field z. Its coercion must come after z in the
worker:

  LTNat :: forall m n. foreach (z :: Nat) -> (n ~# plus m (S z)) => Cmp m n

This is the order of a Pico telescope, where later binders can depend on
earlier ones (Eisenberg, 2016, §5). In the core language of Weirich et al.
(ICFP 2017), a coercion abstraction can occur under a relevant abstraction,
and its proposition can mention the bound variable. The constructors
Stepped and Value (Eisenberg, 2016, §3.1) have this form. GHC Proposal
#378 does not discuss it. GHC Proposal #402 permits a free order of
quantifiers.

dcOtherTheta cannot hold this equality. Its scope contains only type
variables, and the worker takes its evidence before the fields. A context
after field-free fields changes only the source order; see Note [Trailing
constructor evidence] in GHC.HsToCore.Match.Constructor.

dcTeleBndrs holds the binders of the worker telescope that follow source
fields. Each entry records the number of fields before it. The worker binds
the universals, then any prefix existentials and prefix theta dictionaries,
then the fields and these binders in order, then the coercions of a retained
result EqSpec. See Note [Retained constructor result equality]. An EqSpec
coercion comes last because it is about the result.
The wrapper supplies the EqSpec coercions. A dcTeleBndrs coercion or class
dictionary is an argument of the wrapper.

Each entry is a coercion variable of a nominal equality, a class dictionary
Id, or a type variable (an existential bound after a field; it does not occur
in the result). A type variable is Specified (forall b.) or Required
(forall b ->), as for a forall before the fields. The worker binds it with a
Specified forall, and the wrapper casts a Required one; see Note [Flag cast in
data con wrappers]. A Required binder counts in dataConVisArity: MkW n Int x
builds a value and MkW n b x matches one. Its type or kind can mention the
prefix type variables, the retained fields before it, and the earlier type
variables of the telescope. The worker binds a type variable with a forall at
its position. The wrapper takes it as a type argument there. A case
alternative binds it among the fields; dataConRepInstPat returns it in its
list of field binders. A type pattern binds it at its position, as for a
forall between the fields of an ordinary constructor: MkIx n @t q. Pattern
checking splits the type patterns off before it lines the patterns up with the
fields, and checks them after the skolems of their position (GHC.Tc.Gen.Pat).
A context between fields scopes over the later fields: pattern checking brings
its Givens in after the earlier field patterns, in one evidence group for each
position (cpt_ordered_binds), and the Core alternative binds the evidence
between the fields. When a constructor also has prefix existentials or prefix
dcOtherTheta, pattern checking keeps the prefix evidence in cpt_binds and
places the post-field evidence groups in cpt_ordered_binds; the worker and
Core alternatives bind the prefix existentials and prefix dictionaries before
the fields. The coercions have no runtime representation; class dictionaries
are ordinary lazy dictionary fields.

The user type also binds the primitive equalities (n ~# plus m (S z)), so the
wrapper passes them on to the worker without unboxing. GHC prints them as
(~). The source checker accepts (~), (~~), and ordinary class constraints
(excluding implicit parameters) in this context. The validity check of the
constructor takes its user type with the boxed equalities of the source
(GHC.Tc.TyCl.boxFieldEqualities), because a primitive equality is not a valid
source constraint. A construction site gets a Wanted constraint for each
binder. A match gets a Given constraint for each binder, after the field
patterns. Constructors whose post-field telescope contains only type and
equality binders promote via an Inferred CoVar binder (see Note [Promoting
constructor telescopes with equalities]); post-field class constraints stay
unpromotable per GHC Proposal #547 (see Note [No constraints in kinds] in
GHC.Tc.Validity).
-}

-- | Finds the instantiated types of the arguments required to construct a
-- 'DataCon' representation
-- NB: these INCLUDE any dictionary args
--     but EXCLUDE the data-declaration context, which is discarded
-- It's all post-flattening etc; this is a representation type
--
-- Panics for a constructor with a retained field whose representation
-- argument types mention a retained field, or that binds a type variable
-- after a retained field. 'dataConInstArgTys_maybe' returns 'Nothing' for
-- such a constructor. See Note [Retained constructor field telescopes].
dataConInstArgTys :: DataCon    -- ^ A datacon with no existentials or equality constraints
                                -- However, it can have a dcTheta (notably it can be a
                                -- class dictionary, with superclasses)
                  -> [Type]     -- ^ Instantiated at these types
                  -> [Scaled Type]
dataConInstArgTys dc inst_tys
  = fromMaybe (noFlatFieldsPanic "dataConInstArgTys" dc) (dataConInstArgTys_maybe dc inst_tys)

-- | Like 'dataConInstArgTys', but 'Nothing' for a constructor with a
-- retained field whose representation argument types mention a retained
-- field, or that binds a type variable after a retained field. Use
-- 'GHC.Core.Utils.dataConRepInstPat' for such a constructor.
-- See Note [Retained constructor field telescopes].
dataConInstArgTys_maybe :: DataCon -> [Type] -> Maybe [Scaled Type]
dataConInstArgTys_maybe dc@(MkData {dcUnivTyVars = univ_tvs,
                                    dcExTyCoVars = ex_tvs}) inst_tys
  = assertPpr (univ_tvs `equalLength` inst_tys)
              (text "dataConInstArgTys" <+> ppr dc $$ ppr univ_tvs $$ ppr inst_tys) $
    assertPpr (null ex_tvs) (ppr dc) $
    map (mapScaledType (substTyWith univ_tvs inst_tys)) <$> flatFieldTys dc (dataConRepArgTys dc)

-- | Returns just the instantiated /value/ argument types of a 'DataCon',
-- (excluding dictionary args)
--
-- Panics for a constructor with a retained field whose field types mention
-- a retained field, or that binds a type variable after a retained field.
-- 'dataConInstOrigArgTys_maybe' returns 'Nothing' for such a constructor.
-- See Note [Retained constructor field telescopes].
dataConInstOrigArgTys
        :: DataCon
        -> [Type]       -- Includes existential tyvar args, but NOT
                        -- equality constraints or dicts
        -> [Scaled Type]
-- For vanilla datacons, it's all quite straightforward
-- But for the call in GHC.HsToCore.Match.Constructor, we really do want just
-- the value args
dataConInstOrigArgTys dc inst_tys
  = fromMaybe (noFlatFieldsPanic "dataConInstOrigArgTys" dc) (dataConInstOrigArgTys_maybe dc inst_tys)

-- | Like 'dataConInstOrigArgTys', but 'Nothing' for a constructor with a
-- retained field whose field types mention a retained field, or that binds
-- a type variable after a retained field. Use
-- 'GHC.Core.Utils.dataConRepInstPat' for such a constructor.
-- See Note [Retained constructor field telescopes].
dataConInstOrigArgTys_maybe :: DataCon -> [Type] -> Maybe [Scaled Type]
dataConInstOrigArgTys_maybe dc@(MkData {dcOrigArgTys = arg_tys,
                                        dcUnivTyVars = univ_tvs}) inst_tys
  = assertPpr (tyvars `equalLength` inst_tys)
              (text "dataConInstOrigArgTys" <+> ppr dc $$ ppr tyvars $$ ppr inst_tys) $
    substScaledTys subst <$> flatFieldTys dc arg_tys
  where
    (_, ex_tvs, _, _, _, _) = dataConFullSig dc
    tyvars = univ_tvs ++ ex_tvs
    subst  = zipTCvSubst tyvars inst_tys

-- | The given field types of a constructor, unless a retained field scopes
-- over them: a type mentions a retained field, or the constructor binds a
-- type variable after a retained field.
-- See Note [Retained constructor field telescopes].
flatFieldTys :: DataCon -> [Scaled Type] -> Maybe [Scaled Type]
flatFieldTys dc tys
  | any (isTyVar . ctb_var) (dcTeleBndrs dc) = Nothing
  | any (\(Scaled m ty) -> any (anyFreeVarsOfType (`elemVarSet` fields)) [m, ty]) tys = Nothing
  | otherwise = Just tys
  where
    fields = mkVarSet [b | Just b <- dcOrigArgBinders dc]

noFlatFieldsPanic :: String -> DataCon -> a
noFlatFieldsPanic fun dc
  = pprPanic (fun ++ ": a field type mentions a retained field, or the constructor binds a type variable after a retained field; use dataConRepInstPat")
             (ppr dc)

-- | Given a data constructor @dc@ with /n/ universally quantified type
-- variables @a_{1}@, @a_{2}@, ..., @a_{n}@, and given a list of argument
-- types @dc_args@ of length /m/ where /m/ <= /n/, then:
--
-- @
-- dataConInstUnivs dc dc_args
-- @
--
-- Will return:
--
-- @
-- [dc_arg_{1}, dc_arg_{2}, ..., dc_arg_{m}, a_{m+1}, ..., a_{n}]
-- @
--
-- That is, return the list of universal type variables with
-- @a_{1}@, @a_{2}@, ..., @a_{m}@ instantiated with
-- @dc_arg_{1}@, @dc_arg_{2}@, ..., @dc_arg_{m}@. It is possible for @m@ to
-- be less than @n@, in which case the remaining @n - m@ elements will simply
-- be universal type variables (with their kinds possibly instantiated).
--
-- Examples:
--
-- * Given the data constructor @D :: forall a b. Foo a b@ and
--   @dc_args@ @[Int, Bool]@, then @dataConInstUnivs D dc_args@ will return
--   @[Int, Bool]@.
--
-- * Given the data constructor @D :: forall a b. Foo a b@ and
--   @dc_args@ @[Int]@, then @@dataConInstUnivs D dc_args@ will return
--   @[Int, b]@.
--
-- * Given the data constructor @E :: forall k (a :: k). Bar k a@ and
--   @dc_args@ @[Type]@, then @@dataConInstUnivs D dc_args@ will return
--   @[Type, (a :: Type)]@.
--
-- This is primarily used in @GHC.Tc.Deriv.*@ in service of instantiating data
-- constructors' field types.
-- See @Note [Instantiating field types in stock deriving]@ for a notable
-- example of this.
dataConInstUnivs :: DataCon -> [Type] -> [Type]
dataConInstUnivs dc dc_args = chkAppend dc_args $ map mkTyVarTy dc_args_suffix
  where
    (dc_univs_prefix, dc_univs_suffix)
                        = -- Assert that m <= n
                          assertPpr (dc_args `leLength` dataConUnivTyVars dc)
                                    (text "dataConInstUnivs"
                                      <+> ppr dc_args
                                      <+> ppr (dataConUnivTyVars dc)) $
                          splitAtList dc_args $ dataConUnivTyVars dc
    (_, dc_args_suffix) = substTyVarBndrs prefix_subst dc_univs_suffix
    prefix_subst        = mkTvSubst prefix_in_scope prefix_env
    prefix_in_scope     = mkInScopeSet $ tyCoVarsOfTypes dc_args
    prefix_env          = zipTyEnv dc_univs_prefix dc_args

-- | Returns the argument types of the wrapper, excluding all dictionary arguments
-- and without substituting for any type variables
dataConOrigArgTys :: DataCon -> [Scaled Type]
dataConOrigArgTys dc = dcOrigArgTys dc

-- | Returns constraints in the wrapper type, other than those in the dataConEqSpec
dataConOtherTheta :: DataCon -> ThetaType
dataConOtherTheta dc = dcOtherTheta dc

-- | The supported explicit context of a retained constructor.
-- See Note [Retained constructor equality contexts].
validRetainedConTheta :: ThetaType -> Bool
validRetainedConTheta = all isClassPred

-- | Check the prefix context of a simple retained data family constructor.
-- The worker carries ordinary dictionaries before its retained fields. The
-- wrapper casts only its result. Promotion still rejects a written context.
validRetainedFamilyConTheta :: ThetaType -> Bool
validRetainedFamilyConTheta = all ordinary_class
  where
    ordinary_class pred_ty = case getClassPredTys_maybe pred_ty of
      Just (cls, _) -> not (isEqualityClass cls || isIPClass cls || isCTupleClass cls)
      Nothing       -> False

-- | Return the types of worker value and evidence slots for representation
-- and arity calculations. A retained result proof occupies one zero-bit
-- slot. Its type can refer to an earlier worker binder. For scoped
-- instantiation, use the worker telescope or 'GHC.Core.Utils.dataConRepInstPat'.
dataConRepArgTys :: DataCon -> [Scaled Type]
dataConRepArgTys (MkData { dcRep        = rep
                         , dcEqSpec     = eq_spec
                         , dcOtherTheta = theta
                         , dcOrigArgTys = orig_arg_tys
                         , dcRepTyCon   = tc })
  = case rep of
      DCR { dcr_arg_tys = arg_tys } -> arg_tys
      NoDataConRep
        | isTypeDataTyCon tc -> assert (null theta)   $
                                orig_arg_tys
          -- `type data` declarations can be GADTs (and hence have an eq_spec)
          -- but no wrapper.  They cannot have a theta.
          -- See Note [Type data declarations] in GHC.Rename.Module
          -- You might wonder why we ever call dataConRepArgTys for `type data`;
          -- I think it's because of the call in mkDataCon, which in turn feeds
          -- into dcRepArity, which in turn is used in mkDataConWorkId.
          -- c.f. #23022
        | otherwise          -> assert (null eq_spec) $
                                map unrestricted theta ++ orig_arg_tys

-- | The string @package:module.name@ identifying a constructor, which is attached
-- to its info table and used by the GHCi debugger and the heap profiler
dataConIdentity :: DataCon -> ByteString
-- We want this string to be UTF-8, so we get the bytes directly from the FastStrings.
dataConIdentity dc = LBS.toStrict $ BSB.toLazyByteString $ mconcat
   [ BSB.shortByteString $ fastStringToShortByteString $
       unitFS $ moduleUnit mod
   , BSB.int8 $ fromIntegral (ord ':')
   , BSB.shortByteString $ fastStringToShortByteString $
       moduleNameFS $ moduleName mod
   , BSB.int8 $ fromIntegral (ord '.')
   , BSB.shortByteString $ fastStringToShortByteString $
       occNameFS $ nameOccName name
   ]
  where name = dataConName dc
        mod  = assert (isExternalName name) $ nameModule name

isTupleDataCon :: DataCon -> Bool
isTupleDataCon (MkData {dcRepTyCon = tc}) = isTupleTyCon tc

isBoxedTupleDataCon :: DataCon -> Bool
isBoxedTupleDataCon (MkData {dcRepTyCon = tc}) = isBoxedTupleTyCon tc

isUnboxedTupleDataCon :: DataCon -> Bool
isUnboxedTupleDataCon (MkData {dcRepTyCon = tc}) = isUnboxedTupleTyCon tc

isUnboxedSumDataCon :: DataCon -> Bool
isUnboxedSumDataCon (MkData {dcRepTyCon = tc}) = isUnboxedSumTyCon tc

-- | Vanilla 'DataCon's are those that are nice boring Haskell 98 constructors
isVanillaDataCon :: DataCon -> Bool
isVanillaDataCon dc = dcVanilla dc

-- | Is this the 'DataCon' of a newtype?
isNewDataCon :: DataCon -> Bool
isNewDataCon dc = isNewTyCon (dataConTyCon dc)

-- | Is this data constructor in a "type data" declaration?
-- See Note [Type data declarations] in GHC.Rename.Module.
isTypeDataCon :: DataCon -> Bool
isTypeDataCon dc = isTypeDataTyCon (dataConTyCon dc)

-- | Is this one of the boxing data constructors of Note [Boxing constructors]
-- in GHC.Builtin.WiredIn.Types.Box?
isBoxingDataCon :: DataCon -> Bool
isBoxingDataCon dc
  | (BoxingTyConTag, _) <- unpkUnique $ getUnique dc
  = True
  | otherwise
  = False

isCovertGadtDataCon :: DataCon -> Bool
-- See Note [isCovertGadtDataCon]
isCovertGadtDataCon (MkData { dcUnivTyVars  = univ_tvs
                            , dcEqSpec     = eq_spec
                            , dcRepTyCon   = rep_tc })
  =  not (null eq_spec)                -- There are some constraints
  && not (any is_visible_spec eq_spec) -- But none of them are visible
  where
    visible_univ_tvs :: [TyVar]  -- Visible arguments in result type
    visible_univ_tvs
      = [ univ_tv | (univ_tv, tcb) <- univ_tvs `zip` tyConBinders rep_tc
                  , isVisibleTyConBinder tcb ]

    is_visible_spec :: EqSpec -> Bool
    is_visible_spec (EqSpec univ_tv ty)
       = univ_tv `elem` visible_univ_tvs
         && not (isTyVarTy ty)  -- See Note [isCovertGadtDataCon] for
                                -- an example where 'ty' is a tyvar

isUnaryClassDataCon :: DataCon -> Bool
isUnaryClassDataCon dc = isUnaryClassTyCon (dataConTyCon dc)

-- | Does this data constructor lack an associated top-level binding?
dataConHasNoBinding :: DataCon -> Bool
dataConHasNoBinding dc
  =  isNewDataCon dc
     -- Newtype constructors turn into a cast.
     -- See Note [Newtype workers] in GHC.Types.Id.Make.
  || isUnboxedTupleDataCon dc
  || isUnboxedSumDataCon dc
  || isUnaryClassDataCon dc
     -- Unary class dictionary constructors are eliminated in Core Prep.
     -- See Note [Unary class magic] in GHC.Core.TyCon
  || (isBoxingDataCon dc && not (isNullaryRepDataCon dc))
     -- Non-nullary Box constructors have no binding.
     -- See Note [No implicit binds for Box constructors] in GHC.CoreToStg.AddImplicitBinds.

{- Note [isCovertGadtDataCon]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
(isCovertGadtDataCon K) returns True if K is a GADT data constructor, but
does not /look/ like it. It is used only to help in error message printing.

Consider (#21447)
    type T :: TYPE r -> Type
    data T a where { MkT :: b -> T b }
Here MkT doesn't look GADT-like, but it is. If we make the kind applications
explicit we'd see:
    data T a where { MkT :: b -> T @LiftedRep b }

The test for covert-ness is bit tricky, because we want to see if
  - dcEqSpec is non-empty
  - dcEqSpec does not constrain any of the /required/ (i.e. visible)
    arguments of the TyCon to a non-tyvar

In the example above, the DataCon for MkT will have
    dcUnivTyVars: [(r::RuntimeRep), (a :: TYPE r)]
    dcExTyVars:   [(b :: Type)]
    dcEqSpec:     [(r, LiftedRep), (a, b)]
Here
  * `r :: RuntimeRep` is constrained by dcEqSpec to LiftedRep
  * `a :: TYPE r` is constrained by dcEqSpec to `b :: Type`
But the constraint on `a` is not visible to the user, so this counts
as a covert GADT data con.  The declaration
     MkT :: forall (b :: Type). b -> T b
looks entirely non-GADT-ish.

Wrinkles:
* The visibility or otherwise is a property of the /TyCon/ binders
* The dcUnivTyVars may or may not be the same as the TyCon binders
* So we have to zip them together.
* For a data family the TyCon in question is the /representation/ TyCon
  hence dcRepTyCon
-}


-- | Should this DataCon be allowed in a type even without -XDataKinds?
-- Currently, only Lifted & Unlifted
specialPromotedDc :: DataCon -> Bool
specialPromotedDc = isKindTyCon . dataConTyCon

classDataCon :: Class -> DataCon
classDataCon clas = case tyConDataCons (classTyCon clas) of
                      (dict_constr:no_more) -> assert (null no_more) dict_constr
                      [] -> panic "classDataCon"

dataConCannotMatch :: [Type] -> DataCon -> Bool
-- Returns True iff the data con *definitely cannot* match a
--                  scrutinee of type (T tys)
--                  where T is the dcRepTyCon for the data con
dataConCannotMatch tys con
  | not (null (dataConRepArgBinders con))
  = False -- Do not use the flat signature to instantiate a retained telescope.
          -- See Note [Retained constructor field telescopes].
  -- See (U6) in Note [Implementing unsafeCoerce]
  -- in base:Unsafe.Coerce
  | con `hasKnownKey` unsafeReflDataConKey
                      = False
  | null inst_theta   = False   -- Common
  | all isTyVarTy tys = False   -- Also common
  | otherwise         = typesCantMatch (concatMap predEqs inst_theta)
  where
    (_, inst_theta, _) = dataConInstSig con tys

    -- TODO: could gather equalities from superclasses too
    predEqs pred = case classifyPredType pred of
                     EqPred NomEq ty1 ty2         -> [(ty1, ty2)]
                     ClassPred eq args
                       | eq `hasKey` eqTyConKey
                       , [_, ty1, ty2] <- args    -> [(ty1, ty2)]
                       | eq `hasKey` heqTyConKey
                       , [_, _, ty1, ty2] <- args -> [(ty1, ty2)]
                     _                            -> []

-- | Were the type variables of the data con written in a different order
-- than the regular order (universal tyvars followed by existential tyvars)?
--
-- This is not a cheap test, so we minimize its use in GHC as much as possible.
-- Currently, its only call site in the GHC codebase is in 'mkDataConRep' in
-- "MkId", and so 'dataConUserTyVarsNeedWrapper' is only called at most once
-- during a data constructor's lifetime.

dataConResRepTyArgs :: DataCon -> [Type]
-- Returns the arguments of a GADT version of the /representation/ TyCon
-- Thus   data instance T [(x,y)] z where
--           MkT :: forall p q. Int -> T [(Int,p)] (Maybe q)
-- The "GADT version of the representation type" is
--        data R:T x y z where
--           MkT :: forall p q. Int -> R:T Int p (Maybe q)
-- so dataConResRepTyArgs for MkT returns [Int, p, Maybe q]
-- This is almost the same as (subst eq_spec univ_tvs); but not quite,
--   because eq_spec omits constraint-kinded equalities
dataConResRepTyArgs dc@(MkData { dcRepTyCon = rep_tc, dcOrigResTy = orig_res_ty })
  | Just (fam_tc, fam_args) <- tyConDataFamInst_maybe rep_tc
  = -- fvs(fam_args) = tyConTyVars rep_tc
    -- These tyvars are the domain of subst
    -- Fvs(range(subst)) = tvars of the datacon
    case  tcMatchTy (mkTyConApp fam_tc fam_args) orig_res_ty of
       Just subst -> map (substTyVar subst) (tyConTyVars rep_tc)
       Nothing    -> pprPanic "datacOnResRepTyArgs" $
                     vcat [ ppr dc, ppr fam_tc <+> ppr fam_args
                          , ppr orig_res_ty ]
  | otherwise
  = tyConAppArgs orig_res_ty

checkDataConTyVars :: DataCon -> Bool
-- Check that the worker and wrapper have the same set of type variables
-- See Note [DataCon user type variable binders]
-- Also ensures that no user tyvar is in the eq_spec (the eq_spec should
-- only relate fresh universals from (R2) of the note)
checkDataConTyVars dc@(MkData { dcUnivTyVars = univ_tvs
                              , dcExTyCoVars = ex_tvs
                              , dcEqSpec = eq_spec })
     -- use of sets here: (R1) from the Note
  = mkUnVarSet depleted_worker_vars == mkUnVarSet wrapper_vars &&
    all (not . is_eq_spec_var) wrapper_vars
  where
    worker_vars = univ_tvs ++ ex_tvs
    eq_spec_tvs = mkUnVarSet (map eqSpecTyVar eq_spec)
    is_eq_spec_var = (`elemUnVarSet` eq_spec_tvs)  -- (R2) from the Note
    depleted_worker_vars = filterOut is_eq_spec_var worker_vars

    wrapper_vars = dataConUserTyVars dc

dataConUserTyVarBindersNeedWrapper :: DataCon -> Bool
-- Check whether the worker and wrapper have the same type variables
-- in the same order and with the same visibility. If not, we need a
-- wrapper to swizzle them.
-- See Note [DataCon user type variable binders], as well as
-- Note [Data con wrappers and GADT syntax] for an explanation of what
-- mkDataConRep is doing with this function.
dataConUserTyVarBindersNeedWrapper (MkData { dcUnivTyVars = univ_tvs
                                           , dcExTyCoVars = ex_tvs
                                           , dcUserTyVarBinders = user_tvbs
                                           , dcSourceOrder = source_order
                                           , dcEqSpec = eq_spec })
  = assert (null eq_spec || answer)  -- all GADTs should say "yes" here
    answer
  where
    answer = noncanonical || need_reorder || need_flag_cast
    noncanonical = case source_order of
      LegacyConOrder n -> n /= 0
      OrderedConArgs{} -> True
    need_reorder   = (univ_tvs ++ ex_tvs) /= binderVars user_tvbs
    need_flag_cast = any (not . isCoreTyLamForAllTyFlag)
                         (binderFlags user_tvbs)
      -- See Note [Flag cast in data con wrappers]

{- Note [Flag cast in data con wrappers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider the data declaration

  data G a where
    MkG :: forall a -> a -> G a

The user-facing type of MkG has a 'Required' forall. Workers, on the other hand,
always use 'Specified' foralls (coreTyLamForAllTyFlag). So we need a wrapper:

  wrapper type: forall a -> a -> G a
  worker type:  forall a.   a -> G a

Concretely, it looks like this:

   $WMkG = /\a. \(x:a). MkG a x |> co

where 'co' is a coercion constructed by GHC.Core.Coercion.mkForAllVisCos.
The cast is added by the call to mkCoreTyLams in GHC.Types.Id.Make.mkDataConRep.

In general, wrappers may use 'Inferred', 'Specified', or 'Required' foralls.
However, we do /not/ need a cast to convert 'Inferred' to 'Specified' because they are
'eqType'-equal. Only a 'Required' forall necessitates a cast in the wrapper.

See Note [ForAllTy and type equality], Note [Comparing visibility],
and Note [Required foralls in Core].
-}

{-
%************************************************************************
%*                                                                      *
        Promoting of data types to the kind level
*                                                                      *
************************************************************************

-}

promoteDataCon :: DataCon -> TyCon
promoteDataCon (MkData { dcPromoted = tc }) = tc

-- | Return the number of leading inferred 'Matchability' binders added to
-- 'promoteDataCon' for function-valued constructor fields.
-- See Note [Matchability of promoted constructor function fields].
promotedDataConMatchabilityArity :: DataCon -> Arity
promotedDataConMatchabilityArity con
  | not (null (dataConRepArgBinders con)) = 0
  | otherwise =
      max 0 (tyConArity (promoteDataCon con)
             - length (dataConUserTyVars con)
             - dataConSourceArity con)

-- | Return the leading 'unmatchableDataConTy' arguments for a promoted data
-- constructor.
-- See Note [Matchability of promoted constructor function fields].
promotedDataConMatchabilityArgs :: DataCon -> [Type]
promotedDataConMatchabilityArgs con =
  replicate (promotedDataConMatchabilityArity con) unmatchableDataConTy

-- | Build a promoted data constructor type application with
-- 'unmatchableDataConTy' for all leading 'Matchability' parameters.
-- See Note [Matchability of promoted constructor function fields].
mkPromotedDataConApp :: DataCon -> [Type] -> Type
mkPromotedDataConApp con args =
  mkTyConApp (promoteDataCon con) (promotedDataConMatchabilityArgs con ++ args)

-- | Strip leading 'unmatchableDataConTy' arguments from a promoted data
-- constructor argument list.
-- See Note [Matchability of promoted constructor function fields].
stripPromotedDataConMatchabilityArgs :: DataCon -> [Type] -> Maybe [Type]
stripPromotedDataConMatchabilityArgs con args
  | length ma_args == n_ma
  , all (`eqType` unmatchableDataConTy) ma_args
  = Just rest_args
  | otherwise
  = Nothing
  where
    n_ma = promotedDataConMatchabilityArity con
    (ma_args, rest_args) = splitAt n_ma args

-- | Split a promoted data constructor type application whose leading
-- 'Matchability' arguments are all 'unmatchableDataConTy'.
-- See Note [Matchability of promoted constructor function fields].
splitPromotedDataConApp :: Type -> Maybe (DataCon, [Type])
splitPromotedDataConApp ty = do
  (tc, args) <- splitTyConApp_maybe ty
  con <- isPromotedDataCon_maybe tc
  rest_args <- stripPromotedDataConMatchabilityArgs con args
  pure (con, rest_args)

-- | Replace unmatchable value-arrow annotations on constructor field spines
-- with fresh 'Matchability' type variables for the promoted constructor kind.
-- See Note [Matchability of promoted constructor function fields].
generalisePromotedArgTys :: [Name] -> [Type] -> ([TyVar], [Type], [Name])
generalisePromotedArgTys names0 tys = go_list names0 [] tys
  where
    go_list ns acc [] = (reverse acc, [], ns)
    go_list ns acc (t : ts) =
      let (ns1, acc1, t') = go ns acc t
          (tvs, ts', ns2) = go_list ns1 acc1 ts
      in (tvs, t' : ts', ns2)

    go ns acc (FunTy af ma mult dom res)
      | af == FTF_T_T
      = let (ns1, acc1, ma')
              | ma `eqType` unmatchableDataConTy
              , n : rest <- ns
              = let tv = mkTyVar n matchabilityTy
                in (rest, tv : acc, mkTyVarTy tv)
              | otherwise
              = (ns, acc, ma)
            (ns2, acc2, dom') = go ns1 acc1 dom
            (ns3, acc3, res') = go ns2 acc2 res
        in (ns3, acc3, FunTy af ma' mult dom' res')
    go ns acc ty@(TyConApp tc (ma : rest))
      | isTypeSynonymTyCon tc
      , b : _ <- tyConBinders tc
      , isInferredTyConBinder b
      , tyVarKind (binderVar b) `eqType` matchabilityTy
      , not (any has_unmatchable_fun rest)
      , Just expanded <- coreView ty
      , Just (FTF_T_T, _, _, _, _) <- splitFunTy_maybe expanded
      , ma `eqType` unmatchableDataConTy
      , n : ns_rest <- ns
      = let tv = mkTyVar n matchabilityTy
        in (ns_rest, tv : acc, TyConApp tc (mkTyVarTy tv : rest))
    go ns acc ty
      | Just expanded <- coreView ty
      , has_unmatchable_fun expanded
      = go ns acc expanded
      | otherwise
      = (ns, acc, ty)

    has_unmatchable_fun (FunTy af ma _ dom res)
      | af == FTF_T_T
      = ma `eqType` unmatchableDataConTy
        || has_unmatchable_fun dom
        || has_unmatchable_fun res
    has_unmatchable_fun ty
      | Just expanded <- coreView ty = has_unmatchable_fun expanded
      | otherwise = False

{- Note [Matchability of promoted constructor function fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A value constructor declaration checks its field types at TypeLevel, where bare
function arrows get Unmatchable (U). For example:

  type Exp a = a -> Type
  newtype Endo a = Endo (a -> Exp a)

The runtime constructor `Endo` must keep `(a %U -> Exp @{U} a) %U -> Endo a` so
that runtime lambdas inhabit the field and the newtype coercion stays sound.
When `Endo` is promoted to a kind constructor `'Endo` under DataKinds, however,
type-level defunctionalization libraries apply `'Endo` to matchable type
constructors (`'Endo Pure`) and match `'Endo f` in type families whose result
kind uses matchable arrows (`type family UnEndo (e :: Endo a) :: a -> Exp a`).

`generalisePromotedArgTys` replaces `Unmatchable` on `FTF_T_T` function arrows
along each constructor field's function spine with fresh inferred `Matchability`
parameters at the front of `dcPromoted`:

  'Endo :: forall {m1 :: Matchability} {m2 :: Matchability} {k} (a :: k).
           (a %m1 -> Exp @{m2} a) %M -> Endo a

Only `FTF_T_T` function arrows on the field spine (and synonyms with a leading
inferred `Matchability` binder that expand to an `FTF_T_T` arrow) are
generalized. Arguments to generative or family type constructors inside a field
type keep their declared matchability so kindedness of nested applications is
preserved. Runtime lifting and evaluation paths (`OpenWhnf`, `OpenTypeEval`,
`ClosedEval`, and `SourceTable`) instantiate these leading binders to `U` via
`promotedDataConMatchabilityArity`.
-}

{-
************************************************************************
*                                                                      *
\subsection{Splitting products}
*                                                                      *
************************************************************************
-}

-- | Extract the type constructor, type argument, data constructor and it's
-- /representation/ argument types from a type if it is a product type.
--
-- Precisely, we return @Just@ for any data type that is all of:
--
--  * Concrete (i.e. constructors visible)
--  * Single-constructor
--  * ... which has no existentials
--
-- Whether the type is a @data@ type or a @newtype@.
splitDataProductType_maybe
        :: Type                         -- ^ A product type, perhaps
        -> Maybe (TyCon,                -- The type constructor
                  [Type],               -- Type args of the tycon
                  DataCon,              -- The data constructor
                  [Scaled Type])        -- Its /representation/ arg types

        -- Rejecting existentials means we don't have to worry about
        -- freshening and substituting type variables
        -- (See "GHC.Type.Id.Make.dataConArgUnpack")

splitDataProductType_maybe ty
  | Just (tycon, ty_args) <- splitTyConApp_maybe ty
  , Just con <- tyConSingleDataCon_maybe tycon
  , null (dataConRepArgBinders con) -- A flat result cannot preserve field scope.
  , null (dataConExTyCoVars con) -- no existentials! See above
  = Just (tycon, ty_args, con, dataConInstArgTys con ty_args)
  | otherwise
  = Nothing

-- | Cached 'EqSpec' list for constructors eligible for indexed branch evidence.
-- See Note [Native indexed branch evidence] in "GHC.Core".
dataConNativeIndexedGadtSpecs :: DataCon -> Maybe [EqSpec]
dataConNativeIndexedGadtSpecs = dcNativeIndexedGadtSpecs

-- | Check whether an ordinary constructor needs opaque branch evidence.
-- A promotable retained constructor without a wrapper counts as ordinary.
-- See Note [Native indexed branch evidence] in "GHC.Core" and
-- Note [Opaque evidence for retained constructors].
isNativeOpaqueOrdinaryCon :: DataCon -> Bool
isNativeOpaqueOrdinaryCon con
  = isVanillaAlgTyCon tc && isBoxedDataTyCon tc && not (isTypeDataTyCon tc)
    && all isNativeOpaquePlainCon (tyConDataCons tc)
    && not (isNativeIndexGenericTyCon tc)
  where
    tc = dataConTyCon con

-- | Check the constructor condition of 'isNativeOpaqueOrdinaryCon'.
-- Accept a lazy ordinary constructor with no wrapper, a plain promotable
-- retained constructor with no wrapper, or a promotable retained constructor
-- whose post-field telescope contains only nominal equality coercions and
-- whose EqSpec is empty. Every field must be lifted with multiplicity One or
-- Many.
-- See Note [Opaque evidence for retained constructors].
isNativeOpaquePlainCon :: DataCon -> Bool
isNativeOpaquePlainCon dc
  | null (dataConRepArgBinders dc)
  = isVanillaDataCon dc && isNothing (dataConWrapId_maybe dc)
    && lazy_lifted_fields dc
  | otherwise
  = isNativeIndexedRetainedCon dc && null (dcEqSpec dc)
    && (not (null (dataConTeleBndrs dc))
        || (isVanillaDataCon dc && isNothing (dataConWrapId_maybe dc)))

-- | Check whether a retained constructor can carry opaque indexed branch
-- evidence. Accept a promotable retained constructor with no existentials,
-- no prefix context, no heterogeneous transported result proofs, only nominal
-- equality coercions in its post-field telescope, and only lazy lifted fields
-- of multiplicity One or Many.
-- See Note [Opaque evidence for retained constructors].
isNativeIndexedRetainedCon :: DataCon -> Bool
isNativeIndexedRetainedCon dc
  = not (null (dataConRepArgBinders dc))
    && (dataConHasPromotedRetainedCon dc || dataConHasPromotedRetainedTele dc)
    && null exs && null theta && null (dataConStupidTheta dc)
    && all (isCoVar . ctb_var) tele
    && null (dataConRetainedResultProofs dc)
    && lazy_lifted_fields dc
    && dataConRepArity dc == length specs + length tele + length fields
  where
    (_, exs, specs, theta, fields, _) = dataConFullSig dc
    tele = dataConTeleBndrs dc

lazy_lifted_fields :: DataCon -> Bool
lazy_lifted_fields dc
  = all (not . isBanged) (dataConImplBangs dc)
    && all (\(Scaled mult ty) -> (isOneTy mult || isManyTy mult) && isNativeOpaqueValueType ty)
           (dataConOrigArgTys dc)

{- Note [Opaque evidence for retained constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A dependent match on a foreach value gives each branch an equality between
the value and the constructor of the branch. GHC Proposal #378 says that "the
type-checker can use the matched-against pattern to refine the type", and it
calls this "the essence of informative pattern-matches (also called dependent
pattern-match)". This is the case rule of Pico, Eisenberg's thesis §5.6.5,
rule Alt_Match (Figure 5.6): each alternative has an assumption that relates
the scrutinee to the constructor form.

A datatype can combine ordinary and retained constructors, including retained
constructors with post-field nominal equalities or homogeneous result
equalities:

  data Tm (s :: Sort) where
    Var :: foreach (s :: Sort) -> Nat -> Tm s
    Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s

Tm is not a structural index type (see nativeIndexTypeWith in GHC.Core.Type),
so the structural path does not refine a match on Tm. The opaque path of
Note [Native indexed branch evidence] in GHC.Core refines it. That path
accepts a retained constructor ('isNativeIndexedRetainedCon') when all of
these hold:

  * 'promotedRetainedConFields' or 'promotedRetainedConTelescope' promotes it.
  * It has no prefix existential, no prefix context, no stupid theta, and no
    heterogeneous transported result proofs ('dataConRetainedResultProofs').
  * Every binder in its post-field telescope ('dataConTeleBndrs') is a
    primitive nominal equality 'CoVar' (no late type variables or class
    dictionaries).
  * It has no strict or unpacked fields, and every field is lifted with
    multiplicity One or Many.

'isNativeOpaquePlainCon' admits ordinary vanilla constructors without a
wrapper plus retained constructors that satisfy 'isNativeIndexedRetainedCon'
with an empty 'EqSpec' (and no wrapper when the post-field telescope is
empty). 'nativeIndexedGadtSpecsUncached' accepts all retained constructors
that satisfy 'isNativeIndexedRetainedCon', including those with homogeneous
retained-result 'EqSpec's such as @Var :: foreach (s :: Sort) -> Nat -> Tm s@
or @Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)@.

Each matched branch binds the proof as the last binder of the Core
alternative, after all fields, interleaved post-field equality coercions, and
trailing 'EqSpec' coercions:

  * For @Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s@,
    the worker binds @[o, co, as]@ and the branch proof is
    @cv :: TermVarTy t ~# 'Con \@s o co as@ (exact kind @Tm s@).
  * For @Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)@,
    the worker binds @[o, as, eq_co]@ and the branch proof is
    @cv :: TermVarTy t ~# ('Con o as |> sym (Tm eq_co))@.

Because later field types and equality coercions can mention earlier fields,
'nativeIndexedCon_maybe' splits retained late-evidence worker binders in
worker order, passes each interleaved telescope 'CoVar' as a 'CoercionTy'
argument, walks the promoted constructor kind telescope, and substitutes the
actual retained fields when checking trailing 'EqSpec' equalities.

'tcDataConPatWithIndex' in GHC.Tc.Gen.Pat threads telescope and trailing
'EqSpec' Givens through 'tc_rep_fields', builds the branch proof after the
last field and after all 'EqSpec' Givens, and scopes 'proof_binds' after any
earlier evidence groups via 'cpt_ordered_binds'. It enforces an unrestricted
scrutinee and names wildcard fields as for an ordinary constructor
(see Note [Wildcards in indexed GADT cases] in GHC.Tc.Gen.Pat). A field with
a nested pattern gives no proof. CoreToStg erases the proof. The match does
not force a field.

Interfaces reuse the existing alternative tags ('IfaceOpaqueOrdinaryAltWithProof'
when every constructor of the datatype satisfies 'isNativeOpaquePlainCon',
'IfaceIndexedOrdinaryAltWithProof' for zero-EqSpec constructors alongside an
EqSpec sibling, and 'IfaceIndexedFieldsAltWithProof' for retained-EqSpec
constructors), so the interface binary format does not change.

'isNativeIndexedGadtFieldDomain' still rejects a type with a retained
constructor, so such a type does not become the domain of a retained field.
Saturated applications of constructors that satisfy 'isNativeIndexedRetainedCon'
are admitted as retained call arguments via 'splitNativeRetainedConApp' in
"GHC.Core", 'nameNativeRetainedConFields' in "GHC.CoreToStg.Prep", and
'tcCheckRetainedScalarArgM' in "GHC.Tc.Gen.App". Interfaces encode them with
the existing 'IfaceGeneralIndexedCon' tag.

Retained constructors with late type binders, class-dictionary constraints,
existentials, heterogeneous transported result proofs, or strict, unpacked,
or unlifted fields do not get the proof. In function equations,
'RetainedConstructorRefinement' names such a constructor.
-}

-- | Identify a nullary branch whose result equalities mention universal variables.
-- See Note [Native indexed branch evidence] in "GHC.Core".
isNativeIndexedDiagonalCon :: DataCon -> Bool
isNativeIndexedDiagonalCon con
  | (universals, [], specs@(_ : _), [], [], _) <- dataConFullSig con
  , let eq_tvs = map eqSpecTyVar specs
        non_eq_univs = [tv | tv <- universals, tv `notElem` eq_tvs]
        mentions_univ spec
          = not (noFreeVarsOfType (eqSpecType spec))
            && not (anyFreeVarsOfType (`notElem` non_eq_univs) (eqSpecType spec))
  = any mentions_univ specs
    && all (\spec -> noFreeVarsOfType (eqSpecType spec) || mentions_univ spec) specs
  | otherwise = False

-- | Uncached constructor check that populates 'dcNativeIndexedGadtSpecs'.
-- Calls 'eligible' recursively without reading 'dcNativeIndexedGadtSpecs' on
-- sibling constructors so lazy field evaluation cannot blackhole.
nativeIndexedGadtSpecsUncached :: DataCon -> Maybe [EqSpec]
nativeIndexedGadtSpecsUncached = eligible True
  where
    eligible allow_ordinary con
      | let tc = dataConTyCon con
            is_df = isDataFamInstTyCon tc && isJust (tyConDataFamCoercion_maybe tc)
            tele = dataConTeleBndrs con
      , isVanillaAlgTyCon tc || is_df, isBoxedDataTyCon tc, not (isTypeDataTyCon tc)
      -- See Note [Opaque evidence for retained constructors].
      , null (dataConRepArgBinders con) || isNativeIndexedRetainedCon con
      , (univs, exs, specs, [], fields, _) <- dataConFullSig con
      , all isTyVar exs, null (dataConStupidTheta con)
      , dataConRepArity con == length specs + length tele + length fields
      , all (\(Scaled mult ty) -> (isOneTy mult || isManyTy mult) && isNativeOpaqueValueType ty) fields
      , all (not . isBanged) (dataConImplBangs con)
      , all (\spec -> tyVarKind (eqSpecTyVar spec) `eqType` typeKind (eqSpecType spec)) specs
      , all (\tv -> all (not . anyFreeVarsOfType (== tv) . varType) (univs ++ exs))
            (map eqSpecTyVar specs)
      , case specs of
          [] -> is_df
                || not (null exs)
                || (allow_ordinary &&
                    (any supports_ordinary_sibling (tyConDataCons tc) ||
                     isNativeOpaqueOrdinaryCon con))
          _  -> not (null fields) || not (null exs)
                || all (noFreeVarsOfType . eqSpecType) specs
                || isNativeIndexedDiagonalCon con
      = Just specs
      | otherwise = Nothing

    supports_ordinary_sibling = isJust . eligible False
