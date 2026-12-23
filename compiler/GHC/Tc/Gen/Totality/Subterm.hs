-- | Higher-order structural subterm helpers for totality checking.
module GHC.Tc.Gen.Totality.Subterm
  ( repAltFields
  , hoRecFields
  , firstOrderRecFields
  , isFunLikeType
  , sameInductiveScc
  ) where

import GHC.Prelude

import GHC.Core.DataCon
  ( DataCon, dataConExTyCoVars, dataConHasLateEvidence, dataConRepArgTys
  , dataConTyCon )
import GHC.Core.FamInstEnv (FamInstEnvs)
import GHC.Core.Multiplicity (scaledThing)
import GHC.Core.Positivity
  ( FamReachCache
  , PosFamEnv
  , computeDatatypeSccs
  , isAlgDataTyCon
  , normaliseField
  )
import GHC.Core.TyCo.Rep (Type (..))
import GHC.Core.TyCon
  ( TyCon
  , isCoinductiveTyCon
  , isFamilyTyCon
  , tyConName
  )
import GHC.Core.Type (coreFullView, splitAppTys, tyConAppTyCon_maybe)
import GHC.Types.Id (Id)
import GHC.Types.Name (nameModule_maybe)
import GHC.Types.Name.Env (NameEnv, lookupNameEnv)
import GHC.Types.Name.Set (NameSet, elemNameSet, unitNameSet)
import GHC.Types.Var (Var, isId)
import GHC.Unit.Module (moduleUnit)
import GHC.Utils.Misc (equalLength)

{- Note [Higher-order structural subterms and Acc]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A strictly positive inductive datatype can have function-typed recursive
fields, such as the accessibility predicate

  data Acc r x where
    Acc :: (forall y. r y x -> Acc r y) -> Acc r x

or infinitely branching trees (@data Inf = Leaf | Node (Nat -> Inf)@) or
W-types. When a match binds a field @f@ of constructor @C@ of datatype @T@,
applying @f@ to arguments yields a strict structural subterm of @C f@,
provided @f@'s declared field type in @C@ has at least one value arrow and
returns a datatype @T'@ in the same strictly positive inductive SCC as @T@.

A field can also quantify over types, as in @data T = L | C (forall a. a -> T)@.
The type @a@ can be T itself, so @g (C f) = g (f (C f))@ is accepted. Strict
positivity of the SCC justifies it. The declared type of the field ends in a
member of the SCC, and its argument types mention no member. Build the SCC in
stages: the constructor @C@ takes a field @f :: forall a. a -> T_n@ to a value
of stage @n+1@. The type @a@ is arbitrary, also at T, so @f x@ is in stage @n@
for every argument @x@. The argument does not have to be smaller than @C f@.

Abel and Altenkirch (A Predicative Analysis of Structural Recursion, JFP 2002,
section 1.1) exclude polymorphic fields, because their order puts @f a@ below
@f@ at every result type. Their counterexample is Coquand's
@data V = C (forall a. a -> a)@, where the result of the field is the quantified
type. 'isHoRecField' rejects that field: it requires a result in the SCC.
Abel and Pientka (Wellfounded Recursion with Copatterns, ICFP 2013) prove strong
normalization for such sized types with impredicative quantification.

The argument needs positivity of the classes too. A field
@forall a. c a => a -> T c@ at a class that returns @T c@ is not smaller.
See Note [Class dictionaries in positivity] in GHC.Tc.Gen.Totality.
It also needs that no evidence decides type equality at run time. With
@forall a. Typeable a => a -> T@, a closed function can return its argument at
type T, and that argument can be @C f@. Positivity does not see this. Such
evidence must stay outside the verified part of the libraries.

Soundness requires two separate environments with strict invariants:

  1. 'we_ho_funs' maps a local variable @g@ to its originating pattern-bound
     field @root@ only when @g@'s declared type satisfies 'isHoRecField' (or
     @g@ is a type-only or curried partial application of a variable already
     in 'we_ho_funs' whose result is still function-typed).
  2. 'we_ho_vals' maps a local variable @x@ to @root@ only when @x@ is a
     non-function inductive subterm value obtained either by fully applying a
     'we_ho_funs' variable to value arguments or by projecting a direct
     first-order same-SCC inductive field ('firstOrderRecFields') from a
     'we_ho_vals' scrutinee. 'hoFunRoot' never consults 'we_ho_vals'.

Both restrictions are necessary for soundness:

  * An unrelated polymorphic function field such as
    @data WrapId = WrapId (forall a. a -> a)@ fails 'isHoRecField', so
    @badWrapId w@(WrapId f) = badWrapId (f w)@ is rejected.
  * When matching a subterm value @case f Zero of MkSneaky idFun g -> ...@ on
    @data Sneaky = Leaf | MkSneaky (forall a. a -> a) (Nat -> Sneaky)@, only
    @g@ satisfies 'isHoRecField' (so @g -> f@ enters 'we_ho_funs'), while
    @idFun@ satisfies neither 'isHoRecField' nor 'isFirstOrderRecField' and
    enters neither map. Thus @loop (idFun s)@ is rejected, whereas genuine
    multi-step @Acc@ peeling (@case f y lt of Acc g -> go y2 (g y2 lt2)@) and
    curried applications (@let h = f y in go y (h lt)@) remain accepted.
  * Requiring 'any isValArg args' and @not (isFunLikeType (exprType e))@
    ensures that a type-only or partial application of @f@ stays in
    'we_ho_funs' and is never treated as a saturated subterm value.
-}

-- | Align ordinary constructor alternative binders with 'dataConRepArgTys',
-- stripping leading existential type and coercion variables
-- ('dataConExTyCoVars'). Return empty for constructors with late evidence
-- ('dataConHasLateEvidence').
repAltFields :: DataCon -> [Var] -> [(Id, Type)]
repAltFields dc ordinary_fields
  | dataConHasLateEvidence dc = []
  | let rep_fields = drop (length (dataConExTyCoVars dc)) ordinary_fields
        rep_tys    = map scaledThing (dataConRepArgTys dc)
  , rep_fields `equalLength` rep_tys
  , all isId rep_fields
  = zip rep_fields rep_tys
  | otherwise = []

-- | Pattern-bound fields of @dc@ whose declared type is a strictly positive
-- recursive higher-order field (for example @f@ in @Acc f@ or @Node f@).
-- See Note [Higher-order structural subterms and Acc].
hoRecFields :: FamInstEnvs -> (TyCon -> Bool) -> (TyCon -> TyCon -> Bool) -> DataCon -> [Var] -> [Id]
hoRecFields fam_envs non_pos same_scc dc ordinary_fields
  | non_pos tc || isCoinductiveTyCon tc = []
  | otherwise  =
      [ f
      | (f, arg_ty) <- repAltFields dc ordinary_fields
      , isHoRecField fam_envs same_scc tc arg_ty
      ]
  where
    tc = dataConTyCon dc

-- | Pattern-bound fields of @dc@ whose declared type is a direct first-order
-- occurrence of a datatype in the same strictly positive inductive SCC as
-- @dc@ (with no function arrows).
-- See Note [Higher-order structural subterms and Acc].
firstOrderRecFields :: FamInstEnvs -> (TyCon -> Bool) -> (TyCon -> TyCon -> Bool) -> DataCon -> [Var] -> [Id]
firstOrderRecFields fam_envs non_pos same_scc dc ordinary_fields
  | non_pos tc || isCoinductiveTyCon tc = []
  | otherwise  =
      [ f
      | (f, arg_ty) <- repAltFields dc ordinary_fields
      , isFirstOrderRecField fam_envs same_scc tc arg_ty
      ]
  where
    tc = dataConTyCon dc

-- | Does @ty@ take at least one value argument and return a datatype in the
-- same strictly positive inductive SCC as @tc@?
isHoRecField :: FamInstEnvs -> (TyCon -> TyCon -> Bool) -> TyCon -> Type -> Bool
isHoRecField fam_envs same_scc tc = go False False
  where
    go normed seen_arrow ty = case coreFullView ty of
      FunTy _ _ _ _ res  -> go normed True res
      DepFunTy _ _ res   -> go normed True res
      ForAllTy _ _ res   -> go normed seen_arrow res
      DepDictTy _ res    -> go normed seen_arrow res
      CastTy inner _     -> go normed seen_arrow inner
      app@(AppTy {})
        | not normed
        , Just hd <- tyConAppTyCon_maybe (coreFullView (fst (splitAppTys app)))
        , isFamilyTyCon hd
        -> go True seen_arrow (normaliseField fam_envs ty)
      TyConApp res_tc _
        | not normed, isFamilyTyCon res_tc
        -> go True seen_arrow (normaliseField fam_envs ty)
        | otherwise
        -> seen_arrow && same_scc tc res_tc
      _                  -> False

-- | Does @ty@ directly name a datatype in the same strictly positive inductive
-- SCC as @tc@ with no value arrows (allowing erased 'ForAllTy' quantifiers)?
isFirstOrderRecField :: FamInstEnvs -> (TyCon -> TyCon -> Bool) -> TyCon -> Type -> Bool
isFirstOrderRecField fam_envs same_scc tc = go False
  where
    go normed ty = case coreFullView ty of
      ForAllTy _ _ res  -> go normed res
      CastTy inner _    -> go normed inner
      app@(AppTy {})
        | not normed
        , Just hd <- tyConAppTyCon_maybe (coreFullView (fst (splitAppTys app)))
        , isFamilyTyCon hd
        -> go True (normaliseField fam_envs ty)
      TyConApp res_tc _
        | not normed, isFamilyTyCon res_tc
        -> go True (normaliseField fam_envs ty)
        | otherwise
        -> same_scc tc res_tc
      _                 -> False

-- | Does @ty@ still expect at least one value argument (after stripping
-- outer erased quantifiers, dictionary binders, and casts)?
isFunLikeType :: FamInstEnvs -> Type -> Bool
isFunLikeType fam_envs = go False
  where
    go normed ty = case coreFullView ty of
      FunTy {}         -> True
      DepFunTy {}      -> True
      ForAllTy _ _ res -> go normed res
      DepDictTy _ res  -> go normed res
      CastTy inner _   -> go normed inner
      app@(AppTy {})
        | not normed
        , Just hd <- tyConAppTyCon_maybe (coreFullView (fst (splitAppTys app)))
        , isFamilyTyCon hd
        -> go True (normaliseField fam_envs ty)
      TyConApp tc _
        | not normed, isFamilyTyCon tc
        -> go True (normaliseField fam_envs ty)
      _                -> False

-- | Is @res_tc@ in the same strictly positive inductive SCC as @tc@?
-- Uses the shared lazy SCC map from 'computeDatatypeSccs'. A class can connect
-- the members of an SCC, but a dictionary is never a structural subterm.
-- See Note [Class dictionaries in positivity] in GHC.Tc.Gen.Totality.
sameInductiveScc :: PosFamEnv -> FamReachCache -> FamInstEnvs -> (TyCon -> Bool)
                 -> NameEnv ([TyCon], NameSet) -> TyCon -> TyCon -> Bool
sameInductiveScc pos_env fam_cache fam_envs non_pos scc_env tc res_tc
  | isCoinductiveTyCon tc || isCoinductiveTyCon res_tc = False
  | res_tc == tc = True
  | isAlgDataTyCon res_tc
  , not (non_pos res_tc)
  , sameUnit tc res_tc
  = tyConName res_tc `elemNameSet` sccNamesOf tc
  | otherwise = False
  where
    sameUnit t t' =
      fmap moduleUnit (nameModule_maybe (tyConName t))
        == fmap moduleUnit (nameModule_maybe (tyConName t'))
    sccNamesOf t = case lookupNameEnv scc_env (tyConName t) of
      Just (_, names) -> names
      Nothing ->
        maybe (unitNameSet (tyConName t)) snd
              (lookupNameEnv (computeDatatypeSccs pos_env fam_cache fam_envs [t]) (tyConName t))
