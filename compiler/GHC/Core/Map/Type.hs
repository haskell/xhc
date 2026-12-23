{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998
-}

{-# LANGUAGE DeriveFoldable, DeriveFunctor, TypeFamilies #-}

module GHC.Core.Map.Type (
     -- * Re-export generic interface
   TrieMap(..), XT,

     -- * Maps over 'Type's
   TypeMap, emptyTypeMap, extendTypeMap, lookupTypeMap, foldTypeMap,
   LooseTypeMap,
   -- ** With explicit scoping
   CmEnv, lookupCME, extendTypeMapWithScope, lookupTypeMapWithScope,
   mkDeBruijnContext, extendCME, extendCMEs, emptyCME,

   -- * Utilities for use by friends only
   TypeMapG, lkTypeG, xtTypeG, CoercionMapG,

   DeBruijn(..), deBruijnize, eqDeBruijnType, eqDeBruijnVar,

   BndrMap, xtBndr, lkBndr,
   VarMap, xtVar, lkVar, lkDFreeVar, xtDFreeVar,

   xtDNamed, lkDNamed

   ) where

-- This module is separate from GHC.Core.Map.Expr to avoid a module loop
-- between GHC.Core.Unify (which depends on this module) and GHC.Core

import GHC.Prelude

import GHC.Core.Type
import GHC.Core.Coercion
import GHC.Core.TyCo.Rep
import GHC.Core.TyCon( isForgetfulSynTyCon )
import GHC.Data.TrieMap

import GHC.Data.FastString
import GHC.Data.Pair ( Pair(..) )
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Var
import GHC.Types.Var.Env
import GHC.Types.Unique.DFM
import GHC.Utils.Outputable

import GHC.Utils.Panic

import qualified Data.Map    as Map
import qualified Data.IntMap as IntMap

import Control.Monad ( (>=>) )

-- NB: Be careful about RULES and type families (#5821).  So we should make sure
-- to specify @Key TypeMapX@ (and not @DeBruijn Type@, the reduced form)

{-# SPECIALIZE lkG :: Key TypeMapX     -> TypeMapG a     -> Maybe a #-}
{-# SPECIALIZE lkG :: Key CoercionMapX -> CoercionMapG a -> Maybe a #-}

{-# SPECIALIZE xtG :: Key TypeMapX     -> XT a -> TypeMapG a -> TypeMapG a #-}
{-# SPECIALIZE xtG :: Key CoercionMapX -> XT a -> CoercionMapG a -> CoercionMapG a #-}

{-# SPECIALIZE mapG :: (a -> b) -> TypeMapG a     -> TypeMapG b #-}
{-# SPECIALIZE mapG :: (a -> b) -> CoercionMapG a -> CoercionMapG b #-}

{-# SPECIALIZE fdG :: (a -> b -> b) -> TypeMapG a     -> b -> b #-}
{-# SPECIALIZE fdG :: (a -> b -> b) -> CoercionMapG a -> b -> b #-}

{-
************************************************************************
*                                                                      *
                   Coercions
*                                                                      *
************************************************************************
-}

-- We should really never care about the contents of a coercion. Instead,
-- just look up the coercion's type.
newtype CoercionMap a = CoercionMap (CoercionMapG a)

-- TODO(22292): derive
instance Functor CoercionMap where
    fmap f = \ (CoercionMap m) -> CoercionMap (fmap f m)
    {-# INLINE fmap #-}

instance TrieMap CoercionMap where
   type Key CoercionMap = Coercion
   emptyTM                     = CoercionMap emptyTM
   lookupTM k  (CoercionMap m) = lookupTM (deBruijnize k) m
   alterTM k f (CoercionMap m) = CoercionMap (alterTM (deBruijnize k) f m)
   foldTM k    (CoercionMap m) = foldTM k m
   filterTM f  (CoercionMap m) = CoercionMap (filterTM f m)
   mapMaybeTM f (CoercionMap m) = CoercionMap (mapMaybeTM f m)

type CoercionMapG = GenMap CoercionMapX

-- | Keyed by coercion role, endpoint kinds, and endpoints directly so
-- heterogeneous internal coercions do not call 'coercionType'.
type CoercionEndpointsMap a = TypeMapG (TypeMapG (TypeMapG (TypeMapG a)))

data CoercionMapX a
  = CM { cm_nom   :: CoercionEndpointsMap a
       , cm_rep   :: CoercionEndpointsMap a
       , cm_phant :: CoercionEndpointsMap a
       }

-- TODO(22292): derive
instance Functor CoercionMapX where
    fmap f (CM { cm_nom = nom, cm_rep = rep, cm_phant = phant })
      = CM { cm_nom   = map_endpoints nom
           , cm_rep   = map_endpoints rep
           , cm_phant = map_endpoints phant }
      where
        map_endpoints = fmap (fmap (fmap (fmap f)))
    {-# INLINE fmap #-}

instance TrieMap CoercionMapX where
  type Key CoercionMapX = DeBruijn Coercion
  emptyTM  = CM { cm_nom = emptyTM, cm_rep = emptyTM, cm_phant = emptyTM }
  lookupTM = lkC
  alterTM  = xtC
  foldTM f (CM { cm_nom = nom, cm_rep = rep, cm_phant = phant })
    = fold_endpoints nom . fold_endpoints rep . fold_endpoints phant
    where
      fold_endpoints = foldTM (foldTM (foldTM (foldTM f)))
  filterTM f (CM { cm_nom = nom, cm_rep = rep, cm_phant = phant })
    = CM { cm_nom   = filter_endpoints nom
         , cm_rep   = filter_endpoints rep
         , cm_phant = filter_endpoints phant }
    where
      filter_endpoints = fmap (fmap (fmap (filterTM f)))
  mapMaybeTM f (CM { cm_nom = nom, cm_rep = rep, cm_phant = phant })
    = CM { cm_nom   = mp_endpoints nom
         , cm_rep   = mp_endpoints rep
         , cm_phant = mp_endpoints phant }
    where
      mp_endpoints = fmap (fmap (fmap (mapMaybeTM f)))

instance Eq (DeBruijn Coercion) where
  D env1 co1 == D env2 co2
    = role1 == role2
      && D env1 (typeKind t1l) == D env2 (typeKind t2l)
      && D env1 (typeKind t1r) == D env2 (typeKind t2r)
      && D env1 t1l == D env2 t2l
      && D env1 t1r == D env2 t2r
    where
      (Pair t1l t1r, role1) = coercionKindRole co1
      (Pair t2l t2r, role2) = coercionKindRole co2

lkC :: DeBruijn Coercion -> CoercionMapX a -> Maybe a
lkC (D env co) m
  = (sel >.> lkTypeG (D env (typeKind t1))
         >=> lkTypeG (D env (typeKind t2))
         >=> lkTypeG (D env t1)
         >=> lkTypeG (D env t2)) m
  where
    (Pair t1 t2, role) = coercionKindRole co
    sel = case role of
      Nominal          -> cm_nom
      Representational -> cm_rep
      Phantom          -> cm_phant

xtC :: DeBruijn Coercion -> XT a -> CoercionMapX a -> CoercionMapX a
xtC (D env co) f m
  = case role of
      Nominal          -> m { cm_nom   = upd (cm_nom m) }
      Representational -> m { cm_rep   = upd (cm_rep m) }
      Phantom          -> m { cm_phant = upd (cm_phant m) }
  where
    (Pair t1 t2, role) = coercionKindRole co
    upd em = em |> xtTypeG (D env (typeKind t1))
                |>> xtTypeG (D env (typeKind t2))
                |>> xtTypeG (D env t1)
                |>> xtTypeG (D env t2) f

{-
************************************************************************
*                                                                      *
                   Types
*                                                                      *
************************************************************************
-}

-- | @TypeMapG a@ is a map from @DeBruijn Type@ to @a@.  The extended
-- key makes it suitable for recursive traversal, since it can track binders,
-- but it is strictly internal to this module.  If you are including a 'TypeMap'
-- inside another 'TrieMap', this is the type you want. Note that this
-- lookup does not do a kind-check. Thus, all keys in this map must have
-- the same kind. Also note that this map respects the distinction between
-- @Type@ and @Constraint@, despite the fact that they are equivalent type
-- synonyms in Core.
type TypeMapG = GenMap TypeMapX

-- | Key wrapper for 'TypeMapX' whose 'Eq' instance matches 'lkT' and 'xtT'.
-- See Note [TypeMapG key equality].
newtype TypeMapKey = TMK (DeBruijn Type)

instance Eq TypeMapKey where
  TMK t1 == TMK t2 = eqDeBruijnTypeLoose t1 t2

lkTypeG :: DeBruijn Type -> TypeMapG a -> Maybe a
lkTypeG k = lkG (TMK k)
{-# INLINE lkTypeG #-}

xtTypeG :: DeBruijn Type -> XT a -> TypeMapG a -> TypeMapG a
xtTypeG k = xtG (TMK k)
{-# INLINE xtTypeG #-}

-- | @TypeMapX a@ is the base map from @DeBruijn Type@ to @a@, but without the
-- 'GenMap' optimization. See Note [Computing equality on types] in GHC.Core.Type.
data TypeMapX a
  = TM { tm_var    :: VarMap a
       , tm_termvar :: VarMap a -- See Note [Native type-map keys]
       , tm_termapp :: VarMap (TypeMapG a)
       , tm_depfun :: Map.Map DepFunTyFlag (TypeMapG (TypeMapG (TypeMapG a)))
       , tm_exists :: Map.Map ExistsTyFlag (TypeMapG (TypeMapG a))
       , tm_app    :: TypeMapG (TypeMapG a)  -- Note [Equality on AppTys] in GHC.Core.Type
       , tm_tycon  :: DNameEnv a
       , tm_forall :: ForAllMap (TypeMapG (TypeMapG (BndrMap a)))
             -- Visibility and mode, matchability, body, binder.
             -- See Note [Forall trie partitions] and Note [Binders] in GHC.Core.Map.Expr.
       , tm_tylit  :: TyLitMap a
       , tm_coerce :: Maybe a
       , tm_depdict :: TypeMapG (TypeMapG a)
       , tm_classapp :: DNameEnv (ListMap TypeMapG (TypeMapG (TypeMapG (TypeMapG a))))
       }
    -- Note that there is no tyconapp case; see Note [Equality on AppTys] in GHC.Core.Type

{- Note [Forall trie partitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Visibility and termination mode select one of four fields. Inferred and
specified binders share the invisible field for their mode. This agrees with
eqForAllVis and with singleton comparison. See Note [TypeMapG key equality].

Each lookup and update can select a field directly. Type compression for
HIE files visits many large quantified types, so a separate tree lookup and
update for each quantifier adds allocation.

The field order is invisible programmatic, invisible logical, required
programmatic, then required logical. The Foldable instance preserves the
previous order of the (visibility, termination mode) map keys.
-}
data ForAllMap a = ForAllMap a a a a deriving (Foldable, Functor)

lookupForAll :: ForAllTyFlag -> ForAllMap a -> a
lookupForAll flag (ForAllMap invisP invisL reqP reqL) = case flag of
  InvisibleForAll ProgrammaticMode _ -> invisP
  InvisibleForAll LogicalMode _      -> invisL
  RequiredForAll ProgrammaticMode    -> reqP
  RequiredForAll LogicalMode         -> reqL

alterForAll :: ForAllTyFlag -> (a -> a) -> ForAllMap a -> ForAllMap a
alterForAll flag f (ForAllMap invisP invisL reqP reqL) = case flag of
  InvisibleForAll ProgrammaticMode _ -> ForAllMap (f invisP) invisL reqP reqL
  InvisibleForAll LogicalMode _      -> ForAllMap invisP (f invisL) reqP reqL
  RequiredForAll ProgrammaticMode    -> ForAllMap invisP invisL (f reqP) reqL
  RequiredForAll LogicalMode         -> ForAllMap invisP invisL reqP (f reqL)

{- Note [TypeMapG key equality]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GenMap compresses a single entry as SingletonMap k v. On alterTM, xtG compares
the incoming key with k using Eq (Key m). If the keys compare unequal, xtG
calls the update function on Nothing and converts the node to MultiMap by
inserting k and then the incoming key via alterTM on m.

This conversion is sound only when Eq (Key m) agrees with the bucket partition
of m. If Eq (Key m) returns False for two keys that m stores in the same slot,
the second alterTM overwrites the first entry and drops the old value.

TypeMapX strips casts in CastTy and ignores coercion kinds in CoercionTy,
while eqDeBruijnType checks outer kinds when a cast or coercion is present
(TEQX). When LooseTypeMap (used by TcAppMap for inert_funeqs and inert_dicts)
holds an entry whose cast contains unzonked metavariables, a second entry with
the same underlying type and a different cast can fail eqDeBruijnType yet map
to the same TypeMapX slot, silently discarding an unsolved constraint and
leaving an unfilled coercion hole.

Therefore TypeMapX keys on TypeMapKey, whose Eq instance (eqDeBruijnTypeLoose)
omits the top-level TEQX kind check so that singleton comparison matches lkT
and xtT. The ForAllTy key splits visible from invisible binders and retains
termination mode. It ignores specificity, like eqForAllVis.
eqDeBruijnType and Eq (DeBruijn Type) keep the TEQX kind check for
GHC.Core.Map.Expr and Eq (DeBruijn Coercion).
-}

{- Note [Native type-map keys]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Native types can occur in dictionary constraints and other solver keys.
GenMap compares singleton keys with eqDeBruijnTypeLoose. Larger maps use lkT
and xtT. These operations must use the same native equality and scope rules.
See Note [TypeMapG key equality].

Keep TermVarTy in a separate VarMap from TyVarTy. Reuse eqDeBruijnVar and
lkVar/xtVar. Bound runtime Ids compare by their de Bruijn positions. Free
runtime Ids compare by their Unique. A free Id must not match a bound Id.
The separate fields keep the two type constructors distinct.

TermAppTy has its own head VarMap followed by an argument type map. Compare
the actual scoped head and the argument. This structural lookup does not
decompose an equality proof or assert that runtime functions are injective.

Keep DepFunTy separate from ordinary arrows and erased foralls. Compare its
visibility, domain, and multiplicity in the outer context. Compare its body
after extending each context with the runtime binder. The trie stores
visibility, domain, multiplicity, then the scoped body. This agrees with
DepFunTy equality in GHC.Core.TyCo.Compare and eqDeBruijnType.
It handles nested binders without capturing a free runtime Id. Existing synonym, cast,
and kind handling remains in place. No index evaluation or unification occurs.

A dependent dictionary uses its predicate and the body in the extended
scope. A class selector uses the method's global name and the four type
fields in order. This keeps two different lexical dictionaries distinct.

Agda represents bound variables with de Bruijn indices and Pi codomains as
scoped abstractions (Norell, 2007; Weirich et al., ICFP 2017). Those scope
rules apply here with distinct TypeMap key constructors.
-}

-- | Squeeze out any synonyms, and change TyConApps to nested AppTys. Why the
-- last one? See Note [Equality on AppTys] in GHC.Core.Type
--
-- We also keep (Eq a => a) as a FunTy, distinct from ((->) (Eq a) a).
trieMapView :: Type -> Maybe Type
trieMapView ty
  -- First check for TyConApps that need to be expanded to
  -- AppTy chains.  This includes eliminating FunTy entirely.
  | Just (tc, tys@(_:_)) <- splitTyConApp_maybe ty
  = Just $ foldl' AppTy (mkTyConTy tc) tys

  -- Then resolve any remaining nullary synonyms.
  | Just ty' <- coreView ty
  = Just ty'

trieMapView _ = Nothing

-- TODO(22292): derive
instance Functor TypeMapX where
    fmap f TM
      { tm_var = tvar, tm_termvar = ttermvar, tm_termapp = ttermapp, tm_depfun = tdepfun, tm_exists = texists
      , tm_app = tapp, tm_tycon = ttycon, tm_forall = tforall
      , tm_tylit = tlit, tm_coerce = tcoerce
      , tm_depdict = tdepdict, tm_classapp = tclassapp } = TM
      { tm_var = fmap f tvar
      , tm_termvar = fmap f ttermvar
      , tm_termapp = fmap (fmap f) ttermapp
      , tm_depfun = fmap (fmap (fmap (fmap f))) tdepfun
      , tm_exists = fmap (fmap (fmap f)) texists
      , tm_app = fmap (fmap f) tapp, tm_tycon = fmap f ttycon
      , tm_forall = fmap (fmap (fmap (fmap f))) tforall
      , tm_tylit  = fmap f tlit, tm_coerce = fmap f tcoerce
      , tm_depdict = fmap (fmap f) tdepdict
      , tm_classapp = fmap (fmap (fmap (fmap (fmap f)))) tclassapp }

instance TrieMap TypeMapX where
   type Key TypeMapX = TypeMapKey
   emptyTM  = emptyT
   lookupTM = lkT
   alterTM  = xtT
   foldTM   = fdT
   filterTM = filterT
   mapMaybeTM = mpT

instance Eq (DeBruijn Type) where
  (==) = eqDeBruijnType

-- | An equality relation between two 'Type's (known below as @t1 :: k2@
-- and @t2 :: k2@)
data TypeEquality = TNEQ -- ^ @t1 /= t2@
                  | TEQ  -- ^ @t1 ~ t2@ and there are not casts in either,
                         -- therefore we can conclude @k1 ~ k2@
                  | TEQX -- ^ @t1 ~ t2@ yet one of the types contains a cast so
                         -- they may differ in kind

eqDeBruijnType :: DeBruijn Type -> DeBruijn Type -> Bool
eqDeBruijnType env_t1@(D env1 t1) env_t2@(D env2 t2) =
    -- See Note [Non-trivial definitional equality] in GHC.Core.TyCo.Rep
    -- See Note [Computing equality on types]
    case eqDeBruijnTypeX env_t1 env_t2 of
      TEQX  -> toBool (eqDeBruijnTypeX (D env1 (typeKind t1)) (D env2 (typeKind t2)))
      ty_eq -> toBool ty_eq
  where
    toBool :: TypeEquality -> Bool
    toBool TNEQ = False
    toBool _    = True

-- | Cast- and kind-ignoring structural equality on 'DeBruijn Type'.
-- Matches the trie partition of 'TypeMapX' ('lkT' and 'xtT').
-- See Note [TypeMapG key equality].
eqDeBruijnTypeLoose :: DeBruijn Type -> DeBruijn Type -> Bool
eqDeBruijnTypeLoose env_t1 env_t2 =
    case eqDeBruijnTypeX env_t1 env_t2 of
      TNEQ -> False
      _    -> True

eqDeBruijnTypeX :: DeBruijn Type -> DeBruijn Type -> TypeEquality
eqDeBruijnTypeX = go
  where
    liftEquality :: Bool -> TypeEquality
    liftEquality False = TNEQ
    liftEquality _     = TEQ

    hasCast :: TypeEquality -> TypeEquality
    hasCast TEQ = TEQX
    hasCast eq  = eq

    andEq :: TypeEquality -> TypeEquality -> TypeEquality
    andEq TNEQ _ = TNEQ
    andEq TEQX e = hasCast e
    andEq TEQ  e = e

    -- See Note [Comparing type synonyms] in GHC.Core.TyCo.Compare
    go (D env1 (TyConApp tc1 tys1)) (D env2 (TyConApp tc2 tys2))
      | tc1 == tc2, not (isForgetfulSynTyCon tc1)
      = gos env1 env2 tys1 tys2

    go env_t@(D env t) env_t'@(D env' t')
      | Just new_t  <- coreView t  = go (D env new_t) env_t'
      | Just new_t' <- coreView t' = go env_t (D env' new_t')
      | otherwise
      = case (t, t') of
          -- See Note [Non-trivial definitional equality] in GHC.Core.TyCo.Rep
          (CastTy t1 _, _)  -> hasCast (go (D env t1) (D env t'))
          (_, CastTy t1' _) -> hasCast (go (D env t) (D env t1'))

          -- See Note [Native type-map keys].
          (TermAppTy f a, TermAppTy f' a')
              -> liftEquality (eqDeBruijnVar (D env f) (D env' f')) `andEq`
                 go (D env a) (D env' a')
          (TermVarTy v, TermVarTy v')
              -> liftEquality $ eqDeBruijnVar (D env v) (D env' v')
          (ExistsTy flag v ty, ExistsTy flag' v' ty')
             -> liftEquality (flag == flag') `andEq`
                go (D env (varType v)) (D env' (varType v')) `andEq`
                go (D (extendCME env v) ty) (D (extendCME env' v') ty')
          (DepFunTy vis v ty, DepFunTy vis' v' ty')
              -> liftEquality (vis `eqDepFunVis` vis') `andEq`
                 go (D env (varType v)) (D env' (varType v')) `andEq`
                 go (D (extendCME env v) ty) (D (extendCME env' v') ty') `andEq`
                 go (D env (idMult v)) (D env' (idMult v'))

          (ClassAppTy f insts dict arg kind, ClassAppTy f' insts' dict' arg' kind')
              -> liftEquality (f == f') `andEq`
                 gos env env' (insts ++ [dict, arg, kind]) (insts' ++ [dict', arg', kind'])
          (DepDictTy dict ty, DepDictTy dict' ty')
              -> go (D env (varType dict)) (D env' (varType dict')) `andEq`
                 go (D (extendCME env dict) ty) (D (extendCME env' dict') ty')

          (TyVarTy v, TyVarTy v')
              -> liftEquality $ eqDeBruijnVar (D env v) (D env' v')
          -- See Note [Equality on AppTys] in GHC.Core.Type
          (AppTy t1 t2, s) | Just (t1', t2') <- splitAppTyNoView_maybe s
              -> go (D env t1) (D env' t1') `andEq` go (D env t2) (D env' t2')
          (s, AppTy t1' t2') | Just (t1, t2) <- splitAppTyNoView_maybe s
              -> go (D env t1) (D env' t1') `andEq` go (D env t2) (D env' t2')
          (FunTy v1 ma1 w1 t1 t2, FunTy v1' ma1' w1' t1' t2')

              -> liftEquality (v1 == v1') `andEq`
                 -- NB: eqDeBruijnType does the kind check requested by
                 -- Note [Equality on FunTys] in GHC.Core.TyCo.Rep
                 liftEquality (eqDeBruijnType (D env t1) (D env' t1')) `andEq`
                 liftEquality (eqDeBruijnType (D env t2) (D env' t2')) `andEq`
                 go (D env ma1) (D env' ma1') `andEq`
                 -- Comparing multiplicities last because the test is usually true
                 go (D env w1) (D env w1')
          (TyConApp tc tys, TyConApp tc' tys')
              -> liftEquality (tc == tc') `andEq` gos env env' tys tys'
          (LitTy l, LitTy l')
              -> liftEquality (l == l')
          (ForAllTy ma (Bndr tv vis) ty, ForAllTy ma' (Bndr tv' vis') ty')
              -> -- See Note [ForAllTy and type equality] in
                 -- GHC.Core.TyCo.Compare for why we use `eqForAllVis` here
                 liftEquality (vis `eqForAllVis` vis') `andEq`
                 go (D env ma) (D env' ma') `andEq`
                 go (D env (varType tv)) (D env' (varType tv')) `andEq`
                 go (D (extendCME env tv) ty) (D (extendCME env' tv') ty')
          (CoercionTy {}, CoercionTy {})
              -> TEQX
          _ -> TNEQ

    -- These bangs make 'gos' strict in the CMEnv, which in turn
    -- keeps the CMEnv unboxed across the go/gos mutual recursion
    -- (If you want a test case, T9872c really exercises this code.)
    gos !_  !_  []         []       = TEQ
    gos e1 e2 (ty1:tys1) (ty2:tys2) = go (D e1 ty1) (D e2 ty2) `andEq`
                                      gos e1 e2 tys1 tys2
    gos _  _  _          _          = TNEQ

instance Eq (DeBruijn Var) where
  (==) = eqDeBruijnVar

eqDeBruijnVar :: DeBruijn Var -> DeBruijn Var -> Bool
eqDeBruijnVar (D env1 v1) (D env2 v2) =
    case (lookupCME env1 v1, lookupCME env2 v2) of
        (Just b1, Just b2) -> b1 == b2
        (Nothing, Nothing) -> v1 == v2
        _ -> False

instance {-# OVERLAPPING #-}
         Outputable a => Outputable (TypeMapG a) where
  ppr m = text "TypeMap elts" <+> ppr (foldTM (:) m [])

emptyT :: TypeMapX a
emptyT = TM { tm_var  = emptyTM
            , tm_termvar = emptyTM
            , tm_termapp = emptyTM
            , tm_depfun = Map.empty
            , tm_exists = Map.empty
            , tm_app  = emptyTM
            , tm_tycon  = emptyDNameEnv
            , tm_forall = ForAllMap emptyTM emptyTM emptyTM emptyTM
            , tm_tylit  = emptyTyLitMap
            , tm_coerce = Nothing
            , tm_depdict = emptyTM
            , tm_classapp = emptyDNameEnv }

-----------------
lkT :: TypeMapKey -> TypeMapX a -> Maybe a
lkT (TMK (D env ty)) m = go ty m
  where
    go ty | Just ty' <- trieMapView ty = go ty'
    go (TermVarTy v)              = tm_termvar >.> lkVar env v
    go (TermAppTy f arg)          = tm_termapp >.> lkVar env f >=> lkTypeG (D env arg)
    go (DepDictTy dict ty)       = tm_depdict >.> lkTypeG (D env (varType dict))
                                               >=> lkTypeG (D (extendCME env dict) ty)
    go (ClassAppTy f insts dict arg kind)
      = tm_classapp >.> lkDNamed f >=> lkList lkTypeG (map (D env) insts) >=> lkTypeG (D env dict)
                                   >=> lkTypeG (D env arg) >=> lkTypeG (D env kind)
    go (ExistsTy flag v ty) = tm_exists >.> Map.lookup flag
                                       >=> lkTypeG (D env (varType v))
                                   >=> lkTypeG (D (extendCME env v) ty)
    go (DepFunTy vis v ty)        = tm_depfun >.> Map.lookup (normalizeDepFunVis vis)
                                               >=> lkTypeG (D env (varType v))
                                               >=> lkTypeG (D env (idMult v))
                                               >=> lkTypeG (D (extendCME env v) ty)
    go (TyVarTy v)                 = tm_var    >.> lkVar env v
    go (AppTy t1 t2)               = tm_app    >.> lkTypeG (D env t1)
                                               >=> lkTypeG (D env t2)
    go (TyConApp tc [])            = tm_tycon  >.> lkDNamed tc
    go (LitTy l)                   = tm_tylit  >.> lkTyLit l
    go (ForAllTy ma (Bndr tv vis) ty)
      = (lookupForAll vis . tm_forall) >.> lkTypeG (D env ma)
                                       >=> lkTypeG (D (extendCME env tv) ty)
                                       >=> lkBndr env tv
    go (CastTy t _)                = go t
    go (CoercionTy {})             = tm_coerce

    -- trieMapView has eliminated non-nullary TyConApp
    -- and FunTy into an AppTy chain
    go ty@(TyConApp _ (_:_))       = pprPanic "lkT TyConApp" (ppr ty)
    go ty@(FunTy {})               = pprPanic "lkT FunTy" (ppr ty)

-----------------
xtT :: TypeMapKey -> XT a -> TypeMapX a -> TypeMapX a
xtT (TMK (D env ty)) f m | Just ty' <- trieMapView ty = xtT (TMK (D env ty')) f m

xtT (TMK (D env (TermVarTy v)))     f m = m { tm_termvar = tm_termvar m |> xtVar env v f }
xtT (TMK (D env (TermAppTy fun arg))) f m
  = m { tm_termapp = tm_termapp m |> xtVar env fun |>> xtTypeG (D env arg) f }
xtT (TMK (D env (DepDictTy dict ty))) f m
  = m { tm_depdict = tm_depdict m |> xtTypeG (D env (varType dict))
                                  |>> xtTypeG (D (extendCME env dict) ty) f }
xtT (TMK (D env (ClassAppTy method insts dict arg kind))) f m
  = m { tm_classapp = tm_classapp m |> xtDNamed method
                                    |>> xtList xtTypeG (map (D env) insts) |>> xtTypeG (D env dict)
                                    |>> xtTypeG (D env arg) |>> xtTypeG (D env kind) f }
xtT (TMK (D env (ExistsTy flag v ty))) f m
  = m { tm_exists = tm_exists m |> alterTM flag
                                |>> xtTypeG (D env (varType v))
                                |>> xtTypeG (D (extendCME env v) ty) f }
xtT (TMK (D env (DepFunTy vis v ty))) f m
  = m { tm_depfun = tm_depfun m |> alterTM (normalizeDepFunVis vis)
                                |>> xtTypeG (D env (varType v))
                                |>> xtTypeG (D env (idMult v))
                                |>> xtTypeG (D (extendCME env v) ty) f }
xtT (TMK (D env (TyVarTy v)))       f m = m { tm_var    = tm_var m |> xtVar env v f }
xtT (TMK (D env (AppTy t1 t2)))     f m = m { tm_app    = tm_app m |> xtTypeG (D env t1)
                                                                   |>> xtTypeG (D env t2) f }
xtT (TMK (D _   (TyConApp tc [])))  f m = m { tm_tycon  = tm_tycon m |> xtDNamed tc f }
xtT (TMK (D _   (LitTy l)))         f m = m { tm_tylit  = tm_tylit m |> xtTyLit l f }
xtT (TMK (D env (CastTy t _)))      f m = xtT (TMK (D env t)) f m
xtT (TMK (D _   (CoercionTy {})))   f m = m { tm_coerce = tm_coerce m |> f }
xtT (TMK (D env (ForAllTy ma (Bndr tv vis) ty))) f m
  = m { tm_forall = alterForAll vis update (tm_forall m) }
  where
    update tm = tm |> xtTypeG (D env ma)
                   |>> xtTypeG (D (extendCME env tv) ty)
                   |>> xtBndr env tv f

-- trieMapView has eliminated non-nullary TyConApp
-- and FunTy into an AppTy chain
xtT (TMK (D _   ty@(TyConApp _ (_:_)))) _ _ = pprPanic "xtT TyConApp" (ppr ty)
xtT (TMK (D _   ty@(FunTy {})))         _ _ = pprPanic "xtT FunTy" (ppr ty)

fdT :: (a -> b -> b) -> TypeMapX a -> b -> b
fdT k m = foldTM k (tm_var m)
        . foldTM k (tm_termvar m)
        . foldTM (foldTM k) (tm_termapp m)
        . foldTM (foldTM (foldTM (foldTM k))) (tm_depfun m)
        . foldTM (foldTM (foldTM k)) (tm_exists m)
        . foldTM (foldTM k) (tm_app m)
        . foldTM k (tm_tycon m)
        . (\acc -> foldr (foldTM (foldTM (foldTM k))) acc (tm_forall m))
        . foldTyLit k (tm_tylit m)
        . foldMaybe k (tm_coerce m)
        . foldTM (foldTM k) (tm_depdict m)
        . foldTM (foldTM (foldTM (foldTM (foldTM k)))) (tm_classapp m)

filterT :: (a -> Bool) -> TypeMapX a -> TypeMapX a
filterT f (TM { tm_var  = tvar, tm_termvar = ttermvar, tm_termapp = ttermapp, tm_depfun = tdepfun, tm_exists = texists
              , tm_app = tapp, tm_tycon = ttycon
              , tm_forall = tforall, tm_tylit = tlit
              , tm_coerce = tcoerce, tm_depdict = tdepdict, tm_classapp = tclassapp })
  = TM { tm_var    = filterTM f tvar
       , tm_termvar = filterTM f ttermvar
       , tm_termapp = fmap (filterTM f) ttermapp
       , tm_depfun = fmap (fmap (fmap (filterTM f))) tdepfun
       , tm_exists = fmap (fmap (filterTM f)) texists
       , tm_app    = fmap (filterTM f) tapp
       , tm_tycon  = filterTM f ttycon
       , tm_forall = fmap (fmap (fmap (filterTM f))) tforall
       , tm_tylit  = filterTM f tlit
       , tm_coerce = filterMaybe f tcoerce
       , tm_depdict = fmap (filterTM f) tdepdict
       , tm_classapp = fmap (fmap (fmap (fmap (filterTM f)))) tclassapp }

------------------------
data NumericTyLitKind
  = NaturalLit
  | IntPrimLit
  | WordPrimLit
  | Int8PrimLit
  | Int16PrimLit
  | Int32PrimLit
  | Int64PrimLit
  | Word8PrimLit
  | Word16PrimLit
  | Word32PrimLit
  | Word64PrimLit
  | BigNatPrimLit
  | FloatPrimLit
  | DoublePrimLit
  deriving (Eq, Ord)

data TyLitMap a = TLM { tlm_number :: Map.Map (NumericTyLitKind, Integer) a
                      , tlm_string :: UniqDFM  FastString a
                      , tlm_char   :: Map.Map Char a
                      }

-- TODO(22292): derive
instance Functor TyLitMap where
    fmap f TLM { tlm_number = tn, tlm_string = ts, tlm_char = tc } = TLM
      { tlm_number = Map.map f tn, tlm_string = mapUDFM f ts, tlm_char = Map.map f tc }

instance TrieMap TyLitMap where
   type Key TyLitMap = TyLit
   emptyTM  = emptyTyLitMap
   lookupTM = lkTyLit
   alterTM  = xtTyLit
   foldTM   = foldTyLit
   filterTM = filterTyLit
   mapMaybeTM = mpTyLit

emptyTyLitMap :: TyLitMap a
emptyTyLitMap = TLM { tlm_number = Map.empty, tlm_string = emptyUDFM, tlm_char = Map.empty }

lkTyLit :: TyLit -> TyLitMap a -> Maybe a
lkTyLit l =
  case l of
    NumTyLit n -> tlm_number >.> Map.lookup (NaturalLit, n)
    IntPrimTyLit n -> tlm_number >.> Map.lookup (IntPrimLit, n)
    WordPrimTyLit n -> tlm_number >.> Map.lookup (WordPrimLit, n)
    Int8PrimTyLit n -> tlm_number >.> Map.lookup (Int8PrimLit, n)
    Int16PrimTyLit n -> tlm_number >.> Map.lookup (Int16PrimLit, n)
    Int32PrimTyLit n -> tlm_number >.> Map.lookup (Int32PrimLit, n)
    Int64PrimTyLit n -> tlm_number >.> Map.lookup (Int64PrimLit, n)
    Word8PrimTyLit n -> tlm_number >.> Map.lookup (Word8PrimLit, n)
    Word16PrimTyLit n -> tlm_number >.> Map.lookup (Word16PrimLit, n)
    Word32PrimTyLit n -> tlm_number >.> Map.lookup (Word32PrimLit, n)
    Word64PrimTyLit n -> tlm_number >.> Map.lookup (Word64PrimLit, n)
    BigNatPrimTyLit n -> tlm_number >.> Map.lookup (BigNatPrimLit, n)
    FloatPrimTyLit w -> tlm_number >.> Map.lookup (FloatPrimLit, toInteger w)
    DoublePrimTyLit w -> tlm_number >.> Map.lookup (DoublePrimLit, toInteger w)
    StrTyLit n -> tlm_string >.> (`lookupUDFM` n)
    CharTyLit n -> tlm_char >.> Map.lookup n

xtTyLit :: TyLit -> XT a -> TyLitMap a -> TyLitMap a
xtTyLit l f m =
  case l of
    NumTyLit n ->  m { tlm_number = Map.alter f (NaturalLit, n) (tlm_number m) }
    IntPrimTyLit n -> m { tlm_number = Map.alter f (IntPrimLit, n) (tlm_number m) }
    WordPrimTyLit n -> m { tlm_number = Map.alter f (WordPrimLit, n) (tlm_number m) }
    Int8PrimTyLit n -> m { tlm_number = Map.alter f (Int8PrimLit, n) (tlm_number m) }
    Int16PrimTyLit n -> m { tlm_number = Map.alter f (Int16PrimLit, n) (tlm_number m) }
    Int32PrimTyLit n -> m { tlm_number = Map.alter f (Int32PrimLit, n) (tlm_number m) }
    Int64PrimTyLit n -> m { tlm_number = Map.alter f (Int64PrimLit, n) (tlm_number m) }
    Word8PrimTyLit n -> m { tlm_number = Map.alter f (Word8PrimLit, n) (tlm_number m) }
    Word16PrimTyLit n -> m { tlm_number = Map.alter f (Word16PrimLit, n) (tlm_number m) }
    Word32PrimTyLit n -> m { tlm_number = Map.alter f (Word32PrimLit, n) (tlm_number m) }
    Word64PrimTyLit n -> m { tlm_number = Map.alter f (Word64PrimLit, n) (tlm_number m) }
    BigNatPrimTyLit n -> m { tlm_number = Map.alter f (BigNatPrimLit, n) (tlm_number m) }
    FloatPrimTyLit w -> m { tlm_number = Map.alter f (FloatPrimLit, toInteger w) (tlm_number m) }
    DoublePrimTyLit w -> m { tlm_number = Map.alter f (DoublePrimLit, toInteger w) (tlm_number m) }
    StrTyLit n ->  m { tlm_string = alterUDFM  f (tlm_string m) n }
    CharTyLit n -> m { tlm_char = Map.alter f n (tlm_char m) }

foldTyLit :: (a -> b -> b) -> TyLitMap a -> b -> b
foldTyLit l m = flip (foldUDFM l)  (tlm_string m)
              . flip (Map.foldr l) (tlm_number m)
              . flip (Map.foldr l) (tlm_char m)

filterTyLit :: (a -> Bool) -> TyLitMap a -> TyLitMap a
filterTyLit f (TLM { tlm_number = tn, tlm_string = ts, tlm_char = tc })
  = TLM { tlm_number = Map.filter f tn, tlm_string = filterUDFM f ts, tlm_char = Map.filter f tc }

mpTyLit :: (a -> Maybe b) -> TyLitMap a -> TyLitMap b
mpTyLit f (TLM { tlm_number = tn, tlm_string = ts, tlm_char = tc })
  = TLM { tlm_number = Map.mapMaybe f tn, tlm_string = mapMaybeUDFM f ts, tlm_char = Map.mapMaybe f tc }

-------------------------------------------------
-- | @TypeMap a@ is a map from 'Type' to @a@.  If you are a client, this
-- is the type you want. The keys in this map may have different kinds.
newtype TypeMap a = TypeMap (TypeMapG (TypeMapG a))

-- TODO(22292): derive
instance Functor TypeMap where
    fmap f = \ (TypeMap m) -> TypeMap (fmap (fmap f) m)
    {-# INLINE fmap #-}

lkTT :: DeBruijn Type -> TypeMap a -> Maybe a
lkTT (D env ty) (TypeMap m) = lkTypeG (D env $ typeKind ty) m
                          >>= lkTypeG (D env ty)

xtTT :: DeBruijn Type -> XT a -> TypeMap a -> TypeMap a
xtTT (D env ty) f (TypeMap m)
  = TypeMap (m |> xtTypeG (D env $ typeKind ty)
               |>> xtTypeG (D env ty) f)

-- Below are some client-oriented functions which operate on 'TypeMap'.

instance TrieMap TypeMap where
    type Key TypeMap = Type
    emptyTM = TypeMap emptyTM
    lookupTM k m = lkTT (deBruijnize k) m
    alterTM k f m = xtTT (deBruijnize k) f m
    foldTM k (TypeMap m) = foldTM (foldTM k) m
    filterTM f (TypeMap m) = TypeMap (fmap (filterTM f) m)
    mapMaybeTM f (TypeMap m) = TypeMap (fmap (mapMaybeTM f) m)

foldTypeMap :: (a -> b -> b) -> b -> TypeMap a -> b
foldTypeMap k z m = foldTM k m z

emptyTypeMap :: TypeMap a
emptyTypeMap = emptyTM

lookupTypeMap :: TypeMap a -> Type -> Maybe a
lookupTypeMap cm t = lookupTM t cm

extendTypeMap :: TypeMap a -> Type -> a -> TypeMap a
extendTypeMap m t v = alterTM t (const (Just v)) m

lookupTypeMapWithScope :: TypeMap a -> CmEnv -> Type -> Maybe a
lookupTypeMapWithScope m cm t = lkTT (D cm t) m

-- | Extend a 'TypeMap' with a type in the given context.
-- @extendTypeMapWithScope m (mkDeBruijnContext [a,b,c]) t v@ is equivalent to
-- @extendTypeMap m (forall a b c. t) v@, but allows reuse of the context over
-- multiple insertions.
extendTypeMapWithScope :: TypeMap a -> CmEnv -> Type -> a -> TypeMap a
extendTypeMapWithScope m cm t v = xtTT (D cm t) (const (Just v)) m

-- | Construct a deBruijn environment with the given variables in scope.
-- e.g. @mkDeBruijnEnv [a,b,c]@ constructs a context @forall a b c.@
mkDeBruijnContext :: [Var] -> CmEnv
mkDeBruijnContext = extendCMEs emptyCME

-- | A 'LooseTypeMap' doesn't do a kind-check. Thus, when lookup up (t |> g),
-- you'll find entries inserted under (t), even if (g) is non-reflexive.
newtype LooseTypeMap a = LooseTypeMap (TypeMapG a)

-- TODO(22292): derive
instance Functor LooseTypeMap where
    fmap f = \ (LooseTypeMap m) -> LooseTypeMap (fmap f m)
    {-# INLINE fmap #-}

instance TrieMap LooseTypeMap where
  type Key LooseTypeMap = Type
  emptyTM = LooseTypeMap emptyTM
  lookupTM k (LooseTypeMap m) = lkTypeG (deBruijnize k) m
  alterTM k f (LooseTypeMap m) = LooseTypeMap (xtTypeG (deBruijnize k) f m)
  foldTM f (LooseTypeMap m) = foldTM f m
  filterTM f (LooseTypeMap m) = LooseTypeMap (filterTM f m)
  mapMaybeTM f (LooseTypeMap m) = LooseTypeMap (mapMaybeTM f m)

{-
************************************************************************
*                                                                      *
                   Variables
*                                                                      *
************************************************************************
-}

type BoundVar = Int  -- Bound variables are deBruijn numbered
type BoundVarMap a = IntMap.IntMap a

data CmEnv = CME { cme_next :: !BoundVar
                 , cme_env  :: VarEnv BoundVar }

emptyCME :: CmEnv
emptyCME = CME { cme_next = 0, cme_env = emptyVarEnv }

extendCME :: CmEnv -> Var -> CmEnv
extendCME (CME { cme_next = bv, cme_env = env }) v
  = CME { cme_next = bv+1, cme_env = extendVarEnv env v bv }

extendCMEs :: CmEnv -> [Var] -> CmEnv
extendCMEs env vs = foldl' extendCME env vs

lookupCME :: CmEnv -> Var -> Maybe BoundVar
lookupCME (CME { cme_env = env }) v = lookupVarEnv env v

-- | @DeBruijn a@ represents @a@ modulo alpha-renaming.  This is achieved
-- by equipping the value with a 'CmEnv', which tracks an on-the-fly deBruijn
-- numbering.  This allows us to define an 'Eq' instance for @DeBruijn a@, even
-- if this was not (easily) possible for @a@.  Note: we purposely don't
-- export the constructor.  Make a helper function if you find yourself
-- needing it.
data DeBruijn a = D CmEnv a

-- | Synthesizes a @DeBruijn a@ from an @a@, by assuming that there are no
-- bound binders (an empty 'CmEnv').  This is usually what you want if there
-- isn't already a 'CmEnv' in scope.
deBruijnize :: a -> DeBruijn a
deBruijnize = D emptyCME

instance Eq (DeBruijn a) => Eq (DeBruijn [a]) where
    D _   []     == D _    []       = True
    D env (x:xs) == D env' (x':xs') = D env x  == D env' x' &&
                                      D env xs == D env' xs'
    _            == _               = False

--------- Variable binders -------------

-- | A 'BndrMap' is a 'TypeMapG' which allows us to distinguish between
-- binding forms whose binders have different types.  For example,
-- if we are doing a 'TrieMap' lookup on @\(x :: Int) -> ()@, we should
-- not pick up an entry in the 'TrieMap' for @\(x :: Bool) -> ()@:
-- we can disambiguate this by matching on the type (or kind, if this
-- a binder in a type) of the binder.
--
-- The map ignores the multiplicity of the binder.
-- See Note [Binders] in GHC.Core.Map.Expr.
type BndrMap = TypeMapG

-- We need to use 'BndrMap' for 'Coercion', 'CoreExpr' AND 'Type', since all
-- of these data types have binding forms.

lkBndr :: CmEnv -> Var -> BndrMap a -> Maybe a
lkBndr env v m = lkTypeG (D env (varType v)) m

xtBndr :: CmEnv -> Var -> XT a -> BndrMap a -> BndrMap a
xtBndr env v f = xtTypeG (D env (varType v)) f

--------- Variable occurrence -------------
data VarMap a = VM { vm_bvar   :: BoundVarMap a  -- Bound variable
                   , vm_fvar   :: DVarEnv a }      -- Free variable

-- TODO(22292): derive
instance Functor VarMap where
    fmap f VM { vm_bvar = bv, vm_fvar = fv } = VM { vm_bvar = fmap f bv, vm_fvar = fmap f fv }

instance TrieMap VarMap where
   type Key VarMap = Var
   emptyTM  = VM { vm_bvar = IntMap.empty, vm_fvar = emptyDVarEnv }
   lookupTM = lkVar emptyCME
   alterTM  = xtVar emptyCME
   foldTM   = fdVar
   filterTM = ftVar
   mapMaybeTM = mpVar

lkVar :: CmEnv -> Var -> VarMap a -> Maybe a
lkVar env v
  | Just bv <- lookupCME env v = vm_bvar >.> lookupTM bv
  | otherwise                  = vm_fvar >.> lkDFreeVar v

xtVar :: CmEnv -> Var -> XT a -> VarMap a -> VarMap a
xtVar env v f m
  | Just bv <- lookupCME env v = m { vm_bvar = vm_bvar m |> alterTM bv f }
  | otherwise                  = m { vm_fvar = vm_fvar m |> xtDFreeVar v f }

fdVar :: (a -> b -> b) -> VarMap a -> b -> b
fdVar k m = foldTM k (vm_bvar m)
          . foldTM k (vm_fvar m)

lkDFreeVar :: Var -> DVarEnv a -> Maybe a
lkDFreeVar var env = lookupDVarEnv env var

xtDFreeVar :: Var -> XT a -> DVarEnv a -> DVarEnv a
xtDFreeVar v f m = alterDVarEnv f m v

ftVar :: (a -> Bool) -> VarMap a -> VarMap a
ftVar f (VM { vm_bvar = bv, vm_fvar = fv })
  = VM { vm_bvar = filterTM f bv, vm_fvar = filterTM f fv }

mpVar :: (a -> Maybe b) -> VarMap a -> VarMap b
mpVar f (VM { vm_bvar = bv, vm_fvar = fv })
  = VM { vm_bvar = mapMaybeTM f bv, vm_fvar = mapMaybeTM f fv }

-------------------------------------------------
lkDNamed :: NamedThing n => n -> DNameEnv a -> Maybe a
lkDNamed n env = lookupDNameEnv env (getName n)

xtDNamed :: NamedThing n => n -> XT a -> DNameEnv a -> DNameEnv a
xtDNamed tc f m = alterDNameEnv f m (getName tc)

mpT :: (a -> Maybe b) -> TypeMapX a -> TypeMapX b
mpT f (TM { tm_var  = tvar, tm_termvar = ttermvar, tm_termapp = ttermapp, tm_depfun = tdepfun, tm_exists = texists
          , tm_app = tapp, tm_tycon = ttycon
          , tm_forall = tforall, tm_tylit = tlit
          , tm_coerce = tcoerce, tm_depdict = tdepdict, tm_classapp = tclassapp })
  = TM { tm_var    = mapMaybeTM f tvar
       , tm_termvar = mapMaybeTM f ttermvar
       , tm_termapp = fmap (mapMaybeTM f) ttermapp
       , tm_depfun = fmap (fmap (fmap (mapMaybeTM f))) tdepfun
       , tm_exists = fmap (fmap (mapMaybeTM f)) texists
       , tm_app    = fmap (mapMaybeTM f) tapp
       , tm_tycon  = mapMaybeTM f ttycon
       , tm_forall = fmap (fmap (fmap (mapMaybeTM f))) tforall
       , tm_tylit  = mapMaybeTM f tlit
       , tm_coerce = tcoerce >>= f
       , tm_depdict = fmap (mapMaybeTM f) tdepdict
       , tm_classapp = fmap (fmap (fmap (fmap (mapMaybeTM f)))) tclassapp }
