-- | Demand-driven call-by-need weak-head normalizer and finite value readback
-- for open Core expressions with rigid variables and GADT equalities.
--
-- See Note [Observing open Core] and Note [Observing indexed constructor cases].
module GHC.Core.OpenWhnf
  ( EvalFailure(..)
  , Whnf(..)
  , Neutral(..)
  , Suspension
  , CaseContinuation(..)
  , openWhnfM, openWhnfWithLocalM, openWhnfTraceM, CaseStep(..)
  , checkedMultiplicityCast
  , openFamilyReduction
  , openDataConFieldTypes, openIndexedDataCon, openRetainedDataCon, openReadbackM, OpenReadbackFailure(..)
  , appliedKind, checkedPromoted, dataConSourceTelescope
  , isOpenPrimitiveResultKind, boxedFloatingLiteralType
  , openExprEqM
  , neutralRigidVar
  ) where

import GHC.Prelude

import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE, withExceptT)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, mapStateT, put, runStateT)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (isJust, isNothing)
import GHC.Builtin.KnownKeys (buildIdKey, hasKey)
import GHC.Builtin.PrimOps (PrimOp(..))
import GHC.Builtin.WiredIn.Prim
  ( charPrimTy, doublePrimTy, floatPrimTy, intPrimTy, wordPrimTy
  , int8PrimTy, int16PrimTy, int32PrimTy, int64PrimTy
  , word8PrimTy, word16PrimTy, word32PrimTy, word64PrimTy )
import GHC.Builtin.WiredIn.Types
  (charDataCon, charTy, consDataCon, doubleDataCon, floatDataCon, listTyCon, mkCharPrimLitTy,
   mkPromotedPairTy, nilDataCon, pairTyCon, tupleDataCon, unboxedUnitDataCon, unboxedUnitTy,
   unmatchableDataConTy)
import GHC.Core.Coercion (coercionLKind, coercionRKind, coercionType, isReflCo, mkNomReflCo, mkSymCo, mkTransCo)
import GHC.Core.FamInstEnv (emptyFamInstEnvs, reduceTyFamApp_maybe)
import GHC.Core.Coercion.Axiom (CoAxiomRule(UnbranchedAxiom), Role(Nominal), coAxiomTyCon)
import GHC.Core.Reduction
  (Reduction(..), Reductions(..), isReflRedn, mkAppRedn, mkFunRedn, mkReflRedn, mkTransRedn, mkTyConAppRedn, unzipRedns)
import GHC.Core.DataCon
  ( DataCon, dataConWorkId, dataConTyCon, dataConFullSig, dataConRepArity
  , dataConRepArgTys, dataConExTyCoVars, dataConTagZ, eqSpecPair
  , dataConRepArgBinders, dataConStupidTheta, dataConImplBangs
  , dataConWrapId_maybe, dataConUserTyVars, dataConUnivTyVars
  , ConTeleBndr(ctb_var), dataConHasPromotedRetainedCon, dataConHasPromotedRetainedTele
  , dataConInstOrigArgTys_maybe, dataConTeleBndrs, promoteDataCon
  , promotedDataConMatchabilityArgs, promotedRetainedConFields
  , instRetainedFieldType, mkPromotedDataConApp, promotedRetainedFields
  , isBanged, isTypeDataCon, isVanillaDataCon )
import GHC.Core (Alt(..), AltCon(..), Bind(..), CoreAlt, CoreExpr, Expr(..), collectArgs, isTyCoArg, mkApps)
import GHC.Core.FVs (exprFreeVars)
import GHC.Core.Opt.Arity (etaExpand)
import GHC.Core.Subst (Subst, extendCvSubst, extendTvSubst, mkEmptySubst, substExpr, substTy)
import GHC.Core.TyCo.Compare (eqType, eqTypeIgnoringMultiplicity, eqTypes)
import GHC.Core.TyCon
  ( closedFamilyTyConCoAxiom_maybe, isBoxedDataTyCon, isClassTyCon
  , isNewTyCon, isUnaryClassTyCon, newTyConCo_maybe, tyConDataCons, tyConKind, tyConResKind
  , tyConSingleDataCon_maybe )
import GHC.Core.TyCo.Rep
  ( Coercion(..), MCoercion(MRefl), Type(LitTy, TermVarTy)
  , TyLit(DoublePrimTyLit, FloatPrimTyLit, IntPrimTyLit, WordPrimTyLit,
          Int8PrimTyLit, Int16PrimTyLit, Int32PrimTyLit, Int64PrimTyLit,
          Word8PrimTyLit, Word16PrimTyLit, Word32PrimTyLit, Word64PrimTyLit)
  , UnivCoProvenance(SubMultProv)
  , UnivCoDeps(NoUnivCoDeps), scaledThing )
import GHC.Core.TyCo.FVs (anyFreeVarsOfType, noFreeVarsOfType, tyCoVarsOfTypeList)
import GHC.Core.Type
  ( FunTyFlag(FTF_T_T), Kind, Type, isCoercionTy, isConstraintLikeKind, isLiftedTypeKind, isManyTy, isOneTy
  , mkAppTy, mkCastTy, mkCharLitTy, mkTyConApp, mkTyVarTy, piResultTy, piTyBinderType
  , repGetTyVar_maybe, replaceTermVarInType, splitAppTy_maybe, splitForAllForAllTyBinders
  , splitFunTy_maybe, splitPiTy_maybe, splitTyConApp_maybe
  , substTyWith, tyCoVarsOfType, typeKind )
import GHC.Core.Utils (exprType, findAlt)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import GHC.Types.Basic (Boxity(Boxed), IntWithInf, intGtLimit)
import GHC.Types.Id (dataConWrapUnfolding_maybe, isDataConWorkId_maybe, isDataConWrapId_maybe, isJoinId, isPrimOpId_maybe)
import GHC.Types.Literal
  ( LitFloatingType(LitDouble, LitFloat)
  , LitNumType(LitNumInt, LitNumWord, LitNumInt8, LitNumInt16, LitNumInt32, LitNumInt64,
               LitNumWord8, LitNumWord16, LitNumWord32, LitNumWord64)
  , Literal(LitChar, LitFloating, LitNumber), literalType, mkLitIntUnchecked )
import GHC.Types.Literal.Floating (litFloatingToHostDouble, litFloatingToHostFloat)
import GHC.Types.Var (Id, PiTyBinder(Named), Var, VarBndr(..), eqForAllVis, isCoVar, isId, isTyVar, varType)
import GHC.Types.Var.Env (VarEnv, delVarEnv, emptyVarEnv, extendVarEnv, extendVarEnvList, lookupVarEnv,
                          mkInScopeSet)
import GHC.Types.Var.Set (VarSet, delVarSet, disjointVarSet, emptyVarSet, elemVarSet,
                          extendVarSet, extendVarSetList, mkVarSet, unionVarSet)

-- | A bounded observation could not produce weak head form.
data EvalFailure
  = Exhausted
  | UnsupportedCore
  | MissingAlternative
  deriving (Eq, Show)

type Env = VarEnv Suspension

-- | Save the expression, the environment at its point of origin, and an
-- optional thunk key for memoized local bindings.
data Suspension = Suspension Env CoreExpr !(Maybe Int)

mkSuspension :: Env -> CoreExpr -> Suspension
mkSuspension env expr = Suspension env expr Nothing

data EvalState = EvalState !Int !Int !(IntMap Whnf) !(IntMap Type)

initEvalState :: EvalState
initEvalState = EvalState 1 1 IntMap.empty IntMap.empty

-- | Preserve a case and its environment while its scrutinee is unknown.
data CaseContinuation = CaseContinuation Env Var Type [CoreAlt]

-- | A weak head observation of a typed expression.
data Whnf
  = Lambda Var Suspension
  | PrimDataToTag PrimOp Type Type
  | Literal Literal
  | BoxedChar Char
  | BoxedPair Suspension Suspension
  | BoxedData DataCon [Type] [Suspension]
  | Neutral Neutral
  | IndexedData DataCon [Type] [Type] [Coercion] [Suspension]
  | RetainedData DataCon [Type] [Suspension]

-- | A weak head result cannot be returned as a checked source type.
data OpenReadbackFailure
  = ReadbackEvaluation EvalFailure
  | ReadbackOpaque Whnf
  | ReadbackHidden DataCon

-- | An unknown head and its suspended eliminations.
-- 'PrimBlocked' preserves the primop, type arguments, all operand arguments
-- (each either an already-evaluated neutral or a suspension), and the neutral
-- operand that blocked reduction.
data Neutral
  = Rigid Var
  | Unsolved Var
  | Applied Neutral Suspension
  | NewtypeUnwrap Neutral DataCon [Type]
  | NewtypeWrap Neutral DataCon [Type]
  | PrimBlocked PrimOp [Type] [Either Neutral Suspension] Neutral
  | CaseBlocked Neutral CaseContinuation

-- | Recover the underlying rigid variable of a neutral head or newtype cast.
neutralRigidVar :: Neutral -> Maybe Var
neutralRigidVar (Rigid v)               = Just v
neutralRigidVar (NewtypeUnwrap n _ _)   = neutralRigidVar n
neutralRigidVar (NewtypeWrap n _ _)     = neutralRigidVar n
neutralRigidVar (PrimBlocked _ _ _ n)   = neutralRigidVar n
neutralRigidVar _                       = Nothing

-- | A known elimination performed on the observation path.
-- The caller must supply typed Core. A step is not a Core coercion.
data CaseStep
  = SelectBoxedChar Char AltCon
  | SelectBoxedPair AltCon
  | SelectBoxedData DataCon AltCon
  | SelectLiteral Literal AltCon
  | SelectLambdaDefault
  | ContinueWithUnit
  deriving (Eq)

-- | Observe weak head form with a demand-driven definition provider.
-- See Note [Observing open Core].
openWhnfM :: Monad m => IntWithInf -> (Var -> m (Maybe CoreExpr)) -> VarSet -> CoreExpr
          -> m (Either EvalFailure Whnf)
openWhnfM limit obtain = openWhnfWithLocalM limit (\v _ -> obtain v) (const (pure ()))

-- | Provide demanded definitions with their first syntactic type argument.
-- Report lexical variables separately when their suspended bindings are demanded.
openWhnfWithLocalM :: Monad m => IntWithInf -> (Var -> Maybe Type -> m (Maybe CoreExpr)) -> (Var -> m ())
                  -> VarSet -> CoreExpr -> m (Either EvalFailure Whnf)
openWhnfWithLocalM limit obtain local =
  openWhnfTraceWithLocalM limit obtain local (const (pure ()))

-- | Observe an expression and report case selections and the unboxed unit
-- continuation step in the order in which the observer performs them.
openWhnfTraceM :: Monad m => IntWithInf -> (Var -> m (Maybe CoreExpr))
              -> (CaseStep -> m ()) -> VarSet -> CoreExpr -> m (Either EvalFailure Whnf)
openWhnfTraceM limit obtain = openWhnfTraceWithLocalM limit (\v _ -> obtain v) (const (pure ()))

openWhnfTraceWithLocalM :: Monad m => IntWithInf -> (Var -> Maybe Type -> m (Maybe CoreExpr)) -> (Var -> m ())
                       -> (CaseStep -> m ()) -> VarSet -> CoreExpr -> m (Either EvalFailure Whnf)
openWhnfTraceWithLocalM limit obtain local record unsolved expr =
  runExceptT $ evalStateT (evaluate False False limit obtain local record (\_ ty -> pure ty) unsolved Nothing (mkSuspension emptyVarEnv expr)) initEvalState

-- | Reflect a finite ordinary constructor value or a supplied rigid symbol.
-- The first observation and every demanded field share one reduction budget.
openReadbackM :: forall m. Monad m => Bool -> Bool -> IntWithInf -> (Var -> Maybe Type -> m (Maybe CoreExpr))
              -> (Var -> m ()) -> (Var -> Maybe Type) -> (DataCon -> m Bool)
              -> Kind -> CoreExpr
              -> m (Either OpenReadbackFailure (Type, [DataCon]))
openReadbackM local_families indexed limit obtain local origin visible expected expr =
  runExceptT $ evalStateT (readback [] expected (mkSuspension emptyVarEnv expr)) initEvalState
  where
    observe = mapStateT (withExceptT ReadbackEvaluation)
            . evaluate local_families indexed limit obtain local (const (pure ())) resolve_ty emptyVarSet Nothing

    -- Resolve lexical 'TermVarTy' occurrences in Core types during indexed or
    -- retained evaluation by reading back their bound suspensions under the
    -- shared reduction budget.
    resolve_ty :: Env -> Type -> StateT EvalState (ExceptT EvalFailure m) Type
    resolve_ty _ ty
      | not (anyFreeVarsOfType isId ty) = pure ty
    resolve_ty env ty = foldM step ty [v | v <- tyCoVarsOfTypeList ty, isId v]
      where
        step acc v = case lookupVarEnv env v of
          Nothing   -> pure acc
          Just susp@(Suspension _ _ mb_tid) -> do
            EvalState _ _ _ rb_cache <- get
            case mb_tid >>= (`IntMap.lookup` rb_cache) of
              Just v_ty -> pure (replaceTermVarInType v v_ty acc)
              Nothing -> do
                vk <- resolve_ty env (varType v)
                s0 <- get
                res <- lift (lift (runExceptT (runStateT (readback [] vk susp) s0)))
                case res of
                  Right ((v_ty, _), EvalState s1 n1 m1 r1) -> do
                    let r1' = maybe r1 (\tid -> IntMap.insert tid v_ty r1) mb_tid
                    put (EvalState s1 n1 m1 r1')
                    pure (replaceTermVarInType v v_ty acc)
                  Left (ReadbackEvaluation err) -> lift (throwE err)
                  Left _ -> pure acc

    readback used kind suspension = do
      whnf <- observe suspension
      readbackWhnf used kind whnf

    readbackWhnf used kind whnf = case whnf of
        -- See Note [Open primitive literal results].
        Literal lit
          | Just ty <- openPrimitiveLiteralType lit
          , typeKind ty `eqType` kind -> pure (ty, used)
        Neutral (Rigid v)
          | Just ty <- origin v, typeKind ty `eqType` kind -> pure (ty, used)
        Neutral app@Applied{} -> do
          (ty, used') <- readApplication used app
          if typeKind ty `eqType` kind
            then pure (ty, used')
            else lift (throwE (ReadbackOpaque whnf))
        -- See Note [Newtype wraps of neutral values].
        Neutral (NewtypeWrap inner_n con arguments)
          | mkTyConApp (dataConTyCon con) arguments `eqType` kind
          , dataConUserTyVars con == dataConUnivTyVars con
          , Just [field_kind] <- openDataConFieldTypes con arguments -> do
              in_scope <- lift (lift (visible con))
              if not in_scope then lift (throwE (ReadbackHidden con)) else do
                (field_ty, used') <- readbackWhnf (con : used) field_kind (Neutral inner_n)
                let result   = mkPromotedDataConApp con (arguments ++ [field_ty])
                    res_kind = typeKind result
                if res_kind `eqType` kind
                  then pure (result, used')
                  else let Reduction co_res norm_res = openFamilyReduction res_kind
                           Reduction co_exp norm_exp = openFamilyReduction kind
                       in if norm_res `eqType` norm_exp
                            then pure (mkCastTy result (mkTransCo co_res (mkSymCo co_exp)), used')
                            else lift (throwE (ReadbackOpaque whnf))
        BoxedChar c
          | charTy `eqType` kind -> pure (mkCharLitTy c, used)
        BoxedData con [] [Suspension _ (Lit lit) _]
          | Just value <- boxedFloatingLiteralType kind con lit -> pure (value, used)
        BoxedPair first@(Suspension _ x _) second@(Suspension _ y _)
          | Just (con, [ka, kb]) <- splitTyConApp_maybe kind, con == pairTyCon
          , exprType x `eqType` ka, exprType y `eqType` kb -> do
              (a, used') <- readback used ka first
              (b, used'') <- readback used' kb second
              pure (mkPromotedPairTy ka kb a b, used'')
        BoxedData con arguments fields
          | mkTyConApp (dataConTyCon con) arguments `eqType` kind
          , dataConUserTyVars con == dataConUnivTyVars con
          , Just field_kinds <- openDataConFieldTypes con arguments
          -> readData used kind whnf con arguments field_kinds fields
        IndexedData con arguments _ _ fields
          | Just (_, _, field_kinds) <- openIndexedDataCon con kind arguments
          -> readData used kind whnf con arguments field_kinds fields
        RetainedData con arguments field_susps
          | Just telescope <- openRetainedDataCon con kind arguments
          , length field_susps == length telescope -> do
              in_scope <- lift (lift (visible con))
              if not in_scope then lift (throwE (ReadbackHidden con)) else do
                let readField (rev_tys, pairs, u) ((mb_w, raw_k), susp) = do
                      let inst_k = instRetainedFieldType pairs raw_k
                          Reduction co norm_k = openFamilyReduction inst_k
                      (fty, u') <- readback u norm_k susp
                      let checked_fty = if isReflCo co then fty else mkCastTy fty (mkSymCo co)
                          pairs' = case mb_w of
                                     Just w  -> (w, checked_fty) : pairs
                                     Nothing -> pairs
                      pure (checked_fty : rev_tys, pairs', u')
                (rev_fields, _, used') <- foldM readField ([], [], con : used) (zip telescope field_susps)
                let result = mkPromotedDataConApp con (arguments ++ reverse rev_fields)
                if typeKind result `eqType` kind
                  then pure (result, used')
                  else lift (throwE (ReadbackOpaque whnf))
        _ -> lift (throwE (ReadbackOpaque whnf))
    readData used kind whnf con arguments field_kinds fields
      | length fields == length field_kinds = do
          in_scope <- lift (lift (visible con))
          if not in_scope then lift (throwE (ReadbackHidden con)) else do
            (rev_tys, used') <- foldM readField ([], con : used) (zip field_kinds fields)
            let result   = mkPromotedDataConApp con (arguments ++ reverse rev_tys)
                res_kind = typeKind result
            if res_kind `eqType` kind
              then pure (result, used')
              else let Reduction co_res norm_res = openFamilyReduction res_kind
                       Reduction co_exp norm_exp = openFamilyReduction kind
                   in if norm_res `eqType` norm_exp
                        then pure (mkCastTy result (mkTransCo co_res (mkSymCo co_exp)), used')
                        else lift (throwE (ReadbackOpaque whnf))
      | otherwise = lift (throwE (ReadbackOpaque whnf))
    -- See Note [Readback of a rigid callback application].
    readApplication used neutral = case neutral of
      Rigid v
        | Just f <- origin v
        , callback_origin f
        , varType v `eqType` typeKind f -> pure (f, used)
      Applied head_neutral field@(Suspension _ operand _) -> do
        (f, used') <- readApplication used head_neutral
        case splitFunTy_maybe (typeKind f) of
          Just (FTF_T_T, ma, mult, domain, _)
            | ma `eqType` unmatchableDataConTy, isManyTy mult
            , not (isTyCoArg operand), exprType operand `eqType` domain -> do
                (arg, used'') <- readback used' domain field
                pure (mkAppTy f arg, used'')
          _ -> opaque
      _ -> opaque
      where
        opaque = lift (throwE (ReadbackOpaque (Neutral neutral)))
        -- See Note [Readback of a rigid callback application].
        callback_origin f = isJust (repGetTyVar_maybe f) || is_term_var f || noFreeVarsOfType f
        is_term_var (TermVarTy _) = True
        is_term_var _             = False

    readField (rev_tys, used) (kind, field) = do
      (ty, used') <- readback used kind field
      pure (ty : rev_tys, used')

-- | Check whether open evaluation can read back a literal of this primitive kind.
-- See Note [Open primitive literal results].
isOpenPrimitiveResultKind :: Kind -> Bool
isOpenPrimitiveResultKind kind =
  any (eqType kind)
    [ intPrimTy, wordPrimTy, charPrimTy, floatPrimTy, doublePrimTy
    , int8PrimTy, int16PrimTy, int32PrimTy, int64PrimTy
    , word8PrimTy, word16PrimTy, word32PrimTy, word64PrimTy ]

-- | Convert an observed primitive literal to the type of the corresponding source literal.
-- See Note [Open primitive literal results].
openPrimitiveLiteralType :: Literal -> Maybe Type
openPrimitiveLiteralType (LitNumber LitNumInt n) = Just (LitTy (IntPrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumWord n) = Just (LitTy (WordPrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumInt8 n) = Just (LitTy (Int8PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumInt16 n) = Just (LitTy (Int16PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumInt32 n) = Just (LitTy (Int32PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumInt64 n) = Just (LitTy (Int64PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumWord8 n) = Just (LitTy (Word8PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumWord16 n) = Just (LitTy (Word16PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumWord32 n) = Just (LitTy (Word32PrimTyLit n))
openPrimitiveLiteralType (LitNumber LitNumWord64 n) = Just (LitTy (Word64PrimTyLit n))
openPrimitiveLiteralType (LitChar c) = Just (mkCharPrimLitTy c)
openPrimitiveLiteralType (LitFloating LitFloat f) =
  Just (LitTy (FloatPrimTyLit (castFloatToWord32 (litFloatingToHostFloat f))))
openPrimitiveLiteralType (LitFloating LitDouble d) =
  Just (LitTy (DoublePrimTyLit (castDoubleToWord64 (litFloatingToHostDouble d))))
openPrimitiveLiteralType _ = Nothing

-- | Convert a boxed floating-point literal to its source literal type.
-- See Note [Open primitive literal results].
boxedFloatingLiteralType :: Type -> DataCon -> Literal -> Maybe Type
boxedFloatingLiteralType kind con lit = do
  prim_ty <- boxedFloatingFieldType con
  guard (mkTyConApp (dataConTyCon con) [] `eqType` kind)
  value <- openPrimitiveLiteralType lit
  guard (typeKind value `eqType` prim_ty)
  pure (mkPromotedDataConApp con [value])

-- | Give the primitive field type of a boxed floating-point literal.
-- See Note [Open primitive literal results].
boxedFloatingFieldType :: DataCon -> Maybe Type
boxedFloatingFieldType con
  | con == floatDataCon  = Just floatPrimTy
  | con == doubleDataCon = Just doublePrimTy
  | otherwise            = Nothing

{- Note [Open primitive literal results]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC.Tc.Gen.OpenTypeEval accepts the primitive result kinds for which
'openPrimitiveLiteralType' has a source representation. Require the
observed type literal to have the expected kind. A boxed result has a
different representation. Integer literals already have the target
machine width. Store floating-point literals by their bits to preserve
the sign of zero, as for explicit source literals.

A boxed Float or Double has a strict primitive field. Observe the field
before returning BoxedData so that an unknown payload blocks the entire
observation. Read back the known value as the corresponding boxed source
literal. This uses the wired-in constructor and needs no source import of
that constructor, just like a boxed source literal.

GHC.Tc.Gen.SourceTable uses the same conversion when a copied-argument
pair contains a boxed floating-point literal in its other field.
-}

{- Note [Readback of a rigid callback application]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a source signature quantifies (f :: a %U -> b), the open evaluator
uses a fresh term Id to stand for f. The origin map relates that Id to
the original type variable. If a compiled worker returns Just (f x),
the application has a rigid head. Recover that variable and check each
argument at the domain of its arrow. The result is the ordinary type
application f x. Its head stays unmatchable. This also handles a curried
callback or an argument that is itself a neutral application.

A closed operand of a function kind, such as T:finSucc, has that type as its
origin, so f x reads back as T:finSucc x. Readback accepts such an origin only
when it has no free type or term variables. So the operand cannot capture a
binder of the callee, and the result mentions only the operand and the
read-back arguments. Each step also checks an unmatchable, unrestricted arrow
in the kind of the head, and the argument at its domain. So T:finSucc x is a
well-kinded application, and the solver can reduce it.

Reading a constructor field to build a source type uses the same
reduction budget and constructor visibility checks as the rest of the
observation. It adds no evaluation to the runtime program. A term binder
has no type-variable origin. In particular, this path cannot construct
a TermAppTy for a lazy runtime call. A case blocked on the result of f
cannot choose a branch.
-}

-- | Normalize closed type families inside function, constructor, and type
-- applications up to a fixed step bound.
-- See Note [Local open family conversion].
openFamilyReduction :: Type -> Reduction
openFamilyReduction = go (32 :: Int)
  where
    go 0 ty = mkReflRedn Nominal ty
    go n ty
      | Just (flag, ma, mult, arg, res) <- splitFunTy_maybe ty =
          mkFunRedn Nominal flag (mkReflRedn Nominal ma) (mkReflRedn Nominal mult)
            (go n arg) (go n res)
      | Just (tc, args) <- splitTyConApp_maybe ty
      , Just _ <- closedFamilyTyConCoAxiom_maybe tc =
          let arg_redns = unzipRedns (map (go (n - 1)) args)
              Reductions arg_cos norm_args = arg_redns
              app_redn = mkTyConAppRedn Nominal tc arg_redns
          in case reduceTyFamApp_maybe emptyFamInstEnvs Nominal tc norm_args of
               Just step_redn ->
                 let combined = mkTransRedn (reductionCoercion app_redn) step_redn
                 in mkTransRedn (reductionCoercion combined) (go (n - 1) (reductionReducedType combined))
               Nothing ->
                 if all isReflCo arg_cos then mkReflRedn Nominal ty else app_redn
      | Just (tc, args) <- splitTyConApp_maybe ty
      , not (null args) =
          let arg_redns = unzipRedns (map (go (n - 1)) args)
              Reductions arg_cos _ = arg_redns
          in if all isReflCo arg_cos
             then mkReflRedn Nominal ty
             else mkTyConAppRedn Nominal tc arg_redns
      | Just (f, a) <- splitAppTy_maybe ty =
          let rf = go (n - 1) f
              ra = go (n - 1) a
          in if isReflRedn rf && isReflRedn ra
             then mkReflRedn Nominal ty
             else mkAppRedn rf ra
      | otherwise = mkReflRedn Nominal ty

{- Note [Local open family conversion]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A checked local definition can have an input or result type such as
Ready a, where the closed family Ready reduces directly to a. The
typechecker retains a real coercion when it adapts that function to
symbolic operands. The worker may also cast its argument before returning
it. A local observation may follow a cast only if independently
normalizing the two endpoints gives the same nominal type. Do not use
open instances or assume that representationally equal types have the
same promoted constructor. Other observations leave casts unsupported.
-}

evaluate :: Monad m => Bool -> Bool -> IntWithInf -> (Var -> Maybe Type -> m (Maybe CoreExpr)) -> (Var -> m ())
         -> (CaseStep -> m ()) -> (Env -> Type -> StateT EvalState (ExceptT EvalFailure m) Type)
         -> VarSet -> Maybe Type -> Suspension
         -> StateT EvalState (ExceptT EvalFailure m) Whnf
evaluate local_families indexed limit obtain local record resolve_ty unsolved first_type (Suspension env expr mb_tid) = do
  EvalState steps next_tid memo rb_cache <- get
  case mb_tid of
    Just tid | isNothing first_type, Just cached <- IntMap.lookup tid memo -> pure cached
    _ -> do
      if intGtLimit steps limit
        then lift (throwE Exhausted)
        else put (EvalState (steps + 1) next_tid memo rb_cache)
      whnf <- eval_step
      case mb_tid of
        Just tid | isNothing first_type -> do
          EvalState s' n' m' r' <- get
          put (EvalState s' n' (IntMap.insert tid whnf m') r')
        _ -> pure ()
      pure whnf
  where
    eval_step = case expr of
      _ | App (App (Var prim_fn) (Type lev)) (Type scrut_ty) <- expr
        , Just op <- isPrimOpId_maybe prim_fn
        , op == DataToTagSmallOp || op == DataToTagLargeOp
        , isLiftedTypeKind (typeKind scrut_ty) ->
            pure (PrimDataToTag op lev scrut_ty)
      _ | Just (con, arguments, fields, missing) <- constructorApplication expr
        , missing > 0 || con /= pairCon ->
            if missing > 0
            then recur (mkSuspension env (etaExpand missing expr))
            else pure (BoxedData con arguments (map (mkSuspension env) fields))
      _ | indexed
        , (Var worker, args) <- collectArgs expr
        , Just con <- isDataConWorkId_maybe worker
        , isIndexedOrRetainedCandidate con -> do
            mb_idx <- indexedConstructorApplicationM (resolve_ty env) con args
            case mb_idx of
              Just (arguments, locals, proofs, fields) ->
                pure (IndexedData con arguments locals proofs (map (mkSuspension env) fields))
              Nothing -> case retainedConstructorApplication con args of
                Just (arguments, fields) ->
                  pure (RetainedData con arguments (map (mkSuspension env) fields))
                Nothing -> eval_rest
      _ -> eval_rest

    isIndexedOrRetainedCandidate con =
      let (_, exs, specs, _, _, _) = dataConFullSig con
      in isJust (promotedRetainedFields con)
         || not (null exs && null specs)
         || dataConUserTyVars con /= dataConUnivTyVars con

    eval_rest = case expr of
      Var v
        | Just binding <- lookupVarEnv env v -> do
            lift (lift (local v))
            recur binding
        | indexed || maybe False (isNewTyCon . dataConTyCon) (isDataConWrapId_maybe v)
        , Just wrapper <- dataConWrapUnfolding_maybe v
        , sameWrapperType (exprType wrapper) (varType v) ->
            recur (mkSuspension emptyVarEnv wrapper)
        | Just con <- isDataConWorkId_maybe v
        , isVanillaDataCon con
        , isBoxedDataTyCon (dataConTyCon con)
        , let utvs = dataConUnivTyVars con
        , not (null utvs) ->
            recur (mkSuspension emptyVarEnv (foldr Lam (mkApps (Var v) (map (Type . mkTyVarTy) utvs)) utvs))
        | otherwise -> do
            definition <- lift (lift (obtain v first_type))
            case definition of
              Just rhs@(Var target)
                | varType target `eqTypeIgnoringMultiplicity` varType v ->
                    recurHead first_type (mkSuspension emptyVarEnv rhs)
              Just rhs -> recur (mkSuspension emptyVarEnv rhs)
              Nothing
                | v `elemVarSet` unsolved -> pure (Neutral (Unsolved v))
                | otherwise -> pure (Neutral (Rigid v))
      Cast body co
        | TransCo c1 c2 <- co ->
            recurHead first_type (mkSuspension env (Cast (Cast body c1) c2))
        | Just (con, tys, field_ty) <- matchNewtypeWrapCo co
        , exprType body `eqType` field_ty -> do
            whnf <- recur (mkSuspension env body)
            case whnf of
              Neutral (NewtypeUnwrap inner_n con' tys')
                | con' == con, eqTypes tys' tys ->
                    pure (Neutral inner_n)
              -- See Note [Newtype wraps of neutral values].
              Neutral inner_n ->
                pure (Neutral (NewtypeWrap inner_n con tys))
              _ -> do
                EvalState s n m r <- get
                put (EvalState s (n + 1) (IntMap.insert n whnf m) r)
                pure (BoxedData con tys [Suspension env body (Just n)])
        | Just (con, tys, field_ty) <- matchNewtypeUnwrapCo co
        , exprType body `eqType` mkTyConApp (dataConTyCon con) tys
        , coercionRKind co `eqType` field_ty -> do
            whnf <- recur (mkSuspension env body)
            case whnf of
              BoxedData con' tys' [field_susp]
                | con' == con, eqTypes tys' tys ->
                    recurHead first_type field_susp
              Neutral (NewtypeWrap inner_n con' tys')
                | con' == con, eqTypes tys' tys ->
                    pure (Neutral inner_n)
              Neutral inner_n ->
                pure (Neutral (NewtypeUnwrap inner_n con tys))
              _ -> lift (throwE UnsupportedCore)
        | indexed
        , coercionLKind co `eqType` coercionRKind co || checkedMultiplicityCast co ->
            recurHead first_type (mkSuspension env body)
        | local_families || indexed
        , let lhs = openFamilyReduction (coercionLKind co)
              rhs = openFamilyReduction (coercionRKind co)
        , not (isReflRedn lhs && isReflRedn rhs)
        , reductionReducedType lhs `eqType` reductionReducedType rhs ->
            recurHead first_type (mkSuspension env body)
        | indexed
        , anyFreeVarsOfType isId (coercionLKind co) || anyFreeVarsOfType isId (coercionRKind co) -> do
            lhs_ty <- resolve_ty env (coercionLKind co)
            rhs_ty <- resolve_ty env (coercionRKind co)
            let lhs = openFamilyReduction lhs_ty
                rhs = openFamilyReduction rhs_ty
            if reductionReducedType lhs `eqType` reductionReducedType rhs
              then recurHead first_type (mkSuspension env body)
              else lift (throwE UnsupportedCore)
      Tick _ body -> recurHead first_type (mkSuspension env body)
      Lit lit -> pure (Literal lit)
      Lam binder body -> pure (Lambda binder (mkSuspension env body))
      App (Var worker) arg
        | worker == dataConWorkId charDataCon -> do
            payload <- recur (mkSuspension env arg)
            case payload of
              Literal (LitChar c) -> pure (BoxedChar c)
              _ -> lift (throwE UnsupportedCore)
        | Just con <- isDataConWorkId_maybe worker
        , Just prim_ty <- boxedFloatingFieldType con
        , exprType arg `eqType` prim_ty -> do
            payload <- recur (mkSuspension env arg)
            case payload of
              Literal lit | literalType lit `eqType` prim_ty ->
                pure (BoxedData con [] [mkSuspension emptyVarEnv (Lit lit)])
              _ -> lift (throwE UnsupportedCore)
      App (App (Var prim_fn) (Type res_ty)) arg
        | Just TagToEnumOp <- isPrimOpId_maybe prim_fn
        , Just (tc, tc_args) <- splitTyConApp_maybe res_ty
        , isBoxedDataTyCon tc -> do
            tag_whnf <- recur (mkSuspension env arg)
            case tag_whnf of
              Neutral n -> pure (Neutral (PrimBlocked TagToEnumOp [res_ty] [Left n] n))
              Literal (LitNumber LitNumInt tag) ->
                case [dc | dc <- tyConDataCons tc
                         , null (dataConRepArgTys dc)
                         , toInteger (dataConTagZ dc) == tag] of
                  [dc] -> pure (BoxedData dc tc_args [])
                  _    -> lift (throwE UnsupportedCore)
              _ -> lift (throwE UnsupportedCore)
      App (App (App (Var prim_fn) (Type lev)) (Type scrut_ty)) arg
        | Just op <- isPrimOpId_maybe prim_fn
        , op == DataToTagSmallOp || op == DataToTagLargeOp -> do
            val_whnf <- recur (mkSuspension env arg)
            case val_whnf of
              Neutral n -> pure (Neutral (PrimBlocked op [lev, scrut_ty] [Left n] n))
              BoxedData dc _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
              IndexedData dc _ _ _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
              RetainedData dc _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
              BoxedPair _ _ -> pure (Literal (mkLitIntUnchecked 0))
              _ -> lift (throwE UnsupportedCore)
      App (App (Var prim_fn) lhs_arg) rhs_arg
        | Just op <- isPrimOpId_maybe prim_fn
        , Just cmp <- intCmpPrimOp op -> do
            lhs_whnf <- recur (mkSuspension env lhs_arg)
            case lhs_whnf of
              Neutral n ->
                pure (Neutral (PrimBlocked op [] [Left n, Right (mkSuspension env rhs_arg)] n))
              Literal (LitNumber LitNumInt i) -> do
                rhs_whnf <- recur (mkSuspension env rhs_arg)
                case rhs_whnf of
                  Neutral n ->
                    pure (Neutral (PrimBlocked op [] [Right (mkSuspension emptyVarEnv (Lit (mkLitIntUnchecked i))), Left n] n))
                  Literal (LitNumber LitNumInt j) ->
                    pure (Literal (mkLitIntUnchecked (if cmp i j then 1 else 0)))
                  _ -> lift (throwE UnsupportedCore)
              _ -> lift (throwE UnsupportedCore)
      App (App (App (App (Var worker) (Type a)) (Type b)) x) y
        | worker == pairWorker
        , not (isTyCoArg x), not (isTyCoArg y)
        , isLiftedTypeKind (typeKind a), isLiftedTypeKind (typeKind b)
        , exprType x `eqType` a, exprType y `eqType` b ->
            pure (BoxedPair (mkSuspension env x) (mkSuspension env y))
      -- See Note [Fast path for literal build lists in open evaluation].
      App fun@(App (Var build_id) (Type elem_ty)) arg@(Lam b_tv (Lam c_id (Lam n_id body)))
        | build_id `hasKey` buildIdKey
        , isNothing (lookupVarEnv env build_id)
        , isTyVar b_tv
        , isId c_id, not (isCoVar c_id)
        , isId n_id, not (isCoVar n_id)
        , c_id /= n_id
        , not (indexed && anyFreeVarsOfType isId elem_ty)
        , isLiftedTypeKind (typeKind elem_ty)
        , Just elems <- matchBuildList elem_ty b_tv c_id n_id body -> do
            definition <- lift (lift (obtain build_id (Just elem_ty)))
            case definition of
              Just rhs | isStandardBuildRhs rhs ->
                case elems of
                  [] -> pure (BoxedData nilDataCon [elem_ty] [])
                  e1 : es ->
                    let tail_expr = foldr
                          (\e acc -> mkApps (Var (dataConWorkId consDataCon)) [Type elem_ty, e, acc])
                          (App (Var (dataConWorkId nilDataCon)) (Type elem_ty))
                          es
                    in pure (BoxedData consDataCon [elem_ty]
                                       [mkSuspension env e1, mkSuspension env tail_expr])
              _ -> eval_app fun arg
      App fun arg -> eval_app fun arg
      Let (NonRec binder rhs) body
        | liftedOrJoinBinder binder -> do
            EvalState s n m r <- get
            put (EvalState s (n + 1) m r)
            recur (mkSuspension (extendVarEnv env binder (Suspension env rhs (Just n))) body)
        | indexed, isCoVar binder, Coercion co <- rhs -> do
            let b_ty = varType binder
                c_ty = coercionType co
            ok <- if b_ty `eqType` c_ty
                  then pure True
                  else do
                    b_ty' <- resolve_ty env b_ty
                    c_ty' <- resolve_ty env c_ty
                    pure (b_ty' `eqType` c_ty'
                          || reductionReducedType (openFamilyReduction b_ty')
                               `eqType` reductionReducedType (openFamilyReduction c_ty'))
            if ok
              then let inScope = mkInScopeSet (exprFreeVars body `unionVarSet` exprFreeVars rhs)
                       subst = extendCvSubst (mkEmptySubst inScope) binder co
                   in recur (mkSuspension env (substExpr subst body))
              else lift (throwE UnsupportedCore)
      Let (Rec bindings) body
        | all (liftedOrJoinBinder . fst) bindings ->
            let recEnv = extendVarEnvList env [(binder, mkSuspension recEnv rhs) | (binder, rhs) <- bindings]
            in recur (mkSuspension recEnv body)
      Case scrutinee binder resultType alts -> do
        let suspended = mkSuspension env scrutinee
        headValue <- recur suspended
        case headValue of
          Neutral neutral ->
            pure (Neutral (CaseBlocked neutral (CaseContinuation env binder resultType alts)))
          BoxedChar c
            | Just (Alt (DataAlt con) [field] body) <- findAlt (DataAlt charDataCon) alts
            , con == charDataCon -> do
                lift (lift (record (SelectBoxedChar c (DataAlt con))))
                let payload = mkSuspension emptyVarEnv (Lit (LitChar c))
                    bodyEnv = extendVarEnvList env [(binder, suspended), (field, payload)]
                recur (mkSuspension bodyEnv body)
            | Just (Alt DEFAULT [] body) <- findAlt (DataAlt charDataCon) alts -> do
                lift (lift (record (SelectBoxedChar c DEFAULT)))
                recur (mkSuspension (extendVarEnv env binder suspended) body)
            | otherwise -> lift (throwE MissingAlternative)
          BoxedPair first second ->
            selectData SelectBoxedPair pairCon [first, second] binder suspended alts
          BoxedData con _ fields ->
            selectData (SelectBoxedData con) con fields binder suspended alts
          IndexedData con _ local_tys proofs fields
            | Just (Alt key binders body) <- findAlt (DataAlt con) alts ->
                case key of
                  DEFAULT | null binders ->
                    recur (mkSuspension (extendVarEnv env binder suspended) body)
                  DataAlt chosen | chosen == con -> do
                    mb_bound <- indexedAltBindingsM resolve_ty env body binders local_tys proofs fields
                    case mb_bound of
                      Just (subst, bindings) ->
                        recur (mkSuspension (extendVarEnvList env ((binder, suspended) : bindings))
                                            (substExpr subst body))
                      Nothing -> lift (throwE UnsupportedCore)
                  _ -> lift (throwE UnsupportedCore)
          RetainedData con arguments fields
            | Just (Alt key binders body) <- findAlt (DataAlt con) alts ->
                case key of
                  DEFAULT | null binders ->
                    recur (mkSuspension (extendVarEnv env binder suspended) body)
                  DataAlt chosen
                    | chosen == con
                    , Just bindings <- retainedAltBindings con arguments binders fields -> do
                        bindings' <- memoizeRetainedBindings bindings
                        recur (mkSuspension (extendVarEnvList env ((binder, suspended) : bindings')) body)
                  _ -> lift (throwE UnsupportedCore)
          Literal lit
            | Just (Alt key [] body) <- findAlt (LitAlt lit) alts -> do
                lift (lift (record (SelectLiteral lit key)))
                let bodyEnv = extendVarEnv env binder (mkSuspension emptyVarEnv (Lit lit))
                recur (mkSuspension bodyEnv body)
            | otherwise -> lift (throwE MissingAlternative)
          Lambda{}
            | Just (Alt DEFAULT [] body) <- findAlt DEFAULT alts -> do
                lift (lift (record SelectLambdaDefault))
                recur (mkSuspension (extendVarEnv env binder suspended) body)
          _ -> lift (throwE UnsupportedCore)
      _ -> lift (throwE UnsupportedCore)

    eval_app fun arg = do
      let head_type = case arg of
            Type ty -> Just ty
            _ -> Nothing
      headValue <- recurHead head_type (mkSuspension env fun)
      case headValue of
        Lambda binder (Suspension closure body _)
          | Type argTy <- arg, isTyVar binder -> do
              argTy' <- if indexed then resolve_ty env argTy else pure argTy
              let inScope = mkInScopeSet (exprFreeVars body `unionVarSet` tyCoVarsOfType argTy')
                  subst = extendTvSubst (mkEmptySubst inScope) binder argTy'
              recur (mkSuspension closure (substExpr subst body))
          | liftedOrJoinBinder binder ->
              recur (mkSuspension (extendVarEnv closure binder (mkSuspension env arg)) body)
          | isId binder
          , varType binder `eqType` unboxedUnitTy
          , Var worker <- arg
          , worker == dataConWorkId unboxedUnitDataCon
          , not (binder `elemVarSet` exprFreeVars body) -> do
              -- See Note [Observing open Core].
              lift (lift (record ContinueWithUnit))
              recur (mkSuspension closure body)
        PrimDataToTag op lev scrut_ty
          | not (isTyCoArg arg) -> do
              val_whnf <- recur (mkSuspension env arg)
              case val_whnf of
                Neutral n -> pure (Neutral (PrimBlocked op [lev, scrut_ty] [Left n] n))
                BoxedData dc _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
                IndexedData dc _ _ _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
                RetainedData dc _ _ -> pure (Literal (mkLitIntUnchecked (toInteger (dataConTagZ dc))))
                BoxedPair _ _ -> pure (Literal (mkLitIntUnchecked 0))
                _ -> lift (throwE UnsupportedCore)
        Neutral neutral -> pure (Neutral (Applied neutral (mkSuspension env arg)))
        _ -> lift (throwE UnsupportedCore)

    recurHead = evaluate local_families indexed limit obtain local record resolve_ty unsolved
    recur = recurHead Nothing
    pairCon = tupleDataCon Boxed 2
    pairWorker = dataConWorkId pairCon
    memoizeRetainedBindings [] = pure []
    memoizeRetainedBindings ((v, Suspension e ex Nothing) : rest) = do
      EvalState s n m r <- get
      put (EvalState s (n + 1) m r)
      ((v, Suspension e ex (Just n)) :) <$> memoizeRetainedBindings rest
    memoizeRetainedBindings (b : rest) = (b :) <$> memoizeRetainedBindings rest
    selectData step con fields binder suspended alts
      | Just (Alt key binders body) <- findAlt (DataAlt con) alts =
          case altBindings key con binders fields of
            Just (bindings, has_dep_co) -> do
              lift (lift (record (step key)))
              bindings' <- if has_dep_co then memoizeRetainedBindings bindings else pure bindings
              recur (mkSuspension (extendVarEnvList env ((binder, suspended) : bindings')) body)
            -- See Note [Observing indexed constructor cases].
            Nothing -> lift (throwE UnsupportedCore)
      | otherwise = lift (throwE MissingAlternative)

    altBindings (DataAlt chosen) con binders fields
      | chosen == con
      , let (val_binders, extra_binders) = break isCoVar binders
      , null extra_binders || (indexed && all isCoVar extra_binders)
      , length val_binders == length fields
      , and (zipWith matches val_binders fields)
      = Just (zip val_binders fields, not (null extra_binders))
    altBindings DEFAULT _ [] _ = Just ([], False)
    altBindings _ _ _ _ = Nothing

    matches field (Suspension _ body _) =
      liftedBinder field && varType field `eqType` exprType body

    intCmpPrimOp :: PrimOp -> Maybe (Integer -> Integer -> Bool)
    intCmpPrimOp IntEqOp = Just (==)
    intCmpPrimOp IntNeOp = Just (/=)
    intCmpPrimOp IntLtOp = Just (<)
    intCmpPrimOp IntLeOp = Just (<=)
    intCmpPrimOp IntGtOp = Just (>)
    intCmpPrimOp IntGeOp = Just (>=)
    intCmpPrimOp _       = Nothing

{- Note [Fast path for literal build lists in open evaluation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With -fenable-rewrite-rules (enabled at -O1 and -O2), 'dsExplicitList'
desugars each non-empty list literal of length at most 32 into:

  GHC.Internal.Base.build @a (\ @b (c :: a -> b -> b) (n :: b) ->
    c e1 (c e2 (... n)))

'tcg_local_open_defs' stores unsimplified Core before the Simplifier inlines
'build'. Evaluating that church-encoded spine directly in 'evaluate' unfolds
'build', beta-reduces each lambda, and eta-expands '(:)' at every element,
which consumes roughly 30 steps per small list literal and can trip the
default -freduction-depth budget on top-level CAFs with nested list literals.

Recognize this exact 'build' list shape directly in 'evaluate' and reduce it
to 'BoxedData (:)' (or '[]') in one step. Before taking the fast path, call
'obtain build_id (Just elem_ty)' and verify that the returned definition is
the standard 'build' unfolding ('\ @a g -> g @[a] ((:) @a) ([] @a)'). Calling
'obtain' records 'build' in 'OpenTypeEval''s dependency set so any in-scope
rewrite rule targeting 'build' still rejects the reduction soundly. When
'indexed' is True and 'elem_ty' mentions a runtime 'TermVarTy', skip the fast
path so 'eval_app' resolves 'elem_ty' via 'resolve_ty' before instantiating
'build'.
-}

-- | Match a pure @c e1 (c e2 ... n)@ list spine produced by 'dsExplicitList',
-- ensuring that none of @b_tv@, @c_id@, or @n_id@ occur free in any element.
-- See Note [Fast path for literal build lists in open evaluation].
matchBuildList :: Type -> Var -> Id -> Id -> CoreExpr -> Maybe [CoreExpr]
matchBuildList elem_ty b_tv c_id n_id = go
  where
    bound = mkVarSet [b_tv, c_id, n_id]
    go (Var v) | v == n_id = Just []
    go (App (App (Var c) elem_expr) rest)
      | c == c_id
      , not (isTyCoArg elem_expr)
      , exprType elem_expr `eqType` elem_ty
      , disjointVarSet (exprFreeVars elem_expr) bound
      = (elem_expr :) <$> go rest
    go _ = Nothing

-- | Verify that the definition provided for 'build' is the standard
-- @\ @a g -> g @[a] ((:) @a) ([] @a)@ unfolding.
-- See Note [Fast path for literal build lists in open evaluation].
isStandardBuildRhs :: CoreExpr -> Bool
isStandardBuildRhs (Lam a_tv (Lam g_id body))
  | isTyVar a_tv, isId g_id
  , App (App (App (Var g) (Type list_ty)) (App (Var cons_id) (Type a1))) (App (Var nil_id) (Type a2)) <- body
  , g == g_id
  , Just (tc, [a0]) <- splitTyConApp_maybe list_ty
  , tc == listTyCon
  , a0 `eqType` mkTyVarTy a_tv
  , a1 `eqType` mkTyVarTy a_tv
  , a2 `eqType` mkTyVarTy a_tv
  , isDataConWorkId_maybe cons_id == Just consDataCon
  , isDataConWorkId_maybe nil_id == Just nilDataCon
  = True
isStandardBuildRhs _ = False

-- | Check a compiler-generated weakening of an otherwise unchanged arrow.
-- See Note [Observing indexed constructor cases].
checkedMultiplicityCast :: Coercion -> Bool
checkedMultiplicityCast (SubCo co) = checkedMultiplicityCast co
checkedMultiplicityCast ForAllCo{ fco_tcv = tv, fco_visL = left, fco_visR = right
                                  , fco_ma = ma, fco_kind = MRefl, fco_body = body }
  = isTyVar tv && eqForAllVis left right && isReflCo ma && checkedMultiplicityCast body
checkedMultiplicityCast (UnivCo SubMultProv _ lhs rhs NoUnivCoDeps)
  | Just (FTF_T_T, ma, mult, arg, res) <- splitFunTy_maybe lhs
  , Just (FTF_T_T, ma', mult', arg', res') <- splitFunTy_maybe rhs
  = isOneTy mult && isManyTy mult' &&
    ma `eqType` ma' && arg `eqType` arg' && res `eqType` res'
checkedMultiplicityCast _ = False

-- | Instantiate only the checked existential and proof arguments of a selected branch.
-- See Note [Observing indexed constructor cases].
indexedAltBindingsM
  :: Monad m
  => (Env -> Type -> StateT EvalState (ExceptT EvalFailure m) Type)
  -> Env -> CoreExpr -> [Var] -> [Type] -> [Coercion] -> [Suspension]
  -> StateT EvalState (ExceptT EvalFailure m) (Maybe (Subst, [(Var, Suspension)]))
indexedAltBindingsM resolve_ty env body binders local_tys proofs fields = do
    let (tvs, after_types) = splitAt (length local_tys) binders
        (cvs, ids) = splitAt (length proofs) after_types
        free = foldl' unionVarSet (exprFreeVars body)
                 (map (exprFreeVars . Type) local_tys ++ map (exprFreeVars . Coercion) proofs)
        bind = mkEmptySubst (mkInScopeSet free)
        types = foldl' (\s (v, t) -> extendTvSubst s v t) bind (zip tvs local_tys)
        subst = foldl' (\s (v, c) -> extendCvSubst s v c) types (zip cvs proofs)
    if length tvs == length local_tys && all isTyVar tvs
       && length cvs == length proofs && all isCoVar cvs
       && length ids == length fields && all liftedBinder ids
      then do
        tv_kinds  <- traverse (resolve_ty env . substTy types . varType) tvs
        cv_types  <- traverse (resolve_ty env . substTy types . varType) cvs
        id_types  <- traverse (resolve_ty env . substTy subst . varType) ids
        fld_types <- traverse (\(Suspension fenv e _) -> resolve_ty fenv (exprType e)) fields
        if and (zipWith (\k ty -> k `eqType` typeKind ty) tv_kinds local_tys)
           && and (zipWith (\cty co -> cty `eqType` coercionType co) cv_types proofs)
           && and (zipWith sameNorm id_types fld_types)
          then pure (Just (subst, zip ids fields))
          else pure Nothing
      else pure Nothing
  where
    sameNorm k1 k2 =
      k1 `eqType` k2
      || reductionReducedType (openFamilyReduction k1)
           `eqType` reductionReducedType (openFamilyReduction k2)

-- | Bind the witness and payload fields of a selected retained constructor branch.
retainedAltBindings :: DataCon -> [Type] -> [Var] -> [Suspension]
                    -> Maybe [(Var, Suspension)]
retainedAltBindings con arguments bndrs fields = do
    telescope <- promotedRetainedFields con
    let univs = dataConUnivTyVars con
    guard (length univs == length arguments)
    guard (length bndrs == length telescope && length fields == length telescope)
    guard (all liftedBinder bndrs)
    let instantiate = substTyWith univs arguments
        check_bndrs _ [] [] = True
        check_bndrs pairs ((mb_w, ty) : rest_t) (bndr : rest_b) =
          let expected = instRetainedFieldType pairs (instantiate ty)
              pairs' = case mb_w of
                         Just w  -> (w, TermVarTy bndr) : pairs
                         Nothing -> pairs
          in varType bndr `eqType` expected && check_bndrs pairs' rest_t rest_b
        check_bndrs _ _ _ = False
    guard (check_bndrs [] telescope bndrs)
    pure (zip bndrs fields)

-- | Read a fully applied ordinary constructor worker and its suspended fields.
-- Newtypes are handled only by coercion casts; see Note [Newtype wraps of neutral values].
constructorApplication :: CoreExpr -> Maybe (DataCon, [Type], [CoreExpr], Int)
constructorApplication expr
  | (Var worker, args) <- collectArgs expr
  , Just con <- isDataConWorkId_maybe worker
  , not (isNewTyCon (dataConTyCon con))
  , let (types, fields) = span isTyCoArg args
  , Just parameters <- traverse typeArgument types
  , Just expected <- checkedConFieldTypes (isClassTyCon (dataConTyCon con)) con parameters
  , let missing = length expected - length fields
  , missing >= 0
  , all (not . isTyCoArg) fields
  , and (zipWith eqType expected (map exprType fields))
  = Just (con, parameters, fields, missing)
  | otherwise = Nothing
  where
    typeArgument (Type ty) = Just ty
    typeArgument _ = Nothing

-- | Recover a saturated retained-field constructor worker and its suspended fields.
retainedConstructorApplication :: DataCon -> [CoreExpr] -> Maybe ([Type], [CoreExpr])
retainedConstructorApplication con args = do
    telescope <- promotedRetainedFields con
    let (type_args, fields) = span isTypeArg args
        univs = dataConUnivTyVars con
    tys <- traverse (\case Type ty -> Just ty; _ -> Nothing) type_args
    guard (length tys == length univs)
    guard (all (not . isTyCoArg) fields)
    guard (length fields == length telescope)
    let instantiate = substTyWith univs tys
    guard (and (zipWith (\v ty -> instantiate (varType v) `eqType` typeKind ty) univs tys))
    let check_witness (Just w, _) f_expr =
          let expected_w = instantiate (varType w)
              actual_w   = exprType f_expr
          in actual_w `eqType` expected_w
             || reductionReducedType (openFamilyReduction actual_w)
                  `eqType` reductionReducedType (openFamilyReduction expected_w)
        check_witness (Nothing, _) _ = True
    guard (and (zipWith check_witness telescope fields))
    pure (tys, fields)
  where
    isTypeArg Type{} = True
    isTypeArg _ = False

-- | Recover a saturated indexed worker and retain its checked equality proofs.
indexedConstructorApplicationM
  :: Monad m
  => (Type -> StateT EvalState (ExceptT EvalFailure m) Type)
  -> DataCon -> [CoreExpr]
  -> StateT EvalState (ExceptT EvalFailure m) (Maybe ([Type], [Type], [Coercion], [CoreExpr]))
indexedConstructorApplicationM resolve con args = do
    let (type_args, rest) = span isTypeArg args
        (proof_args, fields) = span isTyCoArg rest
        variables = dataConUnivTyVars con ++ dataConExTyCoVars con
    case ( traverse (\case Type ty -> Just ty; _ -> Nothing) type_args
         , traverse (\case Coercion co -> Just co; _ -> Nothing) proof_args ) of
      (Just raw_tys, Just proofs)
        | length raw_tys == length variables
        , all (not . isTyCoArg) fields -> do
            tys <- traverse resolve raw_tys
            let (universals, local_tys) = splitAt (length (dataConUnivTyVars con)) tys
                kind = mkTyConApp (dataConTyCon con) universals
            case traverse (`lookup` zip variables tys) (dataConUserTyVars con) of
              Nothing -> pure Nothing
              Just source_args ->
                case openIndexedDataCon con kind source_args of
                  Nothing -> pure Nothing
                  Just (checked, evidence, field_kinds)
                    | and (zipWith eqType checked tys)
                    , length evidence == length proofs
                    , length field_kinds == length fields -> do
                        proof_tys <- traverse (resolve . coercionType) proofs
                        field_tys <- traverse (resolve . exprType) fields
                        if and (zipWith eqType (map coercionType evidence) proof_tys)
                           && and (zipWith sameNorm field_kinds field_tys)
                          then pure (Just (source_args, local_tys, evidence, fields))
                          else pure Nothing
                  _ -> pure Nothing
      _ -> pure Nothing
  where
    isTypeArg Type{} = True
    isTypeArg _ = False
    sameNorm k1 k2 =
      k1 `eqType` k2
      || reductionReducedType (openFamilyReduction k1)
           `eqType` reductionReducedType (openFamilyReduction k2)

-- | Instantiate a promotable retained-field constructor at its checked kind.
openRetainedDataCon :: DataCon -> Kind -> [Type] -> Maybe [(Maybe Id, Type)]
openRetainedDataCon con kind parameters = do
    (tc, universals) <- splitTyConApp_maybe kind
    telescope <- promotedRetainedFields con
    let univs = dataConUnivTyVars con
    guard (tc == dataConTyCon con && isBoxedDataTyCon tc && not (isTypeDataCon con))
    guard (length univs == length universals && length univs == length parameters)
    guard (and (zipWith eqType universals parameters))
    let instantiate = substTyWith univs parameters
        inst_tele   = [(mb_w, instantiate ty) | (mb_w, ty) <- telescope]
    guard (and (zipWith (\v ty -> instantiate (varType v) `eqType` typeKind ty) univs parameters))
    guard (isLiftedTypeKind (typeKind kind)
           && all (\(mb_w, ty) -> isNothing mb_w || isLiftedTypeKind (typeKind ty)) inst_tele)
    pure inst_tele

-- | Instantiate a promoted ordinary GADT constructor at its checked kind.
-- See Note [Observing indexed constructor cases].
openIndexedDataCon :: DataCon -> Kind -> [Type] -> Maybe ([Type], [Coercion], [Type])
openIndexedDataCon con kind source_args = do
    (tc, universals) <- splitTyConApp_maybe kind
    (univ, exs, specs, [], fields, result) <- pure (dataConFullSig con)
    let user_vars = dataConUserTyVars con
        variables = univ ++ exs
    guard (tc == dataConTyCon con && isBoxedDataTyCon tc && not (isTypeDataCon con) &&
           null (dataConRepArgBinders con) && null (dataConStupidTheta con) &&
           all (not . isBanged) (dataConImplBangs con))
    guard ((not (null exs && null specs) || user_vars /= univ) &&
           length univ == length universals &&
           all isTyVar exs && length user_vars == length source_args)
    local_tys <- traverse (`lookup` zip user_vars source_args) exs
    let tys = universals ++ local_tys
        instantiate = substTyWith variables tys
        field_kinds = map (instantiate . scaledThing) fields
        rep_kinds = map (instantiate . scaledThing) (dataConRepArgTys con)
    guard (instantiate result `eqType` kind && isLiftedTypeKind (typeKind kind) &&
           all isLiftedTypeKind (map typeKind field_kinds))
    guard (and (zipWith (\v ty -> instantiate (varType v) `eqType` typeKind ty)
                       variables tys))
    guard (and (zipWith (\v ty -> instantiate (mkTyVarTy v) `eqType` ty)
                       user_vars source_args))
    proofs <- traverse (\spec ->
        let (tv, rhs) = eqSpecPair spec
            left  = instantiate (mkTyVarTy tv)
            right = instantiate rhs
        in if left `eqType` right
             then Just (mkNomReflCo left)
             else let Reduction co_l norm_l = openFamilyReduction left
                      Reduction co_r norm_r = openFamilyReduction right
                  in mkTransCo co_l (mkSymCo co_r) <$ guard (norm_l `eqType` norm_r)) specs
    let expected = map coercionType proofs ++ field_kinds
    guard (length expected == dataConRepArity con && length expected == length rep_kinds &&
           and (zipWith eqType expected rep_kinds))
    pure (tys, proofs, field_kinds)

-- | The kind of a head of the given kind applied to the arguments. Return
-- Nothing if an argument has the wrong kind or the kind is not a Pi type
-- (for example a retained 'DepFunTy').
appliedKind :: Kind -> [Type] -> Maybe Kind
appliedKind kind [] = Just kind
appliedKind kind (arg : rest) = do
    (_, binder, _) <- splitPiTy_maybe kind
    case binder of
      Named (Bndr v _) | isCoVar v -> guard (isCoercionTy arg)
      _                            -> guard (not (isCoercionTy arg))
    guard (typeKind arg `eqType` piTyBinderType binder)
    appliedKind (piResultTy kind arg) rest

-- | The promoted constructor applied to its user type arguments and its
-- fields, if the result has the given kind. The constructor can be
-- ordinary, an indexed GADT constructor or a promotable retained
-- constructor (including one with post-field equality proofs).
checkedPromoted :: DataCon -> Kind -> [Type] -> [Type] -> Maybe Type
checkedPromoted con kind source fields = do
    (tc, parameters) <- splitTyConApp_maybe kind
    guard (tc == dataConTyCon con)
    let value = mkPromotedDataConApp con (source ++ fields)
        vanilla = do
          expected <- traverse (`lookup` zip (dataConUnivTyVars con) parameters) (dataConUserTyVars con)
          guard (eqTypes expected source)
          openDataConFieldTypes con parameters
        -- A later field kind can mention an earlier field. Check the
        -- arguments against the promoted telescope one at a time.
        -- See Note [Retained constructor fields in indexed tables] and
        -- Note [Telescope proofs in indexed tables] in GHC.Tc.Gen.SourceClosure.
        retained = do
          guard (dataConHasPromotedRetainedCon con ||
                 (not (null (dataConTeleBndrs con)) &&
                  dataConHasPromotedRetainedTele con &&
                  all (isCoVar . ctb_var) (dataConTeleBndrs con)))
          _ <- appliedKind (tyConKind (promoteDataCon con)) (promotedDataConMatchabilityArgs con ++ source ++ fields)
          pure (map typeKind fields)
    expected <- vanilla <|> (\(_, _, tys) -> tys) <$> openIndexedDataCon con kind source <|> retained
    value <$ guard (eqTypes (map typeKind fields) expected && typeKind value `eqType` kind)

{- Note [Observing indexed constructor cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A promoted constructor can determine the branch of an imported GADT
match. The operand decoder uses the constructor's checked result kind
and source type arguments to instantiate its worker. A constructor can
carry existential types without refining its result type. Read these
types from the source arguments and check them against their binders.
Accept a proof argument only where the instantiated nominal EqSpec endpoints agree.
Check the complete worker representation against those proof and field
types. Leave a constructor with a strict field or other evidence out of
this observer.

When a case chooses that worker, check the alternative's binder kinds.
Substitute the worker's actual existential arguments and proofs into the
chosen body together. Save the value fields with their original
environments. A cast whose endpoints still differ blocks observation.
A neutral scrutinee cannot choose a branch. For example, a substitution
worker can apply its callback to a known bound variable, but it cannot
inspect an unknown term (Weirich et al., ICFP 2017; Cockx and Abel, ICFP 2018;
GHC Proposal #378, §4.6 and #509).

A boxed constructor can select an alternative with retained refinement
coercions. If the observer cannot bind the alternative's fields, report
'UnsupportedCore' so a checked closed call can use the interpreter.
In 'selectData', 'MissingAlternative' means there is no matching branch.

When a worker builds a GADT constructor through its wrapper, use the
wrapper unfolding reconstructed from the constructor interface. It is
an implicit binding. Check the resulting worker through the same plan
as the worker for a promoted operand.

The retained simplifier can keep a SubMultProv coercion on a constructor
used as a callback. For example, the substitution extension passes the
successor of a typed lookup to renaming. Accept the compiler's weakening
from One to Many when the argument and result types agree. Reflexive
type binders and a downgrade from nominal to representational preserve
this condition. The target arrow makes a weaker guarantee about how the
function uses its argument. The callback still runs the same code.
-}

-- | Recognize lifted, lazy constructor fields with the ordinary representation.
-- Both the source operand decoder and the Core observer use this check.
openDataConFieldTypes :: DataCon -> [Type] -> Maybe [Type]
openDataConFieldTypes = checkedConFieldTypes False

-- | The source fields of a vanilla constructor at the given universal type
-- arguments, with the binder of each retained field. A later field type can
-- mention an earlier retained binder. A constructor without a promoted
-- telescope gives its flat field types, or Nothing if it has none.
-- See Note [Retained constructor field telescopes] in GHC.Core.DataCon.
dataConSourceTelescope :: DataCon -> [Type] -> Maybe [(Maybe Id, Type)]
dataConSourceTelescope con args
  | Just telescope <- promotedRetainedConFields con = do
      guard (isVanillaDataCon con && length univs == length args)
      pure [ (binder, substTyWith univs args ty) | (binder, ty) <- telescope ]
  | otherwise
  = map (\ty -> (Nothing, scaledThing ty)) <$> dataConInstOrigArgTys_maybe con args
  where
    univs = dataConUnivTyVars con

-- | Check the field telescope for the source constructor or its Core worker.
-- See Note [Observing superclass fields].
checkedConFieldTypes :: Bool -> DataCon -> [Type] -> Maybe [Type]
checkedConFieldTypes include_superclasses con parameters
  | let tc = dataConTyCon con
  , (isBoxedDataTyCon tc && isNothing (dataConWrapId_maybe con))
    || ((isNewTyCon tc || isUnaryClassTyCon tc) && isLiftedOrConstraintKind (tyConResKind tc))
  , not (isTypeDataCon con)
  , null (dataConRepArgBinders con), null (dataConStupidTheta con)
  , all (not . isBanged) (dataConImplBangs con)
  , (vars, [], [], theta, fields, result) <- dataConFullSig con
  , null theta || include_superclasses
  , length vars == length parameters
  , let instantiate = substTyWith vars parameters
        field_types = map instantiate (theta ++ map scaledThing fields)
  , length field_types == dataConRepArity con
  -- The kind of a parameter may refer to earlier constructor parameters.
  , and (zipWith eqType (map (instantiate . varType) vars) (map typeKind parameters))
  , isLiftedOrConstraintKind (typeKind (instantiate result))
  , all (isLiftedOrConstraintKind . typeKind) field_types
  = Just field_types
  | otherwise = Nothing

{- Note [Observing superclass fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The constructor for an Ord dictionary stores its Eq superclass before its
methods. dataConFullSig places the superclass in the constructor context.
The Core worker takes it as its first value argument. A case that selects
an Ord method must therefore count the superclass when binding the fields.
Only constructorApplication inspects this worker layout. Source operand
checking and readback still require an empty constructor context.
-}

isLiftedOrConstraintKind :: Kind -> Bool
isLiftedOrConstraintKind k = isLiftedTypeKind k || isConstraintLikeKind k

matchNewtypeUnwrapCo :: Coercion -> Maybe (DataCon, [Type], Type)
matchNewtypeUnwrapCo co@(AxiomCo (UnbranchedAxiom nt_ax) cos)
  | all (\c -> isReflCo c || coercionLKind c `eqType` coercionRKind c) cos
  , let tc = coAxiomTyCon nt_ax
        tys = map coercionLKind cos
  , isNewTyCon tc && isLiftedOrConstraintKind (tyConResKind tc)
  , Just nt_ax == newTyConCo_maybe tc
  , Just con <- tyConSingleDataCon_maybe tc
  , Just [field_ty] <- openDataConFieldTypes con tys
  , coercionLKind co `eqType` mkTyConApp tc tys
  , coercionRKind co `eqType` field_ty
  = Just (con, tys, field_ty)
matchNewtypeUnwrapCo _ = Nothing

matchNewtypeWrapCo :: Coercion -> Maybe (DataCon, [Type], Type)
matchNewtypeWrapCo (SymCo co) = matchNewtypeUnwrapCo co
matchNewtypeWrapCo _          = Nothing

{- Note [Newtype wraps of neutral values]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A newtype wrap in Core is a representational cast and does not allocate a box.
At runtime, forcing @MkWrap x@ forces @x@, so @constStrict !(MkWrap _) = Z@
diverges on @MkWrap bottom@.

If 'evaluate' wrapped a 'Neutral' value into 'BoxedData', a strict @case@
(such as a bang pattern on the newtype) would match @DEFAULT@ and reduce
@constStrict ('MkWrap n)@ to @Z@. Instead, wrap a 'Neutral' value in
'Neutral' ('NewtypeWrap' ...) so strict @case@ stays 'CaseBlocked'. Non-neutral
values are already in weak head normal form and wrap into 'BoxedData', so
@constStrict ('MkWrap Z)@ still reduces to @Z@. Unwrapping cancels
'NewtypeWrap' back to its inner neutral, and 'openReadbackM' reads
'NewtypeWrap' back to the promoted newtype constructor application.
-}

-- | Compare a constructor wrapper unfolding's type against its 'Id' type,
-- ignoring 'Inferred' versus 'Specified' specificity introduced by Core 'Lam'
-- and arrow multiplicities that eta-reduction may change.
sameWrapperType :: Type -> Type -> Bool
sameWrapperType t1 t2
  | t1 `eqTypeIgnoringMultiplicity` t2 = True
  | (b1, r1) <- splitForAllForAllTyBinders t1
  , (b2, r2) <- splitForAllForAllTyBinders t2
  , not (null b1), length b1 == length b2
  , let vs1 = [v | (_, Bndr v _) <- b1]
        vs2 = [v | (_, Bndr v _) <- b2]
  , and (zipWith (\v1 v2 -> varType v1 `eqTypeIgnoringMultiplicity` varType v2) vs1 vs2)
  = sameWrapperType (substTyWith vs1 (map mkTyVarTy vs2) r1) r2
  | otherwise = False

-- | Check whether two typed Core expressions normalize to equivalent open
-- values under the supplied definition provider, without applying rewrite
-- rules. Rigid variables in @rigid@ stay unreduced; a blocked case on a rigid
-- variable of a small finite nullary-constructor datatype splits across all
-- constructors.
-- See Note [Equational verification of user rewrite rules] in GHC.Tc.Gen.SourceTable.
openExprEqM
  :: Monad m
  => IntWithInf
  -> (Var -> Maybe Type -> m (Maybe CoreExpr))
  -> (Type -> m Var)
  -> VarSet
  -> CoreExpr
  -> CoreExpr
  -> m Bool
openExprEqM limit obtain fresh_var rigid0 lhs0 rhs0 =
    run_eq 2 1 emptyVarEnv rigid0 (mkSuspension emptyVarEnv lhs0) (mkSuspension emptyVarEnv rhs0)
  where
    run_eq split_depth case_depth split_env rigid s1 s2 = do
      res <- runExceptT $ evalStateT (eqSusp split_depth case_depth split_env rigid s1 s2) initEvalState
      pure (res == Right True)

    andM []       = pure True
    andM (m : ms) = do
      ok <- m
      if ok then andM ms else pure False

    obtain_rigid split_env rigid v mb_ty
      | Just con_expr <- lookupVarEnv split_env v = pure (Just con_expr)
      | v `elemVarSet` rigid                      = pure Nothing
      | otherwise                                 = obtain v mb_ty

    eval_susp split_env rigid s =
      evaluate True False limit (obtain_rigid split_env rigid)
               (const (pure ())) (const (pure ())) (\_ ty -> pure ty) emptyVarSet Nothing s

    eqSusp split_depth case_depth split_env rigid s1 s2
      | eqSuspAlpha 16 emptyVarEnv s1 s2 = pure True
      | otherwise = do
          w1 <- eval_susp split_env rigid s1
          w2 <- eval_susp split_env rigid s2
          ok <- eqWhnf split_depth case_depth split_env rigid w1 w2
          if ok
            then pure True
            else case (w1, w2) of
              -- Soundness on bottom: only split a finite-enum rigid variable
              -- when both sides strictly demand that exact variable (so both
              -- diverge on bottom), and scope the split locally to (s1, s2).
              (Neutral n1, Neutral n2)
                | split_depth > 0
                , Just b1 <- strictHeadRigid rigid n1
                , Just b2 <- strictHeadRigid rigid n2
                , b1 == b2
                , Just (ty_args, dcs) <- finiteEnumDataCons (varType b1) -> do
                    let rigid' = delVarSet rigid b1
                        branch dc =
                          let con_expr   = mkApps (Var (dataConWorkId dc)) (map Type ty_args)
                              split_env' = extendVarEnv split_env b1 con_expr
                          in run_eq (split_depth - 1) case_depth split_env' rigid' s1 s2
                    lift (lift (andM (map branch dcs)))
              _ -> pure False

    eqWhnf split_depth case_depth split_env rigid w1 w2 = case (w1, w2) of
      (Literal l1, Literal l2)
        | l1 == l2 -> pure True
      (BoxedChar c1, BoxedChar c2)
        | c1 == c2 -> pure True
      (BoxedPair a1 b1, BoxedPair a2 b2) ->
        andM [eqSusp split_depth case_depth split_env rigid a1 a2,
              eqSusp split_depth case_depth split_env rigid b1 b2]
      (BoxedData c1 ts1 fs1, BoxedData c2 ts2 fs2)
        | c1 == c2, eqTypes ts1 ts2, length fs1 == length fs2 ->
            andM (zipWith (eqSusp split_depth case_depth split_env rigid) fs1 fs2)
      (IndexedData c1 ts1 ls1 _ fs1, IndexedData c2 ts2 ls2 _ fs2)
        | c1 == c2, eqTypes ts1 ts2, eqTypes ls1 ls2, length fs1 == length fs2 ->
            andM (zipWith (eqSusp split_depth case_depth split_env rigid) fs1 fs2)
      (Lambda x1 (Suspension e1 b1 _), Lambda x2 (Suspension e2 b2 _))
        | isId x1, isId x2, not (isCoVar x1), not (isCoVar x2)
        , varType x1 `eqType` varType x2 -> do
            z <- lift (lift (fresh_var (varType x1)))
            let s1' = mkSuspension (extendVarEnv e1 x1 (mkSuspension emptyVarEnv (Var z))) b1
                s2' = mkSuspension (extendVarEnv e2 x2 (mkSuspension emptyVarEnv (Var z))) b2
            eqSusp split_depth case_depth split_env (extendVarSet rigid z) s1' s2'
      (Neutral n1, Neutral n2) ->
        eqNeutral split_depth case_depth split_env rigid n1 n2
      _ -> pure False

    eqNeutral split_depth case_depth split_env rigid n1 n2 = case (n1, n2) of
      (Rigid v1, Rigid v2)
        | v1 == v2 -> pure True
      (Applied f1 a1, Applied f2 a2) ->
        andM [eqNeutral split_depth case_depth split_env rigid f1 f2,
              eqSusp split_depth case_depth split_env rigid a1 a2]
      (NewtypeUnwrap n1' dc1 ts1, NewtypeUnwrap n2' dc2 ts2)
        | dc1 == dc2, eqTypes ts1 ts2 ->
            eqNeutral split_depth case_depth split_env rigid n1' n2'
      (NewtypeWrap n1' dc1 ts1, NewtypeWrap n2' dc2 ts2)
        | dc1 == dc2, eqTypes ts1 ts2 ->
            eqNeutral split_depth case_depth split_env rigid n1' n2'
      (PrimBlocked op1 tys1 args1 _, PrimBlocked op2 tys2 args2 _)
        | op1 == op2, eqTypes tys1 tys2, length args1 == length args2 ->
            andM (zipWith (eqPrimArg split_depth case_depth split_env rigid) args1 args2)
      (CaseBlocked n1' (CaseContinuation e1 b1 ty1 alts1),
       CaseBlocked n2' (CaseContinuation e2 b2 ty2 alts2))
        | eqType ty1 ty2, length alts1 == length alts2 ->
            andM (eqNeutral split_depth case_depth split_env rigid n1' n2' :
                  zipWith (eqAlt split_depth case_depth split_env rigid e1 b1 e2 b2) alts1 alts2)
      _ -> pure False

    eqPrimArg split_depth case_depth split_env rigid (Left a1) (Left a2) =
      eqNeutral split_depth case_depth split_env rigid a1 a2
    eqPrimArg split_depth case_depth split_env rigid (Right s1) (Right s2) =
      eqSusp split_depth case_depth split_env rigid s1 s2
    eqPrimArg split_depth case_depth split_env rigid (Left a1) (Right s2) = do
      w2 <- eval_susp split_env rigid s2
      eqWhnf split_depth case_depth split_env rigid (Neutral a1) w2
    eqPrimArg split_depth case_depth split_env rigid (Right s1) (Left a2) = do
      w1 <- eval_susp split_env rigid s1
      eqWhnf split_depth case_depth split_env rigid w1 (Neutral a2)

    eqAlt split_depth case_depth split_env rigid e1 b1 e2 b2 (Alt con1 bs1 r1) (Alt con2 bs2 r2)
      | con1 == con2, length bs1 == length bs2
      , all (\v -> isId v && not (isCoVar v)) (b1 : b2 : bs1 ++ bs2)
      , varType b1 `eqType` varType b2
      , eqTypes (map varType bs1) (map varType bs2) = do
          fb  <- lift (lift (fresh_var (varType b1)))
          fbs <- lift (lift (traverse (fresh_var . varType) bs1))
          let e1' = extendVarEnvList e1 ((b1, mkSuspension emptyVarEnv (Var fb))
                                         : zip bs1 (map (mkSuspension emptyVarEnv . Var) fbs))
              e2' = extendVarEnvList e2 ((b2, mkSuspension emptyVarEnv (Var fb))
                                         : zip bs2 (map (mkSuspension emptyVarEnv . Var) fbs))
              s1' = mkSuspension e1' r1
              s2' = mkSuspension e2' r2
          if eqSuspAlpha 16 emptyVarEnv s1' s2'
            then pure True
            else if case_depth > 0
              then eqSusp split_depth (case_depth - 1) split_env (extendVarSetList rigid (fb : fbs)) s1' s2'
              else pure False
      | otherwise = pure False

    -- The unique rigid variable strictly demanded at the head of a neutral term.
    strictHeadRigid rigid (Rigid v)
      | v `elemVarSet` rigid                      = Just v
    strictHeadRigid rigid (CaseBlocked n _)       = strictHeadRigid rigid n
    strictHeadRigid rigid (Applied n _)           = strictHeadRigid rigid n
    strictHeadRigid rigid (NewtypeUnwrap n _ _)   = strictHeadRigid rigid n
    strictHeadRigid rigid (NewtypeWrap n _ _)     = strictHeadRigid rigid n
    strictHeadRigid rigid (PrimBlocked _ _ _ n)   = strictHeadRigid rigid n
    strictHeadRigid _     _                       = Nothing

    eqSuspAlpha :: Int -> VarEnv Var -> Suspension -> Suspension -> Bool
    eqSuspAlpha 0 _ _ _ = False
    eqSuspAlpha d alpha s1@(Suspension e1 ex1 _) s2@(Suspension e2 ex2 _) = case (ex1, ex2) of
      (Tick _ e1', _) -> eqSuspAlpha d alpha (mkSuspension e1 e1') s2
      (_, Tick _ e2') -> eqSuspAlpha d alpha s1 (mkSuspension e2 e2')
      (Var v1, _)
        | Just s1' <- lookupVarEnv e1 v1 -> eqSuspAlpha (d - 1) alpha s1' s2
      (_, Var v2)
        | Just s2' <- lookupVarEnv e2 v2 -> eqSuspAlpha (d - 1) alpha s1 s2'
      (Var v1, Var v2) -> case lookupVarEnv alpha v1 of
        Just v2' -> v2' == v2
        Nothing  -> v1 == v2
      (Lit l1, Lit l2) -> l1 == l2
      (Type t1, Type t2) -> eqType t1 t2
      (Coercion c1, Coercion c2) -> eqType (coercionType c1) (coercionType c2)
      (App f1 a1, App f2 a2) ->
        eqSuspAlpha (d - 1) alpha (mkSuspension e1 f1) (mkSuspension e2 f2)
        && eqSuspAlpha (d - 1) alpha (mkSuspension e1 a1) (mkSuspension e2 a2)
      (Cast body1 c1, Cast body2 c2) ->
        eqType (coercionType c1) (coercionType c2)
        && eqSuspAlpha (d - 1) alpha (mkSuspension e1 body1) (mkSuspension e2 body2)
      (Lam b1 body1, Lam b2 body2)
        | isId b1, isId b2, not (isCoVar b1), not (isCoVar b2)
        , varType b1 `eqType` varType b2 ->
            eqSuspAlpha (d - 1) (extendVarEnv alpha b1 b2)
                        (mkSuspension (delVarEnv e1 b1) body1)
                        (mkSuspension (delVarEnv e2 b2) body2)
      _ -> False

    finiteEnumDataCons ty = do
      (tc, args) <- splitTyConApp_maybe ty
      guard (isBoxedDataTyCon tc && not (isNewTyCon tc))
      let dcs = tyConDataCons tc
      guard (not (null dcs) && length dcs <= 8)
      guard (all (\dc -> isVanillaDataCon dc && dataConRepArity dc == 0 && null (dataConExTyCoVars dc)) dcs)
      pure (args, dcs)

-- | Lifted term and dictionary binders (and join points in local lets) can enter the lazy environment.
liftedBinder :: Var -> Bool
liftedBinder binder =
  isId binder && not (isCoVar binder) && isLiftedOrConstraintKind (typeKind (varType binder))

liftedOrJoinBinder :: Var -> Bool
liftedOrJoinBinder binder = liftedBinder binder || isJoinId binder

{- Note [Observing open Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Save each operand with its lexical environment when forming an application.
Extend the function's saved environment when entering its body. This keeps
an ignored lifted operand lazy. Use Core's capture-avoiding substitution
for type arguments.

A definition lookup receives the first syntactic argument when it is a
type. Follow the application spine, transparent ticks and same-typed
variable aliases to find it. Crossing a suspension, entering any other
body, or inspecting a case starts a new observation. A type argument
from the caller cannot justify a specialization of a recursive call.

A saturated worker for an ordinary lazy boxed constructor is in weak
head normal form. Preserve its fields as independent suspensions. Use
the actual DataCon and typed alternative binders to select and bind its
fields. A neutral scrutinee still blocks case selection. The ordinary
source operand decoder also checks this worker shape. It does not
bypass a strict field or a representation-changing wrapper.

An ordinary function can also receive the worker as a callback. For
example, build passes (:) to the list producer before either field is
available. Once all type arguments are present, eta-expand the missing
value arguments. The resulting lambda keeps the supplied fields in their
original environment. Its body reaches the same saturated constructor
check when the caller supplies the remaining fields.

Keep the dedicated boxed pair and Char trace steps for existing clients.

Readback needs a finite type. It asks for each suspended field at its
original kind. Only original rigid symbols and checked constructors can
be read back. All of these field observations share the existing budget.
Ordinary case observation continues to leave unselected fields suspended.

A case must inspect its scrutinee even when it has only a DEFAULT branch.
If the scrutinee is neutral, retain the alternatives, the binder and their
environment. A rigid input stays neutral. An unsolved input can be observed
again with a new definition (Norell, 2007; Schmidt-Schauß, Sabel, and
Machkasova, LMCS 2015). See Note [Open source calls] in GHC.Tc.Gen.OpenTypeEval.

GHCi inserts Breakpoint ticks into ordinary imported function bodies.
They identify positions for the runtime debugger. When observing a type,
inspect the expression beneath the tick. The interpreter keeps the
original annotated body for runtime execution.

GHC.HsToCore.Utils.mkFailurePair passes the wired-in nullary unboxed
unit constructor directly to a failure continuation. The observer can
enter this continuation if the binder has exactly the unboxed unit type
and does not occur free in the body. The constructor has no fields to
evaluate. An expression of the same type can still require evaluation,
so the observer does not drop any other unlifted operand.
-}
