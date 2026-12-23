-- | Check structural induction before the native producer erases a proof.
module GHC.Core.Lint.Induction (CheckedInduction, checkStructuralInduction) where

import GHC.Prelude

import Control.Monad (guard, unless, zipWithM_)
import Data.Foldable (for_)
import Data.List (find, partition)
import Data.Maybe (isJust, listToMaybe)
import GHC.Core.Coercion
import GHC.Core.Coercion.Axiom
import GHC.Core.DataCon
import GHC.Core.FamInstEnv (emptyFamInstEnvs, normaliseTypeWithFuel)
import GHC.Core.Lint (LintConfig, lintCoercion_InScope)
import GHC.Core.Map.Type (emptyTypeMap, extendTypeMap, lookupTypeMap)
import GHC.Core.Predicate (mkNomEqPred)
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.TyCo.Compare (eqType, eqTypes)
import GHC.Core.TyCo.FVs (noFreeVarsOfType, tyCoVarsOfType, tyCoVarsOfTypes)
import GHC.Core.TyCo.Rep (Coercion(..), Type(..), scaledThing)
import GHC.Core.TyCo.Subst (lookupTyVar, substTyAddInScope, substTyWith, substTyWithInScope)
import GHC.Core.TyCon
import GHC.Core.Type (coreFullView, getTyVar_maybe, isNativeClosedIndexType, liftedTypeKind,
                      mkTyConApp, mkTyVarTy, mkTyVarTys, typeKind)
import GHC.Core.Unify (tcMatchTys)
import GHC.Data.Bag (isEmptyBag)
import GHC.Data.FastString (fsLit)
import GHC.Data.Pair (Pair(..))
import GHC.Types.Name (getOccString, mkSysTvName, mkSystemVarName)
import GHC.Types.Unique (Unique, getUnique)
import GHC.Types.Var
import GHC.Types.Var.Env (mkInScopeSet)
import GHC.Types.Var.Set
import GHC.Utils.Misc (equalLength)

-- | A nominal equality at all finite values of the specified binders.
-- Core Lint constructs this certificate only after it checks every branch.
data CheckedInduction = CheckedInduction [TyVar] Type Type

-- | A theorem instantiated at finite arguments in one branch.
data InductionUse = InductionUse CoVar CheckedInduction [Type]

-- | Constructor fields, local hypotheses, prior theorem uses, and the proof.
data InductionBranch = InductionBranch DataCon [TyVar] [CoVar] [InductionUse] Coercion

-- | Derive and check the nominal premises of structural induction.
-- The caller must enforce the logical mode of future uses of the certificate.
-- See Note [Checking structural induction].
checkStructuralInduction
  :: LintConfig -> [Unique] -> [CheckedInduction] -> TyVar -> [TyVar] -> Type -> Type
  -> Either String CheckedInduction
checkStructuralInduction config uniques lemmas index parameters lhs rhs = do
  inductionGuard "structural induction requires distinct finite binders" $
    isTyVar index && varTermMode index == LogicalMode
    && sizeVarSet bound == length binders
    && all (\v -> isTyVar v && isNativeClosedIndexType (varType v)) binders
  inductionGuard "structural induction requires a closed homogeneous motive" $
    all firstOrderIndex [lhs, rhs]
    && isNativeClosedIndexType (typeKind lhs) && typeKind lhs `eqType` typeKind rhs
    && tyCoVarsOfTypes [lhs, rhs] `subVarSet` bound
  (args, constructors) <- maybe (Left "unsupported structural induction domain") Right
    (inductionConstructors domain)
  inductionGuard "structural induction requires a base constructor" $
    hasInductionBase domain (map snd constructors)
  branches <- traverse (deriveBranch args) constructors
  inductionGuard "structural induction must cover each constructor" $
    [con | InductionBranch con _ _ _ _ <- branches] == map fst constructors
  zipWithM_ (checkBranch args) constructors branches
  pure (CheckedInduction binders lhs rhs)
  where
    domain = varType index
    binders = index : parameters
    bound = mkVarSet binders
    fresh = filter (\u -> all ((/= u) . getUnique) binders) uniques
    at operand =
      let scope = mkInScopeSet (bound `unionVarSet` tyCoVarsOfType operand)
          subst = substTyWithInScope scope [index] [operand]
      in Pair (subst lhs) (subst rhs)
    hypothesis v = case at (mkTyVarTy v) of Pair l r -> mkNomEqPred l r

    deriveBranch args (con, kinds) = do
      let (fieldNames, rest) = splitAt (length kinds) fresh
          fields = zipWith (\u -> mkTyVar (mkSysTvName u (fsLit "field"))) fieldNames kinds
          children = filter ((`eqType` domain) . varType) fields
          (hypNames, proofNames) = splitAt (length children) rest
          ihs = zipWith (\u v -> mkCoVar (mkSystemVarName u (fsLit "ih")) (hypothesis v))
                        hypNames children
          scope = mkVarSet (fields ++ parameters)
          Pair l r = at (mkPromotedDataConApp con (args ++ mkTyVarTys fields))
          Reduction lCo lNorm = normaliseTypeWithFuel 256 emptyFamInstEnvs Nominal l
          Reduction rCo rNorm = normaliseTypeWithFuel 256 emptyFamInstEnvs Nominal r
          Reduction lHyp lResult = rewriteInductionHypotheses ihs lNorm
          Reduction rHyp rResult = rewriteInductionHypotheses ihs rNorm
      inductionGuard "insufficient fresh names for structural induction" $
        fields `equalLength` kinds && ihs `equalLength` children
      (close, uses, _) <- maybe (Left ("no nominal proof for constructor " ++ getOccString con)) Right
        (closeInductionBranch lemmas scope proofNames lResult rResult)
      let proof = lCo `mkTransCo` lHyp `mkTransCo` close
                    `mkTransCo` mkSymCo rHyp `mkTransCo` mkSymCo rCo
      pure (InductionBranch con fields ihs uses proof)

    checkBranch args (con, kinds) (InductionBranch _ fields ihs uses proof) = do
      let children = filter ((`eqType` domain) . varType) fields
          scope = mkVarSet (fields ++ parameters)
          proofVars = fields ++ ihs ++ [cv | InductionUse cv _ _ <- uses]
          scoped = mkVarSet (parameters ++ proofVars)
          Pair l r = at (mkPromotedDataConApp con (args ++ mkTyVarTys fields))
      inductionGuard "invalid structural induction branch binders" $
        sizeVarSet scoped == length parameters + length proofVars
        && not (index `elemVarSet` scoped)
        && all isTyVar fields && eqTypes (map varType fields) kinds
        && all isCoVar ihs && eqTypes (map varType ihs) (map hypothesis children)
      for_ uses $ \(InductionUse cv theorem operands) -> do
        Pair a b <- maybe (Left "invalid structural induction lemma arguments") Right
          (instantiateInduction scope theorem operands)
        inductionGuard "invalid structural induction lemma evidence" $
          isCoVar cv && varType cv `eqType` mkNomEqPred a b
      inductionGuard ("invalid structural induction branch coercion for " ++ getOccString con) $
        inductionCoercion proof && tyCoVarsOfCo proof `subVarSet` scoped
        && isEmptyBag (snd (lintCoercion_InScope config (mkInScopeSet scoped) proof))
        && coercionRole proof == Nominal && coercionLKind proof `eqType` l
        && coercionRKind proof `eqType` r

-- | Recover a fully applied promoted constructor and its ordinary field kinds.
inductionConstructors :: Type -> Maybe ([Type], [(DataCon, [Type])])
inductionConstructors domain
  | TyConApp tc args <- coreFullView domain
  , isNativeClosedIndexType domain
  , cons@(_ : _) <- tyConDataCons tc
  = (args,) <$> traverse (fields args) cons
  | otherwise = Nothing
  where
    fields args con
      | (univs, [], [], [], _, result) <- dataConFullSig con
      , univs `equalLength` args
      , substTyWith univs args result `eqType` domain
      , null (dataConRepArgBinders con)
      , let kinds = map scaledThing (dataConInstOrigArgTys con args)
      , tyConArity (promoteDataCon con) == length args + length kinds
      = Just (con, kinds)
      | otherwise = Nothing

-- | Find an inhabited constructor without using the induction kind as a field.
-- See Note [An inhabited induction base].
hasInductionBase :: Type -> [[Type]] -> Bool
hasInductionBase domain constructors =
    productive emptyTypeMap (collect emptyTypeMap [] (concat bases))
  where
    bases = filter (all (not . (`eqType` domain))) constructors

    collect _ rows [] = rows
    collect seen rows (kind : rest)
      | kind `eqType` domain || isJust (lookupTypeMap seen kind) = collect seen rows rest
      | otherwise =
          let fields = maybe [] (map snd . snd) (inductionConstructors kind)
              !visited = extendTypeMap seen kind ()
          in collect visited ((kind, fields) : rows) (concat fields ++ rest)

    productive known pending
      | any (all inhabited) bases = True
      | otherwise = case partition (any (all inhabited) . snd) pending of
          ([], _) -> False
          (new, rest) ->
            let !known' = foldl' (\acc (kind, _) -> extendTypeMap acc kind ()) known new
            in productive known' rest
      where
        inhabited = isJust . lookupTypeMap known

{- Note [An inhabited induction base]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The induction kind itself is unavailable while checking the fields of a base
constructor. Record the constructor fields of each other reachable kind once.
A kind becomes inhabited when one constructor has only inhabited fields.
Start with nullary constructors and repeat until a base succeeds or the set
stops growing. Cycles without a finite inhabitant never enter this set.
Shared uninhabited kinds cannot make this check revisit all paths to them.
-}

-- | Replace recursive calls by the right side of the lexical hypothesis.
rewriteInductionHypotheses :: [CoVar] -> Type -> Reduction
rewriteInductionHypotheses ihs = rewrite
  where
    assumptions = map mkCoVarCo ihs
    rewrite ty =
      let Reduction before target = case coreFullView ty of
            TyConApp tc args ->
              let steps = map rewrite args
              in Reduction (mkTyConAppCo Nominal tc (map reductionCoercion steps))
                           (mkTyConApp tc (map reductionReducedType steps))
            _ -> Reduction (mkNomReflCo ty) ty
      in case find (\co -> coercionLKind co `eqType` target) assumptions of
           Just after -> Reduction (before `mkTransCo` after) (coercionRKind after)
           Nothing -> Reduction before target

-- | Close a branch by reflexivity, congruence, or a checked prior theorem.
closeInductionBranch
  :: [CheckedInduction] -> VarSet -> [Unique] -> Type -> Type
  -> Maybe (Coercion, [InductionUse], [Unique])
closeInductionBranch lemmas scope uniques lhs rhs
  | lhs `eqType` rhs = Just (mkNomReflCo lhs, [], uniques)
  | TyConApp ltc ls <- coreFullView lhs
  , TyConApp rtc rs <- coreFullView rhs
  , ltc == rtc, ls `equalLength` rs
  , Just (cos, uses, rest) <- closeArgs uniques (zip ls rs)
  = Just (mkTyConAppCo Nominal ltc cos, uses, rest)
  | u : rest <- uniques
  , Just (theorem, args, swap, Pair l r) <- listToMaybe
      [ match | theorem <- lemmas, (l, r, swap) <- [(lhs, rhs, False), (rhs, lhs, True)]
              , Just match <- [matchTheorem theorem l r swap] ]
  = let cv = mkCoVar (mkSystemVarName u (fsLit "lemma")) (mkNomEqPred l r)
        co = mkCoVarCo cv
    in Just (if swap then mkSymCo co else co, [InductionUse cv theorem args], rest)
  | otherwise = Nothing
  where
    closeArgs us [] = Just ([], [], us)
    closeArgs us ((l, r) : args) = do
      (co, uses, after) <- closeInductionBranch lemmas scope us l r
      (cos, more, rest) <- closeArgs after args
      pure (co : cos, uses ++ more, rest)

    matchTheorem theorem@(CheckedInduction vars left right) l r swap = do
      subst <- tcMatchTys [left, right] [l, r]
      args <- traverse (lookupTyVar subst) vars
      proof@(Pair a b) <- instantiateInduction scope theorem args
      guard (a `eqType` l && b `eqType` r)
      pure (theorem, args, swap, proof)

-- | Instantiate a certificate at finite, well-kinded operands.
instantiateInduction :: VarSet -> CheckedInduction -> [Type] -> Maybe (Pair Type)
instantiateInduction scope (CheckedInduction vars lhs rhs) args
  | vars `equalLength` args
  , eqTypes (map varType vars) (map typeKind args)
  , all (finiteInductionOperand scope) args
  = let subst = substTyWith vars args in Just (Pair (subst lhs) (subst rhs))
  | otherwise = Nothing

-- | The recursive family, its discriminant, fixed type parameters and children.
data FiniteFamilyStep = FiniteFamilyStep TyCon Int [Maybe Type] VarSet

-- | Check finite constructor terms and total closed-family applications.
-- See Note [Finite family operands in induction].
finiteInductionOperand :: VarSet -> Type -> Bool
finiteInductionOperand = finite [] Nothing
  where
    finite ancestors step scope ty
      | not (isNativeClosedIndexType domain) = False
      | TyVarTy v <- coreFullView ty = v `elemVarSet` scope
      | TyConApp tc args <- coreFullView ty
      , Just con <- isPromotedDataCon_maybe tc
      , Just (parameters, constructors) <- inductionConstructors domain
      , Just kinds <- lookup con constructors
      , let (actuals, fields) = splitAt (length parameters) args
      = eqTypes parameters actuals && eqTypes kinds (map typeKind fields)
        && all (finite ancestors step scope) fields
      | TyConApp tc args <- coreFullView ty
      , tyConArity tc == length args
      , Just (CTF (Just ax)) <- closedTypeFamily_maybe tc
      , all (validArgument ancestors step scope) args
      = case step of
          Just (FiniteFamilyStep current position fixed children) | tc == current ->
            case drop position args of
              TyVarTy child : _ ->
                child `elemVarSet` children && and (zipWith preserves fixed args)
              _ -> False
          _ -> tc `notElem` ancestors && total (tc : ancestors) tc ax args
      | otherwise = False
      where domain = typeKind ty

    preserves Nothing _ = True
    preserves (Just expected) actual = expected `eqType` actual

    validArgument ancestors step scope arg
      | isNativeClosedIndexType (typeKind arg) = finite ancestors step scope arg
      | otherwise = eqType (typeKind arg) liftedTypeKind
                    && noFreeVarsOfType arg && firstOrderIndex arg

    total ancestors tc ax args =
      any checkPosition [(i, typeKind arg) | (i, arg, Nothing) <- zip3 [0..] args fixed]
      where
        fixed = [if isNativeClosedIndexType (typeKind arg) then Nothing else Just arg | arg <- args]
        equations = zip [0..] (fromBranches (coAxiomBranches ax))

        checkPosition (position, domain)
          | Just (parameters, constructors) <- inductionConstructors domain
          , Just covered <- traverse (checkEquation position domain parameters constructors) equations
          = covered `equalLength` constructors && all ((`elem` covered) . fst) constructors
          | otherwise = False

        checkEquation position domain parameters constructors (branch, equation) = do
          let pats = coAxBranchLHS equation
          guard (pats `equalLength` args && null (coAxBranchCoVars equation)
                 && null (sourceProofAxiomRules (BranchedAxiom ax branch)))
          let (fixedPatterns, fixedValues) = unzip [(pat, value)
                | (pat, Just value) <- zip pats fixed]
          match <- tcMatchTys fixedPatterns fixedValues
          let specialise sub v
                | isJust (lookupTyVar match v) = sub
                | otherwise =
                    let kind = substTyAddInScope match (varType v)
                    in extendTvSubstAndInScope sub v (mkTyVarTy (setTyVarKind v kind))
              substitute = substTyAddInScope (foldl' specialise match (coAxBranchTyVars equation))
              logicalPatterns = [(i, substitute pat, typeKind arg)
                | (i, (pat, arg, Nothing)) <- zip [0..] (zip3 pats args fixed)]
              others = [(pat, kind) | (i, pat, kind) <- logicalPatterns, i /= position]
          guard (eqTypes (map substitute fixedPatterns) fixedValues)
          (pat, _) <- lookup position [(i, (pat, kind)) | (i, pat, kind) <- logicalPatterns]
          (con, fields) <- case coreFullView pat of
            TyConApp promoted operands | Just con <- isPromotedDataCon_maybe promoted ->
              let (actuals, fieldPatterns) = splitAt (length parameters) operands
              in if eqTypes parameters actuals then Just (con, fieldPatterns) else Nothing
            _ -> Nothing
          kinds <- lookup con constructors
          guard (eqTypes kinds (map typeKind fields)
                 && all (\(t, k) -> typeKind t `eqType` k) others)
          fieldVars <- traverse getTyVar_maybe fields
          otherVars <- traverse (getTyVar_maybe . fst) others
          let vars = fieldVars ++ otherVars
              scope = mkVarSet vars
              children = mkVarSet [v | v <- fieldVars, varType v `eqType` domain]
              result = substitute (coAxBranchRHS equation)
              step = FiniteFamilyStep tc position fixed children
          guard (sizeVarSet scope == length vars && finite ancestors (Just step) scope result)
          pure con

{- Note [Finite family operands in induction]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An instantiated induction theorem needs finite operands. A family application
can establish this premise when one algebraic argument determines every
equation. Check one equation for each constructor of that argument. The
constructor fields and all other value arguments in the patterns must be
distinct variables. Check each result under those variables.

A recursive call to the current family must use an immediate child in the
discriminant and preserve the fixed type parameters. Another closed family
must pass its own check. The active family stack excludes mutual recursion.
These checks accept structural size and addition without identifying them
by name. They exclude partial equations and families that recur on a
reconstructed parent.
-}

-- | Accept only ordinary nominal branch evidence and scoped hypotheses.
inductionCoercion :: Coercion -> Bool
inductionCoercion (Refl ty) = firstOrderIndex ty
inductionCoercion (TyConAppCo Nominal _ cos) = all inductionCoercion cos
inductionCoercion (AxiomCo rule@(BranchedAxiom ax _) cos)
  | Just (CTF (Just _)) <- closedTypeFamily_maybe (coAxiomTyCon ax)
  = null (sourceProofAxiomRules rule) && all inductionCoercion cos
inductionCoercion (CoVarCo _) = True
inductionCoercion (SymCo co) = inductionCoercion co
inductionCoercion (TransCo co1 co2) = inductionCoercion co1 && inductionCoercion co2
inductionCoercion _ = False

-- | Test the type grammar used by an induction premise.
firstOrderIndex :: Type -> Bool
firstOrderIndex ty = case coreFullView ty of
  TyVarTy _ -> True
  TyConApp _ args -> all firstOrderIndex args
  _ -> False

inductionGuard :: String -> Bool -> Either String ()
inductionGuard msg condition = unless condition (Left msg)

{- Note [Checking structural induction]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The native producer can erase a checked induction result at a logical index.
The branch proofs use ordinary nominal Core coercions. A proof must have the
exact instantiated motive at that constructor. Only the constructor's fields
and the rigid parameters are in scope. Each immediate recursive field has one
local hypothesis. That hypothesis has the motive at that field, with the same
parameters. The coverage and scope checks do not use the source proof syntax.

An application of a previous theorem in a branch has its own local coercion
variable. Check its arguments and its exact equality before admitting the
variable. The theorem certificate comes from a completed induction check.
For example, size preservation of a binary tree uses addition commutativity at
the sizes of the two children. Both sizes must be finite.

The branch binders and coercions belong to this check. They do not enter the
Core program, its interface, or the optimizer. Future applications rely on the
logical argument check to exclude bottom and cyclic values.
-}
