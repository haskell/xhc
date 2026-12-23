{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- The typed lambda calculus of Eisenberg's thesis (section 3.1), with a real
-- first-order substitution. eval is not structurally recursive: a beta step
-- evaluates the substituted body. With {-# TERMINATING eval #-}, its
-- equations reduce in a data declaration and in signatures, so the clauses
-- of the thesis step type-check.
module TerminatingStlcEval where
import Data.Kind (Type)
import Data.List (List)
import Data.Type.Equality ((:~:)(..))

data Ty = Unit | Arr Ty Ty

data Elem :: List Ty -> Ty -> Type where
  EZ :: Elem (x : xs) x
  ES :: Elem xs x -> Elem (y : xs) x

data Expr :: List Ty -> Ty -> Type where
  Var :: Elem ctx t -> Expr ctx t
  Lam :: Expr (arg : ctx) res -> Expr ctx (Arr arg res)
  App :: Expr ctx (Arr arg res) -> Expr ctx arg -> Expr ctx res
  TT  :: Expr ctx Unit

-- ctx' is ctx with one more variable of type s at some position.
data Ins :: List Ty -> Ty -> List Ty -> Type where
  IZ :: Ins ctx s (s : ctx)
  IS :: Ins ctx s ctx' -> Ins (y : ctx) s (y : ctx')

shiftV :: Ins ctx s ctx' -> Elem ctx t -> Elem ctx' t
shiftV IZ v = ES v
shiftV (IS _) EZ = EZ
shiftV (IS i) (ES v) = ES (shiftV i v)

shiftE :: Ins ctx s ctx' -> Expr ctx t -> Expr ctx' t
shiftE i (Var v) = Var (shiftV i v)
shiftE i (Lam b) = Lam (shiftE (IS i) b)
shiftE i (App f a) = App (shiftE i f) (shiftE i a)
shiftE _ TT = TT

-- ctx' is ctx with one more variable of type s at the end.
data Last :: List Ty -> Ty -> List Ty -> Type where
  LZ :: Last [] s [s]
  LS :: Last ctx s ctx' -> Last (y : ctx) s (y : ctx')

-- Substitute a closed term for the last variable.
substV :: Last ctx s ctx' -> Expr [] s -> Elem ctx' t -> Expr ctx t
substV LZ e EZ = e
substV LZ _ (ES v) = case v of {}
substV (LS _) _ EZ = Var EZ
substV (LS i) e (ES v) = shiftE IZ (substV i e v)

substE :: Last ctx s ctx' -> Expr [] s -> Expr ctx' t -> Expr ctx t
substE i e (Var v) = substV i e v
substE i e (Lam b) = Lam (substE (LS i) e b)
substE i e (App f a) = App (substE i e f) (substE i e a)
substE _ _ TT = TT

data Val :: Ty -> Type where
  LamVal :: Expr [arg] res -> Val (Arr arg res)
  TTVal  :: Val Unit

-- The thesis eval, with apply inlined and a real substitution.
{-# TERMINATING eval #-}
eval :: Expr [] ty -> Val ty
eval (Var v) = case v of {}
eval (Lam body) = LamVal body
eval (App e1 e2) = case eval e1 of
  LamVal body -> eval (substE LZ e2 body)
eval TT = TTVal

data StepResult :: Expr [] ty -> Type where
  Stepped :: foreach (e' :: Expr [] ty) -> (eval e :~: eval e') -> StepResult e
  Value   :: foreach (v :: Val ty) -> (eval e :~: v) -> StepResult e

-- The clauses of the thesis step: a value, a step inside the function, and
-- the beta step as an equality.
lamStep :: forall arg res. foreach (body :: Expr [arg] res) -> StepResult (Lam body)
lamStep body = Value (LamVal body) Refl

appStep :: forall arg res. foreach (e1 :: Expr [] (Arr arg res)) -> foreach (e1' :: Expr [] (Arr arg res))
        -> foreach (e2 :: Expr [] arg) -> eval e1' :~: eval e1 -> StepResult (App e1 e2)
appStep _ e1' e2 Refl = Stepped (App e1' e2) Refl

betaStep :: forall arg res. foreach (body :: Expr [arg] res) -> foreach (e2 :: Expr [] arg)
         -> eval (App (Lam body) e2) :~: eval (substE LZ e2 body)
betaStep _ _ = Refl

betaStepResult :: forall arg res. foreach (body :: Expr [arg] res) -> foreach (e2 :: Expr [] arg)
               -> StepResult (App (Lam body) e2)
betaStepResult body e2 = Stepped (substE LZ e2 body) Refl
