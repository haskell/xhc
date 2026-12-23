{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.List (List)
import Data.Type.Equality ((:~:)(..))
import qualified GHC.Tuple as T

data Nat = Z | S Nat deriving Show

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Ty = Unit | Arr Ty Ty

data Elem :: List Ty -> Ty -> Type where
  EZ :: Elem (x : xs) x
  ES :: Elem xs x -> Elem (y : xs) x

data Expr :: List Ty -> Ty -> Type where
  Var :: Elem ctx t -> Expr ctx t
  Lam :: Expr (arg : ctx) res -> Expr ctx (Arr arg res)
  App :: Expr ctx (Arr arg res) -> Expr ctx arg -> Expr ctx res
  TT  :: Expr ctx Unit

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

data Last :: List Ty -> Ty -> List Ty -> Type where
  LZ :: Last [] s [s]
  LS :: Last ctx s ctx' -> Last (y : ctx) s (y : ctx')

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

betaStepLet :: forall arg res. foreach (body :: Expr [arg] res) -> foreach (e2 :: Expr [] arg)
            -> StepResult (App (Lam body) e2)
betaStepLet body e2 =
  let e' = substE LZ e2 body
  in Stepped e' Refl

betaStepCase :: forall arg res. foreach (body :: Expr [arg] res) -> foreach (e2 :: Expr [] arg)
             -> StepResult (App (Lam body) e2)
betaStepCase body e2 =
  let e' = substE LZ e2 body
  in case e' of
       Var v   -> case v of {}
       Lam b   -> Value (LamVal b) Refl
       App f a -> Stepped (App f a) Refl
       TT      -> Value TTVal Refl

letPlusCase :: foreach (a :: Nat) -> foreach (b :: Nat) -> Vec (plus a b) Int -> Int
letPlusCase a b xs =
  let n' = plus a b
  in case n' of
       Z   -> case xs of { VNil -> 0 }
       S _ -> case xs of { VCons x _ -> x }

describeStep :: StepResult e -> String
describeStep (Stepped _ Refl) = "Stepped"
describeStep (Value _ Refl)   = "Value"

main :: IO T.Unit
main = do
  putStrLn (describeStep (betaStepLet @Unit @Unit (Var EZ) TT))
  putStrLn (describeStep (betaStepCase @Unit @Unit (Var EZ) TT))
  putStrLn (describeStep (betaStepCase @Unit @(Arr Unit Unit) (Lam (Var EZ)) TT))
  putStrLn (describeStep (betaStepCase @Unit @Unit (App (Lam (Var EZ)) (Var EZ)) TT))
  print (letPlusCase Z Z VNil)
  print (letPlusCase (S Z) Z (VCons 42 VNil))
