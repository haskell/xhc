{-# LANGUAGE DependentTypes #-}
-- A dependent case on n, with a type variable t bound before the case whose
-- kind mentions n. The motive does not abstract the values whose types
-- mention t. A branch refines them through the Given n ~ 'Z. See Note
-- [Kind-dependent variables of a dependent case] in GHC.Tc.Gen.Match.
module NativeDepCaseKindDependent where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

-- A signature in the branch names the constructor.
named :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int
named n @t q = case n of
  Z   -> case (q :: Q Z t) of MkQ -> 0
  S _ -> 1

-- A signature in the branch names n itself.
same :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int
same n @t q = case n of
  Z   -> case (q :: Q n t) of MkQ -> 0
  S _ -> 1

-- No signature in the branch.
plain :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int
plain n @t q = case n of
  Z   -> case q of MkQ -> 0
  S _ -> 1

-- The result type mentions t.
back :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Q n t
back n @t q = case n of
  Z   -> q
  S _ -> q

-- Two type variables. Only the kind of t mentions n.
data R (k :: Type) (n :: Nat) (t :: Tag n) = MkR k

two :: foreach (n :: Nat) -> forall (u :: Type) (t :: Tag n). u -> R u n t -> u
two n @u @t x r = case n of
  Z   -> case (r :: R u Z t) of MkR y -> y
  S _ -> x

-- A kind-dependent value and an ordinary capture. The motive abstracts v, and
-- the branch refines q through n ~ 'Z.
data Vec (n :: Nat) where
  VNil  :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)

mixed :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Vec n -> Int
mixed n @t q v = case n of
  Z   -> case (q :: Q Z t) of MkQ -> case v of VNil -> 0
  S _ -> case (q :: Q n t) of MkQ -> case v of VCons x _ -> x

-- A dependent case on a call, with a type variable whose kind mentions the call.
half :: Nat -> Nat
half Z = Z
half (S Z) = Z
half (S (S k)) = S (half k)

callNamed :: foreach (n :: Nat) -> forall (t :: Tag (half n)). Q (half n) t -> Int
callNamed n @t q = case half n of
  Z   -> case (q :: Q Z t) of MkQ -> 0
  S _ -> 1

callPlain :: foreach (n :: Nat) -> forall (t :: Tag (half n)). Q (half n) t -> Int
callPlain n @t q = case half n of
  Z   -> case q of MkQ -> 0
  S _ -> 1

-- The branches only name t, or a value whose type mentions only t. The
-- motive is built for them, also with a wildcard or a guarded alternative.
usesProxy :: Proxy a -> Int
usesProxy _ = 0

wild :: foreach (n :: Nat) -> forall (t :: Tag n). Int
wild n @t = case n of
  Z -> usesProxy (Proxy :: Proxy t)
  _ -> 1

guarded :: foreach (n :: Nat) -> forall (t :: Tag n). Bool -> Int
guarded n @t b = case n of
  Z | b -> usesProxy (Proxy :: Proxy t)
    | otherwise -> 2
  S _ -> 1

value :: foreach (n :: Nat) -> forall (t :: Tag n). Proxy t -> Int
value n @t p = case n of
  Z -> usesProxy p
  S _ -> 1
