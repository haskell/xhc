{-# LANGUAGE DependentTypes #-}

-- | Polymorphic functions with predicate guards quantify outer type variables
-- on their synthesized #guard: companion family.
module PolyGuardSourceTableLib where

data K = K1 | K2
data R = R1 | R2

keepParam :: K -> R -> Bool
keepParam K1 R1 = True
keepParam _ _ = False

keepParamList :: forall a. [K] -> [R] -> [a] -> [a]
keepParamList [] [] [] = []
keepParamList (k : ks) (r : rs) (x : xs) =
  case keepParam k r of
    True -> x : keepParamList ks rs xs
    False -> keepParamList ks rs xs
keepParamList _ _ _ = []

dropWithExtra :: forall a b. [a] -> [K] -> [R] -> [b] -> [b]
dropWithExtra (_ : as) (k : ks) (r : rs) (x : xs) =
  case keepParam k r of
    True -> x : dropWithExtra as ks rs xs
    False -> dropWithExtra as ks rs xs
dropWithExtra _ _ _ _ = []
