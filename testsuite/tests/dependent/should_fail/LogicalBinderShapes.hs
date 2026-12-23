{-# LANGUAGE DependentTypes, GADTs, LambdaCase, LogicalTypes, PatternSynonyms, ViewPatterns #-}
-- The source forms that cannot bind a logical parameter, and the operands that are no logical argument.
-- Each form must give a source error.
module LogicalBinderShapes where

data Nat = Zero | Succ Nat
data Pair = Pair { left :: Nat, right :: Nat }

pattern One :: Nat
pattern One = Succ Zero

depth :: Nat %L -> Int
depth n = case n of { Zero -> 0; Succ _ -> 1 }

same :: Nat -> Nat
same n = n

-- A logical parameter must be a variable.
lambdaSignature, constructor, wildcard, lazy, as, signature, view, lambdaCase, synonym :: Nat %L -> Int
lambdaSignature = \(n :: Nat) -> depth n
constructor Zero = 0
constructor (Succ m) = depth m
wildcard _ = 1
lazy ~n = depth n
as n@(Succ _) = depth n
as n = depth n
signature (n :: Nat) = depth n
view (same -> n) = depth n
lambdaCase = \case { Zero -> 0; Succ _ -> 1 }
synonym One = 1
synonym _ = 0

lambdaCases :: Nat %L -> Nat %L -> Int
lambdaCases = \cases { Zero n -> depth n; _ n -> depth n }

record, fields :: Pair %L -> Int
record Pair { right = b } = depth b
fields (Pair _ b) = depth b

-- Core Lint accepts some of these arguments, such as a field of a logical scrutinee. The source does not.
guardField, caseField, letAlias, whereAlias, synonymArgument, ordinary :: Nat %L -> Int
guardField n | Succ m <- n = depth m
             | otherwise = 0
caseField n = case n of { Zero -> 0; Succ m -> depth m }
letAlias n = let m = n in depth m
whereAlias n = depth m where m = n
synonymArgument _n = depth One
ordinary n = depth (same n)

recordField :: Pair %L -> Int
recordField p = depth (right p)

programmatic :: Nat -> Int
programmatic n = depth n
