{-# LANGUAGE DependentTypes #-}

-- Certified functions and a refining case for NativeCertifiedCallCaseImported.
module NativeCertifiedCallCaseProv where
data Nat = Zero | Succ Nat
add :: Nat -> Nat -> Nat
add Zero m = m
add (Succ n) m = Succ (add n m)
pr :: Nat -> Nat
pr Zero = Zero
pr (Succ n) = n
data W (n :: Nat) where
  WZ :: W Zero
  WS :: W (Succ k)
showW :: W n -> String
showW WZ = "WZ"
showW WS = "WS"
-- A refining case in an exported function with an unfolding.
fP :: foreach (n :: Nat) -> W (pr n)
fP n = case pr n of
  Zero -> WZ
  Succ _ -> WS
