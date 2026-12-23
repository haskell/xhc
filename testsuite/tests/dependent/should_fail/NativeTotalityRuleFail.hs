{-# LANGUAGE DependentTypes #-}

-- A rewrite rule can replace a call when GHC optimises.
module NativeTotalityRuleFail where

data Nat = Zero | Succ Nat

-- The rule makes f loop: f (Succ n) = g n = f (Succ n).
{-# NOINLINE f #-}
f :: Nat -> Nat
f Zero     = Zero
f (Succ n) = g n

{-# NOINLINE g #-}
g :: Nat -> Nat
g n = n

{-# RULES "loop" forall n. g n = f (Succ n) #-}

-- The rule makes add fail.
{-# NOINLINE add #-}
add :: Nat -> Nat -> Nat
add Zero     n = n
add (Succ m) n = Succ (add m n)

{-# RULES "lie" forall n. add n Zero = error "rule fired" #-}

-- Control: a rule that is never active.
{-# NOINLINE h #-}
h :: Nat -> Nat
h n = n

{-# RULES "off" [~] forall n. h n = Zero #-}
