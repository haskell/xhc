{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-totality -Werror=non-total #-}

-- | Regression test: certifyLogicalResultBinds in CoreTidy must stay linear
-- on a dense DAG of non-exported local helpers instead of re-walking shared
-- helpers exponentially at every call site.
module TotalityLogicalCertifyDag (Nat (..), dagTop) where

data Nat = Z | S Nat

h0 :: Nat -> Nat
h0 Z     = Z
h0 (S n) = S n

h1, h2, h3, h4, h5, h6, h7, h8, h9, h10 :: Nat -> Nat
h11, h12, h13, h14, h15, h16, h17, h18, h19, h20 :: Nat -> Nat
h21, h22, h23, h24, h25, h26, h27, h28, h29, h30 :: Nat -> Nat
h31, h32, h33, h34, h35 :: Nat -> Nat

h1  n = case n of { Z -> h0  Z; S m -> case h0  m of { Z -> h0  Z; S r -> S r } }
h2  n = case n of { Z -> h1  Z; S m -> case h1  m of { Z -> h1  Z; S r -> S r } }
h3  n = case n of { Z -> h2  Z; S m -> case h2  m of { Z -> h2  Z; S r -> S r } }
h4  n = case n of { Z -> h3  Z; S m -> case h3  m of { Z -> h3  Z; S r -> S r } }
h5  n = case n of { Z -> h4  Z; S m -> case h4  m of { Z -> h4  Z; S r -> S r } }
h6  n = case n of { Z -> h5  Z; S m -> case h5  m of { Z -> h5  Z; S r -> S r } }
h7  n = case n of { Z -> h6  Z; S m -> case h6  m of { Z -> h6  Z; S r -> S r } }
h8  n = case n of { Z -> h7  Z; S m -> case h7  m of { Z -> h7  Z; S r -> S r } }
h9  n = case n of { Z -> h8  Z; S m -> case h8  m of { Z -> h8  Z; S r -> S r } }
h10 n = case n of { Z -> h9  Z; S m -> case h9  m of { Z -> h9  Z; S r -> S r } }
h11 n = case n of { Z -> h10 Z; S m -> case h10 m of { Z -> h10 Z; S r -> S r } }
h12 n = case n of { Z -> h11 Z; S m -> case h11 m of { Z -> h11 Z; S r -> S r } }
h13 n = case n of { Z -> h12 Z; S m -> case h12 m of { Z -> h12 Z; S r -> S r } }
h14 n = case n of { Z -> h13 Z; S m -> case h13 m of { Z -> h13 Z; S r -> S r } }
h15 n = case n of { Z -> h14 Z; S m -> case h14 m of { Z -> h14 Z; S r -> S r } }
h16 n = case n of { Z -> h15 Z; S m -> case h15 m of { Z -> h15 Z; S r -> S r } }
h17 n = case n of { Z -> h16 Z; S m -> case h16 m of { Z -> h16 Z; S r -> S r } }
h18 n = case n of { Z -> h17 Z; S m -> case h17 m of { Z -> h17 Z; S r -> S r } }
h19 n = case n of { Z -> h18 Z; S m -> case h18 m of { Z -> h18 Z; S r -> S r } }
h20 n = case n of { Z -> h19 Z; S m -> case h19 m of { Z -> h19 Z; S r -> S r } }
h21 n = case n of { Z -> h20 Z; S m -> case h20 m of { Z -> h20 Z; S r -> S r } }
h22 n = case n of { Z -> h21 Z; S m -> case h21 m of { Z -> h21 Z; S r -> S r } }
h23 n = case n of { Z -> h22 Z; S m -> case h22 m of { Z -> h22 Z; S r -> S r } }
h24 n = case n of { Z -> h23 Z; S m -> case h23 m of { Z -> h23 Z; S r -> S r } }
h25 n = case n of { Z -> h24 Z; S m -> case h24 m of { Z -> h24 Z; S r -> S r } }
h26 n = case n of { Z -> h25 Z; S m -> case h25 m of { Z -> h25 Z; S r -> S r } }
h27 n = case n of { Z -> h26 Z; S m -> case h26 m of { Z -> h26 Z; S r -> S r } }
h28 n = case n of { Z -> h27 Z; S m -> case h27 m of { Z -> h27 Z; S r -> S r } }
h29 n = case n of { Z -> h28 Z; S m -> case h28 m of { Z -> h28 Z; S r -> S r } }
h30 n = case n of { Z -> h29 Z; S m -> case h29 m of { Z -> h29 Z; S r -> S r } }
h31 n = case n of { Z -> h30 Z; S m -> case h30 m of { Z -> h30 Z; S r -> S r } }
h32 n = case n of { Z -> h31 Z; S m -> case h31 m of { Z -> h31 Z; S r -> S r } }
h33 n = case n of { Z -> h32 Z; S m -> case h32 m of { Z -> h32 Z; S r -> S r } }
h34 n = case n of { Z -> h33 Z; S m -> case h33 m of { Z -> h33 Z; S r -> S r } }
h35 n = case n of { Z -> h34 Z; S m -> case h34 m of { Z -> h34 Z; S r -> S r } }

{-# TOTAL dagTop #-}
dagTop :: Nat -> Nat
dagTop Z     = h35 Z
dagTop (S n) = S (dagTop n)
