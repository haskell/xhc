{-# LANGUAGE DependentTypes #-}

-- Total bindings that -Wnon-total must accept without a warning.
module NativeTotalityAccepted where

import Data.List (List)

data Nat = Zero | Succ Nat

-- A lexicographic order.
ack :: Nat -> Nat -> Nat
ack Zero     n        = Succ n
ack (Succ m) Zero     = ack m (Succ Zero)
ack (Succ m) (Succ n) = ack m (ack (Succ m) n)

-- The recursive call swaps the arguments.
swapDec :: Nat -> Nat -> Nat
swapDec Zero     b = b
swapDec (Succ a) b = swapDec b a

-- Mutual recursion.
evenN :: Nat -> Bool
evenN Zero     = True
evenN (Succ n) = oddN n

oddN :: Nat -> Bool
oddN Zero     = False
oddN (Succ n) = evenN n

-- A recursive local helper.
len :: List a -> Nat
len xs = go xs
  where
    go []       = Zero
    go (_ : ys) = Succ (go ys)

-- A recursive local helper that passes a captured subterm back.
back :: Nat -> Nat -> Nat
back Zero     acc = acc
back (Succ n) acc = go acc
  where
    go :: Nat -> Nat
    go Zero     = back n Zero
    go (Succ a) = go a

-- A function parameter. The binding is total when its arguments are.
mapL :: (a -> b) -> List a -> List b
mapL _ []       = []
mapL f (x : xs) = f x : mapL f xs

-- A newtype.
newtype Wrap = Wrap Nat

unwrap :: Wrap -> Nat
unwrap (Wrap n) = n

-- An application of a function-typed field is smaller than the value.
data Inf = Leaf | Node (Nat -> Inf)

count :: Inf -> Nat
count Leaf     = Zero
count (Node f) = Succ (count (f Zero))

-- A constructor argument that is smaller in one field.
data Pair = Pair Nat Nat

firstDown :: Pair -> Nat
firstDown (Pair a b) = case a of
  Zero    -> b
  Succ a' -> firstDown (Pair a' b)

-- Guards that cover every case, and a point-free definition.
isZero :: Nat -> Bool
isZero Zero     = True
isZero (Succ _) = False

pos :: Nat -> Bool
pos n | isZero n  = False
      | otherwise = True

incr :: Nat -> Nat
incr = Succ
