{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}
{-# LANGUAGE DependentTypes #-}

-- Bindings that diverge or fail on some total input.
module NativeTotalityRejected where

import Data.List (List)
import Data.Kind (Type)
import Data.Void (Void)

data Nat = Zero | Succ Nat

-- The recursive call does not decrease.
same :: Nat -> Nat
same Zero     = Zero
same (Succ n) = same (Succ n)

-- Mutual recursion without a decrease.
ping :: Nat -> Nat
ping n = pong n

pong :: Nat -> Nat
pong n = ping n

-- Values that refer to each other.
loopA :: Nat
loopA = loopB

loopB :: Nat
loopB = loopA

-- The recursive function escapes as a value.
data Rose = Rose (List Rose)

mapR :: (a -> b) -> List a -> List b
mapR _ []       = []
mapR f (x : xs) = f x : mapR f xs

size :: Rose -> List Nat
size (Rose ts) = const (mapR (\_ -> Zero) ts) size

-- A deferred type error.
deferred :: Nat -> Nat
deferred _ = True

-- A missing record field.
data P = P { px :: Nat, py :: Nat }

missing :: P
missing = P { px = Zero }

-- A partial field selector used as a value.
data S = SA { fa :: Nat } | SB

fields :: List S -> List Nat
fields xs = mapR fa xs

-- Curry's paradox through a newtype.
newtype Bad = MkBad (Bad -> Void)

{-# NOINLINE selfApp #-}
selfApp :: Bad -> Void
selfApp b = case b of MkBad g -> g b

boom :: Void
boom = selfApp (MkBad selfApp)

-- A type-valued function whose equations GHC does not certify.
loopT :: Nat -> Type
loopT n = loopT n
