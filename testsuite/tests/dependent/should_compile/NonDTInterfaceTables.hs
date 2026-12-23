-- | A module without DependentTypes. Its interface has no source tables,
-- so a body change at -O0 keeps the ABI hash.
module NonDTInterfaceTables (Nat (..), Box (..), notP, swapP, appL, dec) where

data Nat = Zero | Succ Nat

data Box a = Box a

instance Functor Box where
  fmap f (Box x) = Box (f x)

notP :: Bool -> Bool
notP True = False
notP False = True

swapP :: (a, b) -> (b, a)
swapP (x, y) = (y, x)

appL :: [a] -> [a] -> [a]
appL [] ys = ys
appL (x : xs) ys = x : appL xs ys

dec :: Nat -> Nat
dec Zero = Zero
dec (Succ n) = n
