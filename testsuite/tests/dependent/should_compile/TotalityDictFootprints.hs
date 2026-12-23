{-# LANGUAGE DependentTypes #-}

-- Per-method dictionary totality footprints: polymorphic callers that project
-- only total methods (directly, transitively, recursively, or through
-- superclasses and parameterized instances) stay total when unrelated methods
-- of the dictionary are partial.
module TotalityDictFootprints where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

-- Standard Prelude functions over dictionaries with partial sibling methods.
{-# TOTAL convIntToInteger #-}
convIntToInteger :: Int -> Integer
convIntToInteger x = fromIntegral x

{-# TOTAL subInt #-}
subInt :: Int -> Int -> Int
subInt x y = subtract x y

{-# TOTAL addPoly #-}
addPoly :: Num a => a -> a -> a
addPoly x y = x + y

{-# TOTAL addIntPoly #-}
addIntPoly :: Int -> Int -> Int
addIntPoly x y = addPoly x y

{-# TOTAL addWordPoly #-}
addWordPoly :: Word -> Word -> Word
addWordPoly x y = addPoly x y

-- Recursive polymorphic function forwarding its dictionary parameter.
{-# TOTAL sumFrom #-}
sumFrom :: Num a => a -> [a] -> a
sumFrom z []       = z
sumFrom z (x : xs) = x + sumFrom z xs

{-# TOTAL sumIntList #-}
sumIntList :: [Int] -> Int
sumIntList xs = sumFrom 0 xs

-- Multi-level superclass projections: Integral -> Real -> Num -> (+),
-- and Monad -> Applicative -> Functor -> fmap.
{-# TOTAL addIntegral #-}
addIntegral :: Integral a => a -> a -> a
addIntegral x y = x + y

{-# TOTAL addIntegralInt #-}
addIntegralInt :: Int -> Int -> Int
addIntegralInt x y = addIntegral x y

{-# TOTAL mapViaMonad #-}
mapViaMonad :: Monad m => (a -> b) -> m a -> m b
mapViaMonad = fmap

{-# TOTAL mapMaybeM #-}
mapMaybeM :: (a -> b) -> Maybe a -> Maybe b
mapMaybeM = mapViaMonad

-- Local multi-method class, parameterized instance, and superclass hierarchy.
class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial badOp"

instance PairOp a => PairOp [a] where
  goodOp []       = Z
  goodOp (x : xs) = plus (goodOp x) (goodOp xs)
  badOp  _        = error "partial list badOp"

class PairOp a => SubPair a where
  subBad :: a -> Nat

instance SubPair Nat where
  subBad _ = error "partial subBad"

instance SubPair a => SubPair [a] where
  subBad _ = error "partial list subBad"

{-# TOTAL useGood1 #-}
useGood1 :: PairOp a => a -> Nat
useGood1 x = goodOp x

{-# TOTAL useGood2 #-}
useGood2 :: PairOp a => a -> Nat
useGood2 x = useGood1 x

{-# TOTAL useSuperGood #-}
useSuperGood :: SubPair a => a -> Nat
useSuperGood x = goodOp x

{-# TOTAL ignorePairDict #-}
ignorePairDict :: PairOp a => a -> Nat
ignorePairDict _ = Z

{-# TOTAL callLocalFootprints #-}
callLocalFootprints :: Nat -> [Nat] -> Nat
callLocalFootprints n xs =
  plus (useGood2 n)
    (plus (useGood2 xs)
      (plus (useSuperGood n)
        (plus (useSuperGood xs) (ignorePairDict n))))
