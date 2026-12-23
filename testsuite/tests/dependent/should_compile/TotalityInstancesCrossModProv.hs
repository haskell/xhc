{-# LANGUAGE DependentTypes #-}

-- Provider module recording totality verdicts on DFuns and default methods.
module TotalityInstancesCrossModProv where

data Nat = Z | S Nat
data List a = Nil | Cons a (List a)

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

class Size a where
  sz :: a -> Nat

instance Size Nat where
  sz Z     = Z
  sz (S n) = S (sz n)

instance Size a => Size (List a) where
  sz Nil         = Z
  sz (Cons x xs) = plus (sz x) (sz xs)

class MyEq a where
  meq :: a -> a -> Bool
  meq x y = case mneq x y of
    True  -> False
    False -> True
  mneq :: a -> a -> Bool
  mneq x y = case meq x y of
    True  -> False
    False -> True

instance MyEq Nat where
  meq Z     Z     = True
  meq (S x) (S y) = meq x y
  meq _     _     = False

class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial"
