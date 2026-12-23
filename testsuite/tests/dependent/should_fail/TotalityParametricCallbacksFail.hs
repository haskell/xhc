{-# LANGUAGE DependentTypes, GADTs, NoListTuplePuns #-}

-- Negative soundness controls for parametric higher-order callback subterm
-- extraction. Every TOTAL binding below must be rejected:
-- 1. Endomorphism callback (a -> a): combinator may re-feed callback output.
-- 2. Producer parameter (Int -> a): combinator may fabricate arbitrary a.
-- 3. Newtype wrapper container (newtype Id a = Id a): no strict size drop.
-- 4. Newly constructed container ([n]): strict subterm of [n] is n (not < n).
-- 5. GADT container equating a ~ Wrapper: breaks parametricity in a.
-- 6. Constrained combinator fabricating an element from a dictionary.
-- 7. Partially applied combinator still expecting another a argument.
-- 8. Callback returning Maybe a (scanFields-like): output carries a.
-- 9. Non-total combinator cannot justify subterm bounds.
-- 10. Under-applied SCC callback still escapes as a value.
module TotalityParametricCallbacksFail where

import GHC.List (List)

data Nat = Z | S Nat

myMap :: (a -> b) -> List a -> List b
myMap _ []       = []
myMap f (x : xs) = f x : myMap f xs

-- 1. Endomorphism callback.
endoComb :: (a -> a) -> List a -> List a
endoComb _ []      = []
endoComb f (x : _) = [f (f x)]

{-# TOTAL badEndo #-}
badEndo :: Nat -> Nat
badEndo n = case endoComb badEndo [n] of
  []    -> Z
  x : _ -> x

-- 2. Producer parameter.
prodComb :: (Nat -> a) -> (a -> b) -> List a -> List b
prodComb mk f _ = [f (mk Z)]

data Rose = Node (List Rose)

{-# TOTAL badProducer #-}
badProducer :: Rose -> Nat
badProducer (Node ts) = case prodComb (\_ -> Node ts) badProducer ts of
  []    -> Z
  x : _ -> x

-- 3. Newtype wrapper container.
newtype Id a = Id a

runId :: (a -> b) -> Id a -> b
runId f (Id x) = f x

{-# TOTAL badNewtypeLoop #-}
badNewtypeLoop :: Nat -> Nat
badNewtypeLoop n = runId badNewtypeLoop (Id n)

-- 4. Newly constructed container [n].
{-# TOTAL badFreshList #-}
badFreshList :: Nat -> Nat
badFreshList n = case myMap badFreshList [n] of
  []    -> Z
  x : _ -> x

-- 5. GADT container equating a ~ Wrapper.
data Wrapper = W (Sneaky Wrapper)

data Sneaky a where
  Sneaky :: (a ~ Wrapper) => Sneaky a

runSneaky :: (a -> b) -> Sneaky a -> b
runSneaky f Sneaky = f (W Sneaky)

{-# TOTAL badGadtSneaky #-}
badGadtSneaky :: Wrapper -> Nat
badGadtSneaky (W s) = runSneaky badGadtSneaky s

-- 6. Constrained combinator fabricating an element from a dictionary.
class HasDefault a where
  defVal :: a

instance HasDefault Rose where
  defVal = Node []

typeableComb :: HasDefault a => (a -> b) -> List a -> List b
typeableComb f _ = [f defVal]

{-# TOTAL badTypeable #-}
badTypeable :: Rose -> Nat
badTypeable (Node ts) = case typeableComb badTypeable ts of
  []    -> Z
  x : _ -> x

-- 7. Combinator taking an extra bare a argument (weak bound <=) and
--    truly partially applied combinator still expecting a.
partialComb :: (a -> b) -> List a -> a -> b
partialComb f _ x = f x

{-# TOTAL badPartialComb #-}
badPartialComb :: Rose -> Nat
badPartialComb r@(Node ts) = partialComb badPartialComb ts r

{-# TOTAL badTrulyPartialComb #-}
badTrulyPartialComb :: Rose -> Nat
badTrulyPartialComb r@(Node ts) =
  let h = partialComb badTrulyPartialComb ts
  in h r

-- 8. Callback returning Maybe a (scanFields-like).
scanLike :: (a -> Maybe a) -> List a -> Maybe a
scanLike _ []      = Nothing
scanLike f (x : _) = case f x of
  Nothing -> Nothing
  Just y  -> f y

{-# TOTAL badScanLike #-}
badScanLike :: Rose -> Maybe Rose
badScanLike (Node ts) = scanLike badScanLike ts

-- 9. Non-total combinator.
loopComb :: (a -> b) -> List a -> List b
loopComb f xs = loopComb f xs

{-# TOTAL badNonTotalComb #-}
badNonTotalComb :: Rose -> Nat
badNonTotalComb (Node ts) = case loopComb badNonTotalComb ts of
  []    -> Z
  x : _ -> x

-- 10. Under-applied SCC callback.
{-# TOTAL badUnderAppliedCb #-}
badUnderAppliedCb :: Rose -> Nat -> Nat
badUnderAppliedCb (Node ts) _ = case myMap badUnderAppliedCb ts of
  []    -> Z
  g : _ -> g Z
