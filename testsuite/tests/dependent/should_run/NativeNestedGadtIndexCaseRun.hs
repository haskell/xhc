{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, TypeOperators #-}
{-# OPTIONS_GHC -Wno-inaccessible-code -Wno-overlapping-patterns #-}
module Main where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Void (Void)

data Nat = Z | S Nat

data Pair = Nat :* Nat

newtype PairWrap = MkPairWrap Pair

data In (p :: a) (xs :: [a]) where
  Here  :: In p (p : ps)
  There :: In p ps -> In p (q : ps)

dupN :: Nat -> [Nat] -> [Nat]
dupN _ []       = []
dupN x (_ : ys) = x : dupN x ys

dupP :: Nat -> [Pair] -> [Pair]
dupP _ []               = []
dupP x ((_ :* z) : ys) = (x :* z) : dupP x ys

dupPW :: Nat -> [PairWrap] -> [PairWrap]
dupPW _ []                         = []
dupPW x (MkPairWrap (_ :* z) : ys) = MkPairWrap (x :* z) : dupPW x ys

noEmpty :: In p '[] -> Void
noEmpty m = case m of {}

-- 1. Nat elements (previously failed -dcore-lint on generalized CoVar-dependent Given).
outVoidNat :: foreach (x :: Nat) -> foreach (ys :: [Nat]) -> In k (dupN x ys) -> k :~: x
outVoidNat x ys m = case m of
  Here    -> case ys of { [] -> case noEmpty m of {}; _ : _   -> Refl }
  There t -> case ys of { [] -> case noEmpty m of {}; _ : ys' -> outVoidNat x ys' t }

-- 2. Pair elements with 2-level nested pattern (previously GHC-83605 on m ~ Here).
outVoidPair :: foreach (x :: Nat) -> foreach (ys :: [Pair]) -> In (k :* z) (dupP x ys) -> k :~: x
outVoidPair x ys m = case m of
  Here    -> case ys of { [] -> case noEmpty m of {}; (_ :* _) : _   -> Refl }
  There t -> case ys of { [] -> case noEmpty m of {}; (_ :* _) : ys' -> outVoidPair x ys' t }

-- 3. Two-step nested case on Pair elements (previously failed -dcore-lint).
outVoidTwoStep :: foreach (x :: Nat) -> foreach (ys :: [Pair]) -> In (k :* z) (dupP x ys) -> k :~: x
outVoidTwoStep x ys m = case m of
  Here -> case ys of
    []    -> case noEmpty m of {}
    p : _ -> case p of { _ :* _ -> Refl }
  There t -> case ys of
    []      -> case noEmpty m of {}
    p : ys' -> case p of { _ :* _ -> outVoidTwoStep x ys' t }

-- 4. CoVar-free 2-level nested pattern with Proxy m.
outProxy2 :: foreach (x :: Nat) -> foreach (ys :: [Pair])
          -> foreach (m :: In (k :* z) (dupP x ys)) -> Proxy m -> Int
outProxy2 _ ys _ pm = case ys of
  []           -> 0
  (_ :* _) : _ -> case pm of Proxy -> 2

-- 5. CoVar-free 3-level nested pattern with Proxy m.
outProxy3 :: foreach (x :: Nat) -> foreach (ys :: [Pair])
          -> foreach (m :: In (k :* z) (dupP x ys)) -> Proxy m -> Int
outProxy3 _ ys _ pm = case ys of
  []             -> 0
  (Z   :* _) : _ -> case pm of Proxy -> 30
  (S _ :* _) : _ -> case pm of Proxy -> 31

-- 6. CoVar-free newtype + data nested pattern with Proxy m.
outProxyNewtype :: foreach (x :: Nat) -> foreach (ys :: [PairWrap])
                -> foreach (m :: In (MkPairWrap (k :* z)) (dupPW x ys)) -> Proxy m -> Int
outProxyNewtype _ ys _ pm = case ys of
  []                       -> 0
  MkPairWrap (_ :* _) : _ -> case pm of Proxy -> 4

main :: IO ()
main = do
  let m3 :: In (S Z :* S Z) (dupP (S Z) [Z :* S Z, S Z :* Z])
      m3 = Here
      m3b :: In (S Z :* Z) (dupP (S Z) '[S Z :* Z])
      m3b = Here
      m4 :: In (MkPairWrap (S Z :* S Z)) (dupPW (S Z) '[MkPairWrap (Z :* S Z)])
      m4 = Here
  case ( outVoidNat (S Z) [Z, S (S Z)] (There Here)
       , outVoidPair (S Z) [Z :* S Z, S Z :* Z] (There Here)
       , outVoidTwoStep (S Z) [Z :* S Z, S Z :* Z] (There Here) ) of
    (Refl, Refl, Refl) -> putStrLn "eq-ok"
  print ( outProxy2 (S Z) [Z :* S Z, S Z :* Z] m3 Proxy
        , outProxy3 (S Z) [Z :* S Z, S Z :* Z] m3 Proxy
        , outProxy3 (S Z) [S Z :* Z] m3b Proxy
        , outProxyNewtype (S Z) [MkPairWrap (Z :* S Z)] m4 Proxy )
