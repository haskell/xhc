{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
module Main where

-- Verify that completeRetainedCaseRows strips ParPat around both ordinary
-- constructors and peeled newtype constructors, so parenthesized patterns
-- like (Z), MkWrap (Z), and MkWrap (S k) trigger implicit retained refinement
-- when the result type is closed.
data Nat = Z | S Nat

newtype Wrap = MkWrap Nat

data Vec (n :: Nat) where
  VNil  :: Vec 'Z
  VCons :: Vec n -> Vec ('S n)

data WrapVec (w :: Wrap) where
  WVNil  :: WrapVec ('MkWrap 'Z)
  WVCons :: WrapVec ('MkWrap n) -> WrapVec ('MkWrap ('S n))

mkVec :: foreach (n :: Nat) -> Vec n
mkVec Z     = VNil
mkVec (S k) = VCons (mkVec k)

mkWrapVec :: foreach (n :: Nat) -> WrapVec ('MkWrap n)
mkWrapVec Z     = WVNil
mkWrapVec (S k) = WVCons (mkWrapVec k)

consumeNat :: foreach (n :: Nat) -> Vec n -> Int
consumeNat Z     VNil      = 10
consumeNat (S k) (VCons v) = 1 + consumeNat k v

consumeWrap :: foreach (w :: Wrap) -> WrapVec w -> Int
consumeWrap (MkWrap Z)     WVNil      = 20
consumeWrap (MkWrap (S k)) (WVCons v) = 1 + consumeWrap (MkWrap k) v

caseNatParen :: foreach (n :: Nat) -> Int
caseNatParen n = case n of
  (Z)   -> consumeNat n VNil
  (S k) -> consumeNat n (VCons (mkVec k))

caseWrapInnerParen :: foreach (w :: Wrap) -> Int
caseWrapInnerParen w = case w of
  MkWrap (Z)   -> consumeWrap w WVNil
  MkWrap (S k) -> consumeWrap w (WVCons (mkWrapVec k))

caseWrapBothParen :: foreach (w :: Wrap) -> Int
caseWrapBothParen w = case w of
  (MkWrap (Z))   -> consumeWrap w WVNil
  (MkWrap (S k)) -> consumeWrap w (WVCons (mkWrapVec k))

main :: IO ()
main =
  print ( caseNatParen Z
        , caseNatParen (S (S Z))
        , caseWrapInnerParen (MkWrap Z)
        , caseWrapInnerParen (MkWrap (S (S Z)))
        , caseWrapBothParen (MkWrap Z)
        , caseWrapBothParen (MkWrap (S Z))
        )
