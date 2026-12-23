{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module NativePatSynPrivatePragmaProv
  ( Nat(..)
  , data PubOpaque
  , data PubNoInline
  , data PubRule
  ) where

data Nat = Z | S Nat

privOpaque :: Nat -> Bool
privOpaque !n = case n of
  Z   -> True
  S _ -> False
{-# OPAQUE privOpaque #-}

pattern PubOpaque :: Nat
pattern PubOpaque <- (privOpaque -> True)

pattern PrivNI :: Nat
pattern PrivNI = Z
{-# NOINLINE PrivNI #-}

pattern PubNoInline :: Nat
pattern PubNoInline = S PrivNI

privRule :: Nat -> Bool
privRule Z         = True
privRule (S Z)     = False
privRule (S (S n)) = privRule n
{-# RULES "badPrivRule" forall x. privRule (S x) = False #-}

pattern PubRule :: Nat
pattern PubRule <- (privRule -> True)
