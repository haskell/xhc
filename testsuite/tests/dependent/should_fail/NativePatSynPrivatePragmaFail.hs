{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynPrivatePragmaFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynPrivatePragmaProv

gOpaque :: Nat -> Nat
gOpaque PubOpaque = Z
gOpaque n         = S n

gNoInline :: Nat -> Nat
gNoInline PubNoInline = Z
gNoInline n           = S n

gRule :: Nat -> Nat
gRule PubRule = Z
gRule n       = S n

badOpaque :: foreach (n :: Nat) -> gOpaque (S (S n)) :~: S (S (S n))
badOpaque _ = Refl

badNoInline :: foreach (n :: Nat) -> gNoInline (S (S n)) :~: S (S (S n))
badNoInline _ = Refl

badRule :: foreach (n :: Nat) -> gRule (S (S n)) :~: S (S (S n))
badRule _ = Refl
