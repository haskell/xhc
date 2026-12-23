{-# LANGUAGE DependentTypes #-}
module OpenTypeEvalO0 where

import Data.Type.Equality ((:~:) (..))
import OpenTypeEvalO0Def
  ( Nat (..)
  , two (..)
  , four (..)
  , applyTwice (..)
  , noInlineWrap (..)
  , secret
  )

pTwo :: two :~: S (S Z)
pTwo = Refl

pFour :: four :~: S (S (S (S Z)))
pFour = Refl

pApplyTwice :: forall (n :: Nat). applyTwice S n :~: S (S n)
pApplyTwice = Refl

pNoInline :: forall (n :: Nat). noInlineWrap n :~: S n
pNoInline = Refl

useSecret :: foreach (n :: Nat) -> n :~: secret -> Nat
useSecret _ Refl = Z

pSecret :: Nat
pSecret = useSecret secret Refl
