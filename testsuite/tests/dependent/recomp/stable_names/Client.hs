{-# LANGUAGE DependentTypes #-}
module Client where

import Data.Type.Equality ((:~:) (..))
import Names

eta :: EtaS True :~: S Z
eta = Refl

four :: twice (S (S Z)) :~: S (S (S (S Z)))
four = Refl
