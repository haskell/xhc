{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module ForeachSynKindTable where

import Data.Type.Equality ((:~:) (Refl))
import ForeachSynKindTableLib

xmPickSyn :: forall (a :: Tm STy) (e :: Tm SE). pickSyn ('Repl a e) SE :~: e
xmPickSyn = Refl
