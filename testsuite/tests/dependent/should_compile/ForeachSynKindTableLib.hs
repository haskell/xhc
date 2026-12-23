{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- A visible foreach signature wrapped in a type synonym must still match
-- its source table kind via coreFullView in sourceTableKind.
module ForeachSynKindTableLib where

import Data.Type.Equality ((:~:) (Refl))

data Sort = STy | SE

data Tm (s :: Sort) where
  Var :: Tm s

data Repl = Repl (Tm STy) (Tm SE)

type PickSig = Repl -> foreach (s :: Sort) -> Tm s

pickSyn :: PickSig
pickSyn (Repl a _) STy = a
pickSyn (Repl _ e) SE  = e

inPickSyn :: forall (a :: Tm STy) (e :: Tm SE). pickSyn ('Repl a e) STy :~: a
inPickSyn = Refl
