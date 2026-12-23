{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

module RetainedSortPick where

import Data.Type.Equality ((:~:) (Refl))
import RetainedSortPickLib

okT :: forall (a :: T) (e :: T). pickT STy ('ReplT a e) :~: a
okT = Refl

badPick :: forall (a :: Tm STy) (e :: Tm SE). pick STy ('Repl a e) :~: a
badPick = Refl
