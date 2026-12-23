{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, InstanceSigs, TemplateHaskell #-}
-- The second group must not get a family of the first group. All errors are in
-- the second group, because GHC stops after a group with errors.
module SynthNamesGroupsFail where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (Matchability (..))
import SynthNamesGroupsLib

first
  :: forall (f :: Nat %Matchable -> Nat %Matchable -> Nat %Matchable -> Nat %Matchable -> Q)
            (a :: Nat) (b :: Nat)
  . k (f a b a) True :~: f a b a Z
first = Refl

class D a where
  method :: Proxy a -> Proxy (case True of { True -> Int; False -> Bool })

$(pure [])

-- The left side is f a b b Z.
wrongEta
  :: forall (f :: Nat %Matchable -> Nat %Matchable -> Nat %Matchable -> Nat %Matchable -> Q)
            (a :: Nat) (b :: Nat)
  . k (f a b b) True :~: f a b a Z
wrongEta = Refl

-- The source of caseChar and localChar says Char.
wrongCase :: Proxy Int
wrongCase = caseChar (Proxy :: Proxy True)

wrongLocal :: Proxy Int
wrongLocal = localChar (Proxy :: Proxy True)

-- The class says Int.
instance D Word where
  method :: Proxy Word -> Proxy (case True of { True -> Char; False -> Bool })
  method _ = Proxy
