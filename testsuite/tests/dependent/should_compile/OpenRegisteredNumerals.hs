{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies, UndecidableInstances #-}
module OpenRegisteredNumerals where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeError (ErrorMessage(Text), TypeError)
import GHC.TypeNats (Nat)
import GHC.TypeNats.Experimental (FromNatural)

data Bound = Zero | Succ Bound

data Fin (n :: Bound) where
  FZ :: Fin ('Succ n)
  FS :: Fin n -> Fin ('Succ n)

type FromIndex :: Nat -> forall (n :: Bound) -> Fin n
type family FromIndex k n where
  FromIndex 0 ('Succ n) = 'FZ
  FromIndex 1 ('Succ ('Succ n)) = 'FS 'FZ
  FromIndex _ 'Zero = TypeError ('Text "Fin literal out of bounds")
  FromIndex 1 ('Succ 'Zero) = TypeError ('Text "Fin literal out of bounds")

type instance FromNatural (Fin n) k = FromIndex k n

openZero :: forall (n :: Bound). (0 :: Fin ('Succ n)) :~: 'FZ
openZero = Refl

openOne :: forall (n :: Bound). (1 :: Fin ('Succ ('Succ n))) :~: 'FS 'FZ
openOne = Refl

unknownBound :: forall (n :: Bound). Proxy (1 :: Fin ('Succ n))
unknownBound = Proxy
