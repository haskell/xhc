{-# LANGUAGE DataKinds, DependentTypes #-}
module NativeAutoNumUncertified where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeNats.Experimental (FromNatural)
data Bad = BZero | BSucc Bad
instance Num Bad where
  (+) _ _ = BZero
  (*) _ _ = BZero
  (-) _ _ = BZero
  negate _ = BZero
  abs _ = BZero
  signum _ = BZero
  fromInteger _ = BZero
-- The instance supplies no certified FromNatural equation.
bad :: FromNatural Bad 3 :~: 'BZero
bad = Refl
