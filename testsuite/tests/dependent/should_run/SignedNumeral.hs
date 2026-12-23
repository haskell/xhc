{-# LANGUAGE DependentTypes, TypeFamilies #-}
module SignedNumeral (Signed(..), fromSigned (..), toSigned, Parity(..)) where

import GHC.TypeNats.Experimental (FromNatural)
import Numeric.Natural (Natural)

data Signed = Negative Natural | Nonnegative Natural
  deriving (Eq, Show)

type instance FromNatural Signed n = 'Nonnegative n

fromSigned :: Integer -> Signed
fromSigned n
  | n < 0 = Negative (fromInteger (negate n - 1))
  | otherwise = Nonnegative (fromInteger n)

toSigned :: Signed -> Integer
toSigned (Negative m) = negate (toInteger m + 1)
toSigned (Nonnegative m) = toInteger m

instance Num Signed where
  x + y = fromSigned (toSigned x + toSigned y)
  x - y = fromSigned (toSigned x - toSigned y)
  x * y = fromSigned (toSigned x * toSigned y)
  negate x = fromSigned (negate (toSigned x))
  abs x = fromSigned (abs (toSigned x))
  signum x = fromSigned (signum (toSigned x))
  fromInteger = fromSigned

data Parity = Parity Bool

instance Num Parity where
  Parity x + Parity y = Parity (x /= y)
  x - y = x + y
  Parity x * Parity y = Parity (x && y)
  negate = id
  abs = id
  signum = id
  fromInteger n = Parity (odd n)
