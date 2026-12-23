{-# LANGUAGE DependentTypes #-}
-- Source tables of a Char case and of a large elimination over constructors
-- with retained fields. A field type can mention an earlier retained field.
-- Both tables read the fields as a telescope, so they work for constructors
-- with flat field types (R) and for the others (D). A large elimination gets
-- a table at the root (big, bigD) and under an ordinary constructor (big2).
-- A Char case can return a GADT value in a field (fromCharD, fromCharW).
-- See Note [Retained constructor field telescopes] in GHC.Core.DataCon,
-- Note [Large eliminations over retained constructors] in
-- GHC.Tc.Gen.SourceTable and
-- Note [Retained constructors in character case results] in
-- GHC.Core.CharCase.
-- These used to panic in dataConInstOrigArgTys.
module RetainedConFlatFields where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- Flat field types.
data R where
  MkR :: foreach (n :: Nat) -> Bool -> R

-- A field type mentions the retained field.
data D where
  MkD :: foreach (n :: Nat) -> Vec n Bool -> D

-- A Char case whose results are retained constructors.
fromChar :: Char -> R
fromChar c = case c of
  'a' -> MkR Z True
  'b' -> MkR (S Z) False
  _   -> MkR Z False

-- The same under an ordinary constructor.
fromCharMaybe :: Char -> Maybe R
fromCharMaybe c = case c of
  'a' -> Just (MkR Z True)
  _   -> Nothing

fromCharD :: Char -> D
fromCharD c = case c of
  'a' -> MkD Z VNil
  _   -> MkD (S Z) (VCons True VNil)

-- A retained constructor whose other field has a vanilla constructor.
data P (n :: Nat) = P Bool

data DP where
  MkDP :: foreach (n :: Nat) -> P n -> DP

fromCharDP :: Char -> DP
fromCharDP c = case c of
  'a' -> MkDP Z (P True)
  _   -> MkDP (S Z) (P False)

-- A GADT value under an ordinary constructor, with no retained field.
data W = W (Vec Z Bool)

fromCharW :: Char -> W
fromCharW c = case c of
  'a' -> W VNil
  _   -> W VNil

-- Large eliminations.
big :: R -> Type
big (MkR _ True) = Int
big (MkR _ False) = Bool

data Wrap = Wrap R | NoWrap

big2 :: Wrap -> Type
big2 (Wrap (MkR _ _)) = Int
big2 NoWrap = Bool

bigD :: D -> Type
bigD (MkD _ _) = Int

-- The large elimination with a nested retained constructor reduces.
x :: big2 ('Wrap (MkR Z True))
x = 5

y :: big2 'NoWrap
y = True

-- The large eliminations at the root reduce.
bigTrue :: big (MkR Z True) :~: Int
bigTrue = Refl

bigFalse :: forall (n :: Nat). big (MkR n False) :~: Bool
bigFalse = Refl

bigDCons :: bigD (MkD (S Z) (VCons True VNil)) :~: Int
bigDCons = Refl

-- The Char cases reduce.
fromCharA :: fromChar 'a' :~: MkR Z True
fromCharA = Refl

fromCharDA :: fromCharD 'a' :~: MkD Z VNil
fromCharDA = Refl

fromCharDOther :: fromCharD 'q' :~: MkD (S Z) (VCons True VNil)
fromCharDOther = Refl

fromCharDPA :: fromCharDP 'a' :~: MkDP Z ('P True)
fromCharDPA = Refl

fromCharWA :: fromCharW 'a' :~: 'W VNil
fromCharWA = Refl
