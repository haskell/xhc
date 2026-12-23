{-# LANGUAGE AllowAmbiguousTypes, DeriveGeneric, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- An equation gives a type of kind Type, so its right side is not large. But it
-- applies the type constructor inside the pattern to the pattern itself.
module TotalityLargeProjectionDiagFail where

import Data.Kind (Type)
import Data.Type.Equality (sym, (:~:) (..))
import GHC.Generics (Generic (..), K1 (..), M1 (..))

type Falso = Int :~: Bool

move :: forall (t :: Type -> Type) a b. a :~: b -> t a -> t b
move Refl x = x

-- 1. The datatype does not store the type.
data Fix1 (f :: Type -> Type)
type family Diag (a :: Type) :: Type
type instance Diag (Fix1 f) = f (Fix1 f)

data R1 a = forall (t :: Type -> Type). MkR1 (a :~: Fix1 t) (t a)
data N1 a = MkN1 (R1 a -> Falso)

up1 :: forall t. t (Fix1 t) -> Diag (Fix1 t)
up1 n = n

down1 :: Diag (Fix1 N1) -> N1 (Fix1 N1)
down1 n = n

rewrite1 :: a :~: b -> Diag a -> Diag b
rewrite1 Refl x = x

not1 :: R1 (Fix1 N1) -> Falso
not1 r = case r of
  MkR1 e n -> case down1 (rewrite1 (sym e) (up1 (move e n))) of MkN1 k -> k r

{-# TOTAL bad1 #-}
bad1 :: Falso
bad1 = not1 (MkR1 Refl (MkN1 not1))

-- 2. The datatype stores the type, so the datatype is non-positive. The derived
-- Rep gives the field. Each conversion is rejected, not only the proof.
data Fix2 (f :: Type -> Type) = MkFix2 (f (Fix2 f)) deriving Generic

data R2 a = forall (t :: Type -> Type). MkR2 (a :~: Fix2 t) (t a)
data N2 a = MkN2 (R2 a -> Falso)

{-# TOTAL up2 #-}
up2 :: forall t. t (Fix2 t) -> Rep (Fix2 t) ()
up2 n = M1 (M1 (M1 (K1 n)))

{-# TOTAL down2 #-}
down2 :: Rep (Fix2 N2) () -> N2 (Fix2 N2)
down2 (M1 (M1 (M1 (K1 n)))) = n

rewrite2 :: a :~: b -> Rep a x -> Rep b x
rewrite2 Refl x = x

not2 :: R2 (Fix2 N2) -> Falso
not2 r = case r of
  MkR2 e n -> case down2 (rewrite2 (sym e) (up2 (move e n))) of MkN2 k -> k r

{-# TOTAL bad2 #-}
bad2 :: Falso
bad2 = not2 (MkR2 Refl (MkN2 not2))

-- 3. The same, with Rep behind another family.
type family Wrap (a :: Type) :: Type where Wrap a = Rep a ()

{-# TOTAL up3 #-}
up3 :: forall t. t (Fix2 t) -> Wrap (Fix2 t)
up3 n = M1 (M1 (M1 (K1 n)))

{-# TOTAL down3 #-}
down3 :: Wrap (Fix2 N2) -> N2 (Fix2 N2)
down3 (M1 (M1 (M1 (K1 n)))) = n

rewrite3 :: a :~: b -> Wrap a -> Wrap b
rewrite3 Refl x = x

not3 :: R2 (Fix2 N2) -> Falso
not3 r = case r of
  MkR2 e n -> case down3 (rewrite3 (sym e) (up3 (move e n))) of MkN2 k -> k r

{-# TOTAL bad3 #-}
bad3 :: Falso
bad3 = not3 (MkR2 Refl (MkN2 not3))

-- 4. The end types of the cast do not show the non-positive datatype. Only the
-- local equality mentions it.
{-# TOTAL viaGiven #-}
viaGiven :: forall t a. a :~: Fix2 t -> t a -> Rep a ()
viaGiven Refl n = M1 (M1 (M1 (K1 n)))
