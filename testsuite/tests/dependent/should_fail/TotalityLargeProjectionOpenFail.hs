{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- An equation takes the type constructor back, and the program uses it only in
-- casts. No declaration mentions the family, and no equality is taken apart.
module TotalityLargeProjectionOpenFail where

import Data.Kind (Type)
import Data.Type.Equality (sym, (:~:) (..))

type Falso = Int :~: Bool

data D (g :: Type -> Type)
data R a = forall (t :: Type -> Type). MkR (a :~: D t) (t a)
data N a = MkN (R a -> Falso)

-- 1. A closed family.
type family Un1 (a :: Type) :: Type -> Type where Un1 (D g) = g

up1 :: forall t x. t x -> Un1 (D t) x
up1 n = n

rewrite1 :: forall a b x. a :~: b -> Un1 a x -> Un1 b x
rewrite1 Refl y = y

down1 :: forall x. Un1 (D N) x -> N x
down1 n = n

not1 :: R (D N) -> Falso
not1 r = case r of
  MkR e n -> case down1 (rewrite1 @(D _) @(D N) @(D N) (sym e) (up1 n)) of MkN k -> k r

{-# TOTAL bad1 #-}
bad1 :: Falso
bad1 = not1 (MkR Refl (MkN not1))

-- 2. An open family.
type family Un2 (a :: Type) :: Type -> Type
type instance Un2 (D g) = g

up2 :: forall t x. t x -> Un2 (D t) x
up2 n = n

rewrite2 :: forall a b x. a :~: b -> Un2 a x -> Un2 b x
rewrite2 Refl y = y

down2 :: forall x. Un2 (D N) x -> N x
down2 n = n

not2 :: R (D N) -> Falso
not2 r = case r of
  MkR e n -> case down2 (rewrite2 @(D _) @(D N) @(D N) (sym e) (up2 n)) of MkN k -> k r

{-# TOTAL bad2 #-}
bad2 :: Falso
bad2 = not2 (MkR Refl (MkN not2))

-- 3. A closed family behind another family.
type family Inner (a :: Type) :: Type -> Type where Inner (D g) = g
type family Un3 (a :: Type) :: Type -> Type where Un3 a = Inner a

up3 :: forall t x. t x -> Un3 (D t) x
up3 n = n

rewrite3 :: forall a b x. a :~: b -> Un3 a x -> Un3 b x
rewrite3 Refl y = y

down3 :: forall x. Un3 (D N) x -> N x
down3 n = n

not3 :: R (D N) -> Falso
not3 r = case r of
  MkR e n -> case down3 (rewrite3 @(D _) @(D N) @(D N) (sym e) (up3 n)) of MkN k -> k r

{-# TOTAL bad3 #-}
bad3 :: Falso
bad3 = not3 (MkR Refl (MkN not3))

-- 4. The pattern of kind Type gives a type constructor with two arguments.
data C (hom :: Type -> Type -> Type) (a :: Type)
type family Hom (a :: Type) (b :: Type)
type instance Hom (C hom a) b = hom a b

{-# TOTAL fromHom #-}
fromHom :: Hom (C hom a) b -> hom a b
fromHom x = x

-- 5. A family that splits an application at every kind. These uses split a type.
type family Split (w :: a -> p) (q :: p) :: (a -> p, a) where Split w (f x) = '(f, x)
type family Second (q :: (a, b)) :: b where Second '(x, y) = y
type Un5 (a :: Type) = (Second (Split D a) :: Type -> Type)

up5 :: forall t x. t x -> Un5 (D t) x
up5 n = n

rewrite5 :: forall a b x. a :~: b -> Un5 a x -> Un5 b x
rewrite5 Refl y = y

down5 :: forall x. Un5 (D N) x -> N x
down5 n = n

not5 :: R (D N) -> Falso
not5 r = case r of
  MkR e n -> case down5 (rewrite5 @(D _) @(D N) @(D N) (sym e) (up5 n)) of MkN k -> k r

{-# TOTAL bad5 #-}
bad5 :: Falso
bad5 = not5 (MkR Refl (MkN not5))

-- 6. The kind of the use is a variable, so a caller can choose a large one.
{-# TOTAL poly6 #-}
poly6 :: forall k (w :: k -> Type) (x :: k). Second (Split w (w x)) :~: x
poly6 = Refl
