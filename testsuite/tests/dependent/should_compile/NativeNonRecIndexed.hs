{-# LANGUAGE DependentTypes #-}
-- An importer reduces non-recursive functions over indexed datatypes.
module NativeNonRecIndexed where

import Data.Type.Equality ((:~:) (Refl))
import NativeNonRecIndexedProv

okParam :: forall a (x :: a). nrParam (MkBox x) :~: MkBox x
okParam = Refl

okNested :: forall n (a :: Ty n) (b :: Ty n). nrNested (Arr a b) :~: Arr b a
okNested = Refl

okRegular :: forall n (x :: Nat) (xs :: L n). nrRegular (LCons x xs) :~: LCons (S x) xs
okRegular = Refl

okGadt :: forall n (x :: Fin n). nrGadt (FS x) :~: FS (FS x)
okGadt = Refl

okConst :: forall n (t :: Ty n). nrConst t :~: Var
okConst = Refl

okIdentity :: forall n (t :: Ty n). nrIdentity t :~: t
okIdentity = Refl

okSwapLeft :: forall n (a :: Ty n) (b :: Ty n) (c :: Ty n).
              nrSwapLeft (Arr (Arr a b) c) :~: Arr (Arr b a) c
okSwapLeft = Refl
