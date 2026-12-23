{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module PublicTableBootImportFail where

import Data.Type.Equality ((:~:) (Refl))
import PublicTableBootImportFailBoot (BootTag (..))
import PublicTableBootImportFailMid (checkBoot (..))

-- checkBoot matches on an hs-boot datatype, so its table must remain withheld
-- and open type-family reduction must fail.
type family BadBootF (t :: BootTag) (b :: Bool) :: Bool
type instance BadBootF t b = checkBoot t b

badStep :: forall (t :: BootTag) (b :: Bool). BadBootF (BS t) b :~: BadBootF t b
badStep = Refl
