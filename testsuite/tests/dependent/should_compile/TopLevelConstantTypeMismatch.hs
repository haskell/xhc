{-# LANGUAGE DependentTypes #-}

-- Check that an imported 0-ary top-level constant has the same type-level
-- representation in signatures and in retained value applications, whether
-- written qualified or unqualified, and whether exported with (..) or plain.
module TopLevelConstantTypeMismatch where

import Data.Type.Equality ((:~:) (..))
import TopLevelConstantTypeMismatchDef (B (..), c, d)
import qualified TopLevelConstantTypeMismatchDef as Def

useQualExported :: foreach (b :: Def.B) -> b :~: Def.c -> Def.B
useQualExported _ Refl = Def.X

useQualPlain :: foreach (b :: Def.B) -> b :~: Def.d -> Def.B
useQualPlain _ Refl = Def.Y

useUnqualExported :: foreach (b :: B) -> b :~: c -> B
useUnqualExported _ Refl = X

useUnqualPlain :: foreach (b :: B) -> b :~: d -> B
useUnqualPlain _ Refl = Y

okQualExported :: Def.B
okQualExported = useQualExported Def.c Refl

okQualPlain :: Def.B
okQualPlain = useQualPlain Def.d Refl

okUnqualExported :: B
okUnqualExported = useUnqualExported c Refl

okUnqualPlain :: B
okUnqualPlain = useUnqualPlain d Refl

okCrossQual :: Def.B
okCrossQual = useQualExported c Refl

okCrossUnqual :: B
okCrossUnqual = useUnqualPlain Def.d Refl
