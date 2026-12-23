{-# LANGUAGE DependentTypes #-}

-- This test guards evidence that decides type equality at run time. The
-- positivity check accepts T, because T occurs only as the result of the field.
-- But `cast` can find out that `a` is T, so `h` gives its own argument back and
-- `g (C h)` loops. Positivity cannot see this. The proof must stay rejected for
-- another reason: today `cast` is not verified as total. If `Typeable`, `cast`
-- or `eqTypeRep` becomes total, first find a rule that rejects this program.
-- See L22 in docs/dependent-haskell/LIMITATIONS.md.
module TotalityTypeEqualityEvidenceFail where

import Data.Typeable (Typeable, cast)

data T = L | C (forall a. Typeable a => a -> T)

g :: T -> ()
g L     = ()
g (C f) = g (f (C f))

h :: Typeable a => a -> T
h x = case cast x of
  Just t  -> t
  Nothing -> L

{-# TOTAL bad #-}
bad :: ()
bad = g (C h)
