{-# LANGUAGE DependentTypes, SizedTypes, TypeFamilies #-}
module SizedNonInspectionFail where

import GHC.Size

-- Parametric non-inspection of Size: type families cannot match Size constructors
-- or repeat Size variables non-linearly.
type family BadMatch (i :: Size) where
  BadMatch Size0 = Int

type family BadNonLin (i :: Size) (j :: Size) where
  BadNonLin i i = Int
