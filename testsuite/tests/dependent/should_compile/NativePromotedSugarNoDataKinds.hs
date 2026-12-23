{-# LANGUAGE DependentTypes, NoDataKinds, NoListTuplePuns #-}
module NativePromotedSugarNoDataKinds where

import Data.Proxy (Proxy)

-- The source contains no promoted constructor. The constructors used to
-- lower the conditional are implementation details.
type Chosen b = if b then Int else Char

identity :: forall b. Proxy b -> Chosen b -> Chosen b
identity _ x = x
