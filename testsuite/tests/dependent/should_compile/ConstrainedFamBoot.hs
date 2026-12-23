{-# LANGUAGE DependentTypes, ListTuplePuns, TypeFamilies #-}
module ConstrainedFamBoot where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import ConstrainedFamBootA
import ConstrainedFamBootUse

pAssoc :: Elem [Bool] :~: Bool
pAssoc = Refl

pOpen :: ElemTop [Bool] :~: Bool
pOpen = Refl

pClosed :: DelegateTop [Bool] :~: Bool
pClosed = Refl

pAll :: (Proxy [Bool], Proxy [Bool], Proxy [Bool])
pAll = (useAssoc (Proxy :: Proxy Bool), useOpen (Proxy :: Proxy Bool), useClosed (Proxy :: Proxy Bool))
