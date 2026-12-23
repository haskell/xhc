{-# LANGUAGE DependentTypes, TypeFamilies #-}
module ConstrainedFamBootUse where

import {-# SOURCE #-} ConstrainedFamBootA
import Data.Proxy (Proxy (..))

useAssoc :: Collects c => Proxy (Elem c) -> Proxy c
useAssoc _ = Proxy

useOpen :: Collects c => Proxy (ElemTop c) -> Proxy c
useOpen _ = Proxy

useClosed :: Collects c => Proxy (DelegateTop c) -> Proxy c
useClosed _ = Proxy
