{-# LANGUAGE Haskell2010, DataKinds, NoDependentTypes, TypeFamilies, TypeOperators #-}
{-# OPTIONS_GHC -fplugin=EvalPlugin -fplugin-opt=EvalPlugin:ordinary #-}
module EvalPluginEmpty where

import Data.Proxy (Proxy(..))
import EvalPluginFamilies (ExternalIdentity)

-- Ordinary solving matches b to the stuck family application. The
-- equality is a Wanted at the call site.
observe :: ExternalIdentity 'True ~ b => Proxy b -> Bool
observe _ = True

value :: Bool
value = observe Proxy
