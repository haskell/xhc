{-# LANGUAGE DependentTypes, PolyKinds #-}
module OrdinaryRepPoly where

import GHC.Exts (TYPE)

bad :: forall r (a :: TYPE r). a -> Bool
bad x = True
