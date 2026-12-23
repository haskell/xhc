{-# LANGUAGE DependentTypes, PolyKinds #-}
module RepPoly where

import GHC.Exts (TYPE)

bad :: forall r (a :: TYPE r). foreach (x :: a) -> Bool
bad x = True
