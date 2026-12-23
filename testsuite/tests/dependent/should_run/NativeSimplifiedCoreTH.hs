{-# LANGUAGE DependentTypes, TemplateHaskell #-}
module NativeSimplifiedCoreTH where

import Language.Haskell.TH.Syntax (lift)
import NativeSimplifiedCoreProv

splicedVal :: Int
splicedVal = $(let n1 = S Z
                   n2 = S (S Z)
                   inc :: Nat -> Nat
                   inc x = S x
                   s = vecSum (replicateVec (add n1 n2) 10)
                     + vecSum (refineCall inc n1)
                     + vecSum (refineSourceCall n1 n2)
                     + unpackSum (packVec n2 5)
               in lift s)
