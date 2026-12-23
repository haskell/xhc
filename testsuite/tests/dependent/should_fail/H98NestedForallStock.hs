{-# LANGUAGE ExistentialQuantification #-}
-- Without DependentTypes, a second forall telescope in a Haskell 98
-- constructor is a parse error on its forall token.
-- See checkConForallNesting in GHC.Parser.
module H98NestedForallStock where

data T = forall a. forall b. MkT a b
