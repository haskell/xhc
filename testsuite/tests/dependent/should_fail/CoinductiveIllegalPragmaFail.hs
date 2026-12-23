{-# LANGUAGE DependentTypes, SizedTypes, TypeData, TypeFamilies #-}
module CoinductiveIllegalPragmaFail where

{-# COINDUCTIVE MyNew #-}
newtype MyNew a = MkMyNew a

{-# COINDUCTIVE MySyn #-}
type MySyn a = [a]

{-# COINDUCTIVE MyClass #-}
class MyClass a where
  myOp :: a -> a

{-# COINDUCTIVE MyFam #-}
data family MyFam a

{-# COINDUCTIVE MyTypeData #-}
type data MyTypeData = TD
