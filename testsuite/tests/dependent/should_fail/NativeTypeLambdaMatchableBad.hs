{-# LANGUAGE DependentTypes #-}
module NativeTypeLambdaMatchableBad where
import Data.Kind (Type)
import GHC.Matchability (M)
type Bad = ((\x -> x) :: Type %M -> Type)
