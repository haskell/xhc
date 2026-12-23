-- Without DependentTypes, GHC checks the module in one batch. The use in
-- render sees both instances and reports the overlap.
-- Compare NativeTableLocalInstanceOverlap.
module Main where

data Box a = MkBox a
data Other = Other

instance {-# OVERLAPPABLE #-} Show (Box a) where
  show _ = "general"

instance {-# OVERLAPPING #-} Show (Box Other) where
  show _ = "specific"

render :: Box b -> String
render (MkBox x) = show (MkBox x)

main = putStrLn (render (MkBox Other)) >> print (MkBox Other)
