{-# LANGUAGE DependentTypes #-}
-- As NativeTableLocalInstanceOverlap, but the specific instance is
-- INCOHERENT. The whole module then also selects the general instance for
-- render, so the early batch can use it.
module Main where

data Box a = MkBox a
data Other = Other

instance Show (Box a) where
  show _ = "general"

instance {-# INCOHERENT #-} Show (Box Other) where
  show _ = "specific"

render :: Box b -> String
render (MkBox x) = show (MkBox x)

main = putStrLn (render (MkBox Other)) >> print (MkBox Other)
