{-# LANGUAGE DependentTypes #-}
-- main calls render, so GHC checks render in an early batch. Show (Box b)
-- has a general instance for that batch and a more specific instance that
-- stays in the rest group. Without the second instance, render would select
-- the general instance, and main would select the specific one at
-- Box Other. GHC must not accept render.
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
