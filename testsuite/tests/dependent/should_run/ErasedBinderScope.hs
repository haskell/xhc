{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeAbstractions #-}
module Main where

outerErased :: Bool -> Bool
outerErased n = inner @Int 0
  where
    inner :: forall a. a -> Bool
    inner @n _ = n

outerRetained :: Bool -> Bool
outerRetained n = inner @False True
  where
    inner :: foreach (m :: Bool). Bool -> Bool
    inner @n _ = n

outerMixed :: Bool -> Bool -> (Bool, Bool)
outerMixed n m = inner @Int @False 0
  where
    inner :: forall a. foreach (k :: Bool). a -> (Bool, Bool)
    inner @n @m _ = (n, m)

outerLamErased :: Bool -> Bool
outerLamErased n = ((\ @n _ -> n) :: forall a. a -> Bool) @Int 0

outerLamRetained :: Bool -> Bool
outerLamRetained n = f @False True
  where
    f :: foreach (k :: Bool). Bool -> Bool
    f = \ @n _ -> n

useErased :: (forall a. a -> Bool) -> Bool
useErased f = f @Int 0

useRetained :: (foreach (k :: Bool). Bool -> Bool) -> Bool
useRetained f = f @False True

outerUnannotErased :: Bool -> Bool
outerUnannotErased n = useErased (\ @n _ -> n)

freshUnannotRetained :: Bool
freshUnannotRetained = useRetained (\ @m _ -> m)

main :: IO ()
main = print
  ( outerErased True
  , outerRetained True
  , outerMixed True True
  , outerLamErased True
  , outerLamRetained True
  , outerUnannotErased True
  , freshUnannotRetained
  )
