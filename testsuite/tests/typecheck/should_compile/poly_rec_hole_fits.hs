module PolyRecHoleFits where

data Nested a = Flat a | Nest (Nested [a])

depthTwin :: Nested a -> Int
depthTwin _ = 0

depth :: Nested a -> Int
depth (Flat _) = 0
depth (Nest n) = 1 + _top n

outer :: Nested a -> Int
outer x = go x
  where
    go :: Nested b -> Int
    go (Flat _) = 0
    go (Nest n) = 1 + _loc n

withForwardSib :: Nested a -> Int
withForwardSib x = g x
  where
    g (Flat _) = 0 :: Int
    g (Nest n) = 1 + _sib n
    sib :: Nested b -> Int
    sib _ = 0

shadow :: Nested a -> Int
shadow shadow = _shad

shadowWhere :: Int -> (Bool -> Bool)
shadowWhere x = _shad_where
  where
    x :: a -> a
    x y = y

shadowWhereSib :: Int -> (Bool -> Bool)
shadowWhereSib x = helper True
  where
    helper b = if b then (_shad_where_sib :: Bool -> Bool) else helper True
    x :: a -> a
    x y = helper True `seq` y

shadowWhereLam :: Int -> (Bool -> Bool)
shadowWhereLam x = helper True
  where
    helper b = if b then (\x -> (_shad_where_lam :: Bool -> Bool)) (0 :: Int) else helper True
    x :: a -> a
    x y = helper True `seq` y
