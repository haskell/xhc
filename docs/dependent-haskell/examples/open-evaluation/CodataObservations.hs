{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module CodataObservations (example) where

data Bounds where
    Cons :: Int -> Int -> Bounds
    lower :: Bounds -> Int
    upper :: Bounds -> Int

withBounds :: Int -> Int -> Bounds
lower (withBounds lo _) = lo
upper (withBounds _ hi) = hi

data Position = Zero | Succ Position

data Reading (n :: Position) where
    atSuccessor :: Reading ('Succ n) -> Int

reading :: Int -> Reading n
atSuccessor (reading value) = value

-- | Match the result of copattern equations with the named constructor,
-- then call an observer whose receiver has a successor index.
example :: (Int, Int, Int)
example =
    case withBounds 2 3 of
        Cons lo hi -> (lo, upper (Cons lo hi), atSuccessor (reading 5 :: Reading ('Succ 'Zero)))
