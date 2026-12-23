{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
module NativeExistsPatSynResultProv where

import GHC.Exists (data Pack)

type Hidden = exists a. Maybe a

-- Unidirectional implicit existential result (direct and via type synonym).
pattern PEmpty :: exists a. Maybe a
pattern PEmpty <- Nothing

pattern REmpty :: Hidden
pattern REmpty <- Nothing

-- Implicitly bidirectional implicit existential result.
pattern PPair :: () => forall a. a -> Int -> exists b. (b, Int)
pattern PPair x n = (x, n)

-- Explicitly bidirectional implicit existential result.
pattern PTagged :: Int -> exists a. (a, Int)
pattern PTagged n <- (_, n) where
  PTagged n = (True, n)

-- Unidirectional explicit existential result via view pattern.
pattern QView :: Int -> (exists a | Maybe a)
pattern QView n <- (const 0 -> n)

-- Unidirectional explicit existential result via Pack pattern.
pattern PBarEmpty :: exists a | Maybe a
pattern PBarEmpty <- Pack @_ Nothing

-- Explicitly bidirectional explicit existential result with existential payload.
pattern PBarJust :: () => forall a. a -> (exists b | Maybe b)
pattern PBarJust x <- Pack @a (Just x) where
  PBarJust @a x = Pack @a (Just x)

-- Implicitly bidirectional explicit existential result with visible witness.
pattern PBarVis :: () => forall a -> a -> (exists b | Maybe b)
pattern PBarVis a x = Pack (type a) (Just x)
