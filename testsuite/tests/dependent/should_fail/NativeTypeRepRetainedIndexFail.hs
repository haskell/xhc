{-# LANGUAGE DependentTypes #-}
module NativeTypeRepRetainedIndexFail where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  Cons :: a -> Vec n a -> Vec (Succ n) a

describe :: foreach (a :: Type) -> String
describe a = case a of
  Vec Zero Int -> "vz"
  _ -> "other"

-- No TypeRep exists for Vec n Int when n is a runtime index.
g :: foreach (n :: Nat) -> String
g n = describe (type (Vec n Int))

-- No TypeRep exists for a dependent function type.
h :: String
h = describe (type (foreach (m :: Nat) -> Vec m Int))
