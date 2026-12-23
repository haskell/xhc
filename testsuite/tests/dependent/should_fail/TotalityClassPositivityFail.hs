{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances, UndecidableSuperClasses #-}

-- A class dictionary is a record. Each section hides a negative occurrence in
-- a dictionary. Every closed proof below loops, so none of them is total.
module TotalityClassPositivityFail where

import Data.Kind (Constraint, Type)
import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

-- 1. The class is a parameter of the datatype. The recursion decreases, because
-- `f x` is a subterm of `C1 f`. The dictionary of Into1 is the problem.
data T1 (c :: Type -> Constraint) = C1 (forall a. c a => a -> T1 c)

class Into1 a where into1 :: a -> T1 Into1
instance Into1 (T1 Into1) where into1 t = t

g1 :: T1 Into1 -> Falso
g1 (C1 f) = g1 (f (C1 f))

{-# TOTAL bad1 #-}
bad1 :: Falso
bad1 = g1 (C1 into1)

-- 2. The class is a parameter of the datatype. No function is recursive.
data T2 (c :: Type -> Constraint) r = C2 (forall a. c a => a -> r)

class Into2 a where into2 :: a -> T2 Into2 Falso
instance Into2 (T2 Into2 Falso) where into2 t = t

f2 :: Into2 a => a -> Falso
f2 x = case into2 x of C2 h -> h x

{-# TOTAL bad2 #-}
bad2 :: Falso
bad2 = f2 (C2 f2 :: T2 Into2 Falso)

-- 3. The class and the datatype refer to each other.
class K3 a where k3 :: a -> T3
data T3 = C3 (forall a. K3 a => a -> Falso)
instance K3 T3 where k3 t = t

f3 :: K3 a => a -> Falso
f3 x = case k3 x of C3 h -> h x

{-# TOTAL bad3 #-}
bad3 :: Falso
bad3 = f3 (C3 f3)

-- 4. The occurrence is in an equality superclass. The class has no method.
class (a ~ T2 IsT4 Falso) => IsT4 a
instance IsT4 (T2 IsT4 Falso)

f4 :: IsT4 a => a -> Falso
f4 x = case x of C2 h -> h x

{-# TOTAL bad4 #-}
bad4 :: Falso
bad4 = f4 (C2 f4 :: T2 IsT4 Falso)

-- 5. The occurrence goes through a subclass. Only the superclass is not positive.
class Into5 a where into5 :: a -> T2 Sub5 Falso
class Into5 a => Sub5 a
instance Into5 (T2 Sub5 Falso) where into5 t = t
instance Sub5 (T2 Sub5 Falso)

f5 :: Sub5 a => a -> Falso
f5 x = case into5 x of C2 h -> h x

{-# TOTAL bad5 #-}
bad5 :: Falso
bad5 = f5 (C2 f5 :: T2 Sub5 Falso)

-- 6. The eliminator is polymorphic in the class. It is total: no dictionary of
-- a positive class makes it loop. Only the proof at Into1 fails.
{-# TOTAL g6 #-}
g6 :: c (T1 c) => T1 c -> Falso
g6 (C1 f) = g6 (f (C1 f))

{-# TOTAL bad6 #-}
bad6 :: Falso
bad6 = g6 (C1 into1 :: T1 Into1)

-- 7. The dictionary is for a closed constraint, without a quantified type.
class K7 a where k7 :: a -> T7
data T7 = C7 (K7 Int => Falso)
instance K7 Int where k7 _ = C7 f7

f7 :: K7 Int => Falso
f7 = case k7 (0 :: Int) of C7 h -> h

{-# TOTAL bad7 #-}
bad7 :: Falso
bad7 = f7

-- 8. An associated type hides the occurrence: `R8 ()` is a box that holds the
-- dictionary of K8 (). The inner `k8` uses the dictionary from the match.
class K8 a where
  type R8 a
  k8 :: R8 a -> Falso
data Box8 = K8 () => Box8
instance K8 () where
  type R8 () = Box8
  k8 b = case b of Box8 -> k8 @() b

{-# TOTAL bad8 #-}
bad8 :: Falso
bad8 = k8 @() Box8
