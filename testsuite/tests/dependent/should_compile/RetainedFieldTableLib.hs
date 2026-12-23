{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- A function that matches on a constructor with a retained (foreach) field
-- gets a source table. A later field type can mention the retained field.
module RetainedFieldTableLib
  ( Nat (..), plus (..), arity (..)
  , R (..), sizeR (..), pickR (..)
  , F (..), sizeF (..), applyF (..), V (..), G (..), sizeG (..)
  , RU (..), sizeRU (..), RD (..), sizeRD (..)
  , P (..), sizeP (..), W (..), sizeW (..), Q (..), isLeafQ (..)
  , Args (..), Tm (..), isVar (..), sizeTm (..), sizeArgs (..), shiftTm (..), shiftArgs (..)
  ) where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

arity :: Nat -> Nat
arity Z = Z
arity (S k) = S (S k)

-- No later field mentions the retained field.
data R (n :: Nat) where
  RLeaf :: R n
  RNode :: foreach (k :: Nat) -> R n -> R n

sizeR :: forall {n :: Nat}. R n -> Nat
sizeR RLeaf = Z
sizeR (RNode _ t) = S (sizeR t)

-- An equation can match a constructor on the retained field itself.
pickR :: forall {n :: Nat}. R n -> Nat
pickR RLeaf = Z
pickR (RNode Z _) = S Z
pickR (RNode (S k) t) = plus k (pickR t)

-- A retained field can be a function. A table equation binds it as a type
-- variable of function kind, and the right-hand side can apply it.
data F (n :: Nat) where
  FLeaf :: F n
  FNode :: foreach (g :: Nat -> Nat) -> F n -> F n

sizeF :: forall {n :: Nat}. F n -> Nat
sizeF FLeaf = Z
sizeF (FNode _ t) = S (sizeF t)

applyF :: forall {n :: Nat}. F n -> Nat
applyF FLeaf = Z
applyF (FNode g _) = g Z

-- A later field type applies the function-valued retained field.
data V (n :: Nat) where
  VNil :: V Z

data G (n :: Nat) where
  GLeaf :: G n
  GNode :: foreach (g :: Nat -> Nat) -> V (g Z) -> G n

sizeG :: forall {n :: Nat}. G n -> Nat
sizeG GLeaf = Z
sizeG (GNode _ _) = S Z

-- A datatype without an index can mix plain and retained constructors.
data RU where
  RULeaf :: RU
  RUNode :: foreach (k :: Nat) -> RU -> RU

sizeRU :: RU -> Nat
sizeRU RULeaf = Z
sizeRU (RUNode _ t) = S (sizeRU t)

data RD where
  RDLeaf :: RD
  RDNode :: foreach (k :: Nat) -> V k -> RD

sizeRD :: RD -> Nat
sizeRD RDLeaf = Z
sizeRD (RDNode k _) = S k

-- Two retained fields.
data P (n :: Nat) where
  PLeaf :: P n
  PNode :: foreach (a :: Nat) -> foreach (b :: Nat) -> V a -> V b -> P n -> P n

sizeP :: forall {n :: Nat}. P n -> Nat
sizeP PLeaf = Z
sizeP (PNode a _ _ _ t) = plus a (sizeP t)

-- A retained field after a plain field.
data W where
  WLeaf :: W
  WNode :: Nat -> foreach (k :: Nat) -> V k -> W

sizeW :: W -> Nat
sizeW WLeaf = Z
sizeW (WNode m k _) = plus m k

-- A default branch covers the retained constructor.
data Q (n :: Nat) where
  QLeaf :: Q n
  QNode :: foreach (k :: Nat) -> Q n -> Q n

isLeafQ :: forall {n :: Nat}. Q n -> Bool
isLeafQ QLeaf = True
isLeafQ _ = False

-- The tables also reduce in the defining module.
sizeRUNodeHere :: forall (k :: Nat) (t :: RU). sizeRU (RUNode k t) :~: S (sizeRU t)
sizeRUNodeHere = Refl

sizePNodeHere :: forall (n :: Nat) (a :: Nat) (b :: Nat) (x :: V a) (y :: V b) (t :: P n).
                 sizeP (PNode a b x y t) :~: plus a (sizeP t)
sizePNodeHere = Refl

-- The type of the second field mentions the retained field.
data Args (m :: Nat) (n :: Nat) where
  ANil  :: Args Z n
  ACons :: Tm n -> Args m n -> Args (S m) n

data Tm (n :: Nat) where
  Var :: Nat -> Tm n
  Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

isVar :: forall {n :: Nat}. Tm n -> Bool
isVar (Var _) = True
isVar _ = False

sizeTm :: forall {n :: Nat}. Tm n -> Nat
sizeTm (Var _) = S Z
sizeTm (Con _ as) = S (sizeArgs as)

sizeArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Nat
sizeArgs ANil = Z
sizeArgs (ACons t as) = plus (sizeTm t) (sizeArgs as)

shiftTm :: forall {n :: Nat}. Tm n -> Tm (S n)
shiftTm (Var x) = Var (S x)
shiftTm (Con k as) = Con k (shiftArgs as)

shiftArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Args m (S n)
shiftArgs ANil = ANil
shiftArgs (ACons t as) = ACons (shiftTm t) (shiftArgs as)

sizeConHere :: forall (n :: Nat) (k :: Nat) (as :: Args (arity k) n).
               sizeTm (Con k as) :~: S (sizeArgs as)
sizeConHere = Refl
