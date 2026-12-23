{-# LANGUAGE DependentTypes, GADTs, RankNTypes, NoListTuplePuns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns -Werror=non-total #-}

-- Positive regressions for parametric higher-order callback subterm extraction:
-- 1. Rose-tree recursion through map, foldr, and lambda callbacks.
-- 2. Nested container element projection (Maybe inside List).
-- 3. Multi-parameter combinators (zipWith and bimap).
-- 4. Higher-order indexed GADT relation combinator (FieldStep / fieldStepUnique),
--    both self-recursive and mutually recursive.
module TotalityParametricCallbacks where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data Nat = Z | S Nat

{-# TOTAL addNat #-}
addNat :: Nat -> Nat -> Nat
addNat Z     n = n
addNat (S m) n = S (addNat m n)

{-# TOTAL myMap #-}
myMap :: (a -> b) -> List a -> List b
myMap _ []       = []
myMap f (x : xs) = f x : myMap f xs

{-# TOTAL myFoldr #-}
myFoldr :: (a -> b -> b) -> b -> List a -> b
myFoldr _ z []       = z
myFoldr f z (x : xs) = f x (myFoldr f z xs)

{-# TOTAL myZipWith #-}
myZipWith :: (a -> b -> c) -> List a -> List b -> List c
myZipWith _ []       _        = []
myZipWith _ _        []       = []
myZipWith f (x : xs) (y : ys) = f x y : myZipWith f xs ys

{-# TOTAL myBimap #-}
myBimap :: (a -> c) -> (b -> d) -> Either a b -> Either c d
myBimap f _ (Left x)  = Left (f x)
myBimap _ g (Right y) = Right (g y)

{-# TOTAL sumList #-}
sumList :: List Nat -> Nat
sumList []       = Z
sumList (x : xs) = addNat x (sumList xs)

-- 1. Rose tree recursion through map, foldr, and lambda callbacks.
data Rose = Node Nat (List Rose)

{-# TOTAL roseSumMap #-}
roseSumMap :: Rose -> Nat
roseSumMap (Node x ts) = addNat x (sumList (myMap roseSumMap ts))

{-# TOTAL roseSumFoldr #-}
roseSumFoldr :: Rose -> Nat
roseSumFoldr (Node x ts) = addNat x (myFoldr (\t acc -> addNat (roseSumFoldr t) acc) Z ts)

-- 2. Nested projection from a callback element (Maybe inside List).
data OptTree = OptNode (List (Maybe OptTree))

{-# TOTAL optTreeSize #-}
optTreeSize :: OptTree -> Nat
optTreeSize (OptNode ms) =
  S (sumList (myMap (\m -> case m of Nothing -> Z; Just t -> optTreeSize t) ms))

-- 3. Multi-container combinators: zipWith and bimap.
{-# TOTAL roseZip #-}
roseZip :: Rose -> Rose -> Nat
roseZip (Node x ts) (Node y us) =
  addNat (addNat x y) (sumList (myZipWith roseZip ts us))

data AltTree = AltLeaf | AltBranch (Either AltTree AltTree)

{-# TOTAL altMapId #-}
altMapId :: AltTree -> AltTree
altMapId AltLeaf       = AltLeaf
altMapId (AltBranch e) = AltBranch (myBimap altMapId altMapId e)

-- 4. Higher-order indexed GADT relation combinator (FieldStep / fieldStepUnique).
data Tag = TagLazy | TagPrim
data Lit = LitA | LitB
data Term = TLit Lit | TCon (List Tag) (List Term)

type FieldStep :: forall a. (Lit -> a) -> (a -> a -> Type) -> List Tag -> List a -> List a -> Type
data FieldStep lit red ord es es' where
  FieldHere     :: red x x' -> FieldStep lit red (TagPrim : ord) (x : xs) (x' : xs)
  FieldPastPrim :: FieldStep lit red ord xs ys -> FieldStep lit red (TagPrim : ord) (lit l : xs) (lit l : ys)
  FieldPastLazy :: FieldStep lit red ord xs ys -> FieldStep lit red (TagLazy : ord) (e : xs) (e : ys)

{-# TOTAL fieldStepUnique #-}
fieldStepUnique ::
  (forall l x r. red (lit l) x -> r) ->
  (forall x a b. red x a -> red x b -> a :~: b) ->
  FieldStep lit red ord xs ys ->
  FieldStep lit red ord xs zs ->
  ys :~: zs
fieldStepUnique _  uniq (FieldHere s)     (FieldHere t)     = case uniq s t of Refl -> Refl
fieldStepUnique no _    (FieldHere s)     (FieldPastPrim _) = no s
fieldStepUnique no _    (FieldPastPrim _) (FieldHere t)     = no t
fieldStepUnique no uniq (FieldPastPrim s) (FieldPastPrim t) = case fieldStepUnique no uniq s t of Refl -> Refl
fieldStepUnique no uniq (FieldPastLazy s) (FieldPastLazy t) = case fieldStepUnique no uniq s t of Refl -> Refl

-- 4a. Direct self-recursion through fieldStepUnique.
type RStep :: Term -> Term -> Type
data RStep e e' where
  RSConField :: FieldStep TLit RStep ord es fs -> RStep (TCon ord es) (TCon ord fs)

{-# TOTAL rLitNoStep #-}
rLitNoStep :: RStep (TLit l) e -> r
rLitNoStep s = case s of {}

{-# TOTAL rStepUnique #-}
rStepUnique :: RStep e e1 -> RStep e e2 -> e1 :~: e2
rStepUnique (RSConField s) (RSConField t) =
  case fieldStepUnique rLitNoStep rStepUnique s t of Refl -> Refl

-- 4b. Mutual recursion through fieldStepUnique.
type PrimRed :: Term -> Term -> Type
data PrimRed e e' where
  FieldReduces :: Step e e' -> PrimRed e e'

type Step :: Term -> Term -> Type
data Step e e' where
  SConField :: FieldStep TLit PrimRed ord es fs -> Step (TCon ord es) (TCon ord fs)

{-# TOTAL litNoRed #-}
litNoRed :: PrimRed (TLit l) e -> r
litNoRed (FieldReduces s) = case s of {}

{-# TOTAL fieldRedUnique #-}
fieldRedUnique :: PrimRed e a -> PrimRed e b -> a :~: b
fieldRedUnique (FieldReduces s) (FieldReduces t) = stepUnique s t

{-# TOTAL stepUnique #-}
stepUnique :: Step e e1 -> Step e e2 -> e1 :~: e2
stepUnique (SConField s) (SConField t) =
  case fieldStepUnique litNoRed fieldRedUnique s t of Refl -> Refl
