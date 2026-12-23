{-# LANGUAGE DependentTypes, TypeFamilies, ListTuplePuns #-}
-- This test is a port of the programs of "Hasochism: The Pleasure and Pain
-- of Dependently Typed Haskell Programming" (Sam Lindley and Conor McBride,
-- Haskell Symposium 2013) to -XDependentTypes. Jakob Bruenker wrote the port
-- and gave permission to include it here (TharkunAB/ghc issue #6). Source:
-- https://gist.github.com/JakobBruenker/b2e43ac3e932cdb600cbab2c3571cbb2
--
-- Changes to the original: the module is Main, and Sigma comes from
-- GHC.Sigma, not from a library. Later changes remove the workarounds for
-- compiler limits that are now fixed.
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import Data.Foldable (toList)
import GHC.Sigma (Sigma (Pair))
import Data.Traversable (fmapDefault, foldMapDefault)

------------------------------------------------------------------------------
-- 2. Naturals: ordinary data and ordinary functions, usable in types as-is.

data Nat = Z | S Nat deriving Show

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

maxN :: Nat -> Nat -> Nat
maxN Z     n     = n
maxN (S m) Z     = S m
maxN (S m) (S n) = S (maxN m n)

minus :: Nat -> Nat -> Nat
minus Z     _     = Z
minus (S m) Z     = S m
minus (S m) (S n) = minus m n

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

intToNat :: Int -> Nat
intToNat 0 = Z
intToNat n = S (intToNat (n - 1))

------------------------------------------------------------------------------
-- 2. Vectors. No Natty: the Pi argument is the Nat itself.

infixr 4 :>
data Vec (n :: Nat) (x :: Type) where
  V0   :: Vec Z x
  (:>) :: x -> Vec n x -> Vec (S n) x

instance Show x => Show (Vec n x) where
  show V0        = "V0"
  show (x :> xs) = show x ++ " :> " ++ show xs

vappend :: Vec m x -> Vec n x -> Vec (plus m n) x
vappend V0        ys = ys
vappend (x :> xs) ys = x :> vappend xs ys

vchop :: foreach (m :: Nat) -> forall (n :: Nat) -> Vec (plus m n) x -> (Vec m x, Vec n x)
vchop Z     _ xs        = (V0, xs)
vchop (S m) n (x :> xs) = case vchop m n xs of (ys, zs) -> (x :> ys, zs)

-- plus still isn't injective, so n is passed visibly (erased) instead of a Proxy.
vtake :: foreach (m :: Nat) -> forall (n :: Nat) -> Vec (plus m n) x -> Vec m x
vtake Z     _ _         = V0
vtake (S m) n (x :> xs) = x :> vtake m n xs

type family Arity (n :: Nat) (x :: Type) :: Type where
  Arity Z     x = x
  Arity (S n) x = x -> Arity n x

varity :: Arity n x -> Vec n x -> x
varity x V0        = x
varity f (x :> xs) = varity (f x) xs

------------------------------------------------------------------------------
-- 3. Implicit Pi. An invisible retained quantifier exists (foreach m.), and
--    GHC infers it from the expected result type. An instance head binds an
--    erased n, so an instance still needs a class to get the Nat at run time.
--    Its method returns the Nat paired with a proof, not a singleton.

vtrunc :: forall x. foreach (m :: Nat). forall (n :: Nat) -> Vec (plus m n) x -> Vec m x
vtrunc n xs = vtake m n xs

vcopies :: foreach (n :: Nat) -> x -> Vec n x
vcopies Z     _ = V0
vcopies (S n) x = x :> vcopies n x

vapp :: Vec n (s -> t) -> Vec n s -> Vec n t
vapp V0        V0        = V0
vapp (f :> fs) (s :> ss) = f s :> vapp fs ss

vmap :: (a -> b) -> Vec n a -> Vec n b
vmap _ V0        = V0
vmap f (x :> xs) = f x :> vmap f xs

instance Functor     (Vec n) where fmap    = fmapDefault
instance Foldable    (Vec n) where foldMap = foldMapDefault
instance Traversable (Vec n) where
  traverse _ V0        = pure V0
  traverse f (x :> xs) = (:>) <$> f x <*> traverse f xs

class NATTY (n :: Nat) where
  natty :: some (k :: Nat) | k :~: n

instance NATTY Z where
  natty = Pair Z Refl

instance NATTY n => NATTY (S n) where
  natty = case natty @n of Pair k Refl -> Pair (S k) Refl

instance NATTY n => Applicative (Vec n) where
  pure x = case natty @n of Pair k Refl -> vcopies k x
  (<*>)  = vapp

data Matrix (a :: Type) (w :: Nat) (h :: Nat) where
  Mat :: { unMat :: Vec h (Vec w a) } -> Matrix a w h

instance Show a => Show (Matrix a w h) where
  show (Mat vs) = show (toList (toList <$> vs))

xpose :: NATTY w => Matrix a w h -> Matrix a h w
xpose = Mat . sequenceA . unMat

vtail :: Vec (S n) x -> Vec n x
vtail (_ :> xs) = xs

diagonal :: Matrix x n n -> Vec n x
diagonal (Mat V0)                = V0
diagonal (Mat ((x :> _) :> xss)) = x :> diagonal (Mat (vtail <$> xss))

instance NATTY n => Monad (Vec n) where
  xs >>= f = diagonal (Mat (f <$> xs))

-- The NATTY-in-Natty question doesn't arise: no singleton, no natter.
idMatrix :: foreach (n :: Nat) -> Matrix Int n n
idMatrix Z     = Mat V0
idMatrix (S n) = Mat ((1 :> vcopies n 0) :> vmap (0 :>) (unMat (idMatrix n)))

------------------------------------------------------------------------------
-- 4. Merge sort. A retained constructor carries the paper's LeN and LeB
--    class constraints directly.

class LeN (m :: Nat) (n :: Nat)
instance LeN Z n
instance LeN m n => LeN (S m) (S n)

data OWOTO (m :: Nat) (n :: Nat) where
  LE :: LeN m n => OWOTO m n
  GE :: LeN n m => OWOTO m n

owoto :: foreach (m :: Nat) -> foreach (n :: Nat) -> OWOTO m n
owoto Z     _     = LE
owoto (S _) Z     = GE
owoto (S m) (S n) = case owoto m n of
  LE -> LE
  GE -> GE

data Bound x = Bot | Val x | Top

class LeB (a :: Bound Nat) (b :: Bound Nat)
instance LeB Bot b
instance LeN x y => LeB (Val x) (Val y)
instance LeB (Val x) Top
instance LeB Top Top

data OList (l :: Bound Nat) (u :: Bound Nat) where
  ONil  :: LeB l u => OList l u
  OCons :: foreach (x :: Nat) -> LeB l (Val x) => OList (Val x) u -> OList l u

instance Show (OList l u) where
  show ONil       = "ONil"
  show (OCons x xs) = show (natToInt x) ++ " :< " ++ show xs

merge :: OList l u -> OList l u -> OList l u
merge ONil lu = lu
merge lu ONil = lu
merge (OCons x xu) (OCons y yu) = case owoto x y of
  LE -> OCons x (merge xu (OCons y yu))
  GE -> OCons y (merge (OCons x xu) yu)

deal :: [x] -> ([x], [x])
deal []       = ([], [])
deal (x : xs) = (x : zs, ys) where (ys, zs) = deal xs

-- No wrapNat: the runtime Nat goes straight into the list.
sort :: [Nat] -> OList Bot Top
sort []  = ONil
sort [n] = OCons n ONil
sort xs  = merge (sort ys) (sort zs) where (ys, zs) = deal xs

------------------------------------------------------------------------------
-- 5. Evidence. The equations are a (~) context after the retained field,
--    as in the paper.

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z), maxN m n ~ n, minus m n ~ Z) => Cmp m n
  EQNat :: (n ~ m, maxN m n ~ m, minus m n ~ Z) => Cmp m n
  GTNat :: foreach (z :: Nat) -> (m ~ plus n (S z), maxN m n ~ m, minus m n ~ S z) => Cmp m n

cmp :: foreach (m :: Nat) -> foreach (n :: Nat) -> Cmp m n
cmp Z     Z     = EQNat
cmp Z     (S n) = LTNat n
cmp (S m) Z     = GTNat m
cmp (S m) (S n) = case cmp m n of
  LTNat z -> LTNat z
  EQNat   -> EQNat
  GTNat z -> GTNat z

procrustes :: a -> foreach (m :: Nat) -> foreach (n :: Nat) -> Vec m a -> Vec n a
procrustes p m n xs = case cmp m n of
  LTNat z -> vappend xs (vcopies (S z) p)
  EQNat   -> xs
  GTNat z -> vtake n (S z) xs

------------------------------------------------------------------------------
-- 6. Boxes. Sizes are plain Nat arguments; no :**: of singletons.

-- The size equation is a (~) context after the fields. Box takes its content
-- type first, so Box p is a Cut instance.
data Box (p :: Nat -> Nat -> Type) (w :: Nat) (h :: Nat) where
  Stuff :: p w h -> Box p w h
  Clear :: Box p w h
  Hor   :: foreach (w1 :: Nat) -> foreach (w2 :: Nat)
        -> Box p w1 h -> Box p w2 h -> (w ~ plus w1 w2) => Box p w h
  Ver   :: foreach (h1 :: Nat) -> foreach (h2 :: Nat)
        -> Box p w h1 -> Box p w h2 -> (h ~ plus h1 h2) => Box p w h

juxH :: foreach (w1 :: Nat) (h1 :: Nat) (w2 :: Nat) (h2 :: Nat)
     -> Box p w1 h1 -> Box p w2 h2 -> Box p (plus w1 w2) (maxN h1 h2)
juxH w1 h1 w2 h2 b1 b2 = case cmp h1 h2 of
  LTNat z -> Hor w1 w2 (Ver h1 (S z) b1 Clear) b2
  EQNat -> Hor w1 w2 b1 b2
  GTNat z -> Hor w1 w2 b1 (Ver h2 (S z) b2 Clear)

juxV :: foreach (w1 :: Nat) (h1 :: Nat) (w2 :: Nat) (h2 :: Nat)
     -> Box p w1 h1 -> Box p w2 h2 -> Box p (maxN w1 w2) (plus h1 h2)
juxV w1 h1 w2 h2 b1 b2 = case cmp w1 w2 of
  LTNat z -> Ver h1 h2 (Hor w1 (S z) b1 Clear) b2
  EQNat -> Ver h1 h2 b1 b2
  GTNat z -> Ver h1 h2 b1 (Hor w2 (S z) b2 Clear)

class Cut (p :: Nat -> Nat -> Type) where
  horCut :: foreach (m :: Nat) -> foreach (n :: Nat) -> p (plus m n) h -> (p m h, p n h)
  verCut :: foreach (m :: Nat) -> foreach (n :: Nat) -> p w (plus m n) -> (p w m, p w n)

data CmpCuts (a :: Nat) (b :: Nat) (c :: Nat) (d :: Nat) where
  LTCuts :: foreach (z :: Nat) -> (b ~ plus (S z) d, c ~ plus a (S z)) => CmpCuts a b c d
  EQCuts :: (c ~ a, d ~ b) => CmpCuts a b c d
  GTCuts :: foreach (z :: Nat) -> (a ~ plus c (S z), d ~ plus (S z) b) => CmpCuts a b c d

cmpCuts :: foreach (a :: Nat) (b :: Nat) (c :: Nat) (d :: Nat)
        -> plus a b ~ plus c d => CmpCuts a b c d
cmpCuts Z     _ Z     _ = EQCuts
cmpCuts Z     _ (S c) _ = LTCuts c
cmpCuts (S a) _ Z     _ = GTCuts a
cmpCuts (S a) b (S c) d = case cmpCuts a b c d of
  LTCuts z -> LTCuts z
  EQCuts   -> EQCuts
  GTCuts z -> GTCuts z

boxHorCut :: Cut p => foreach (m :: Nat) -> foreach (n :: Nat)
          -> Box p (plus m n) h -> (Box p m h, Box p n h)
boxHorCut m n (Stuff p) = case horCut m n p of (p1, p2) -> (Stuff p1, Stuff p2)
boxHorCut _ _ Clear     = (Clear, Clear)
boxHorCut m n (Hor w1 w2 b1 b2) = case cmpCuts m n w1 w2 of
  LTCuts z -> case boxHorCut m (S z) b1 of (b11, b12) -> (b11, Hor (S z) w2 b12 b2)
  EQCuts   -> (b1, b2)
  GTCuts z -> case boxHorCut (S z) n b2 of (b21, b22) -> (Hor w1 (S z) b1 b21, b22)
boxHorCut m n (Ver h1 h2 b1 b2) = case (boxHorCut m n b1, boxHorCut m n b2) of
  ((b11, b12), (b21, b22)) -> (Ver h1 h2 b11 b21, Ver h1 h2 b12 b22)

boxVerCut :: Cut p => foreach (m :: Nat) -> foreach (n :: Nat)
          -> Box p w (plus m n) -> (Box p w m, Box p w n)
boxVerCut m n (Stuff p) = case verCut m n p of (p1, p2) -> (Stuff p1, Stuff p2)
boxVerCut _ _ Clear     = (Clear, Clear)
boxVerCut m n (Ver h1 h2 b1 b2) = case cmpCuts m n h1 h2 of
  LTCuts z -> case boxVerCut m (S z) b1 of (b11, b12) -> (b11, Ver (S z) h2 b12 b2)
  EQCuts   -> (b1, b2)
  GTCuts z -> case boxVerCut (S z) n b2 of (b21, b22) -> (Ver h1 (S z) b1 b21, b22)
boxVerCut m n (Hor w1 w2 b1 b2) = case (boxVerCut m n b1, boxVerCut m n b2) of
  ((b11, b12), (b21, b22)) -> (Hor w1 w2 b11 b21, Hor w1 w2 b12 b22)

instance Cut p => Semigroup (Box p w h) where
  b <> Clear            = b
  Clear <> b'           = b'
  b@(Stuff _) <> _      = b
  Hor w1 w2 b1 b2 <> b' = case boxHorCut w1 w2 b' of
    (b1', b2') -> Hor w1 w2 (b1 <> b1') (b2 <> b2')
  Ver h1 h2 b1 b2 <> b' = case boxVerCut h1 h2 b' of
    (b1', b2') -> Ver h1 h2 (b1 <> b1') (b2 <> b2')

instance Cut p => Monoid (Box p w h) where
  mempty = Clear

instance Cut p => Cut (Box p) where
  horCut = boxHorCut
  verCut = boxVerCut

------------------------------------------------------------------------------
-- 7. Clipping, fitting, cropping. /-/ is just minus.

clipH :: Cut p => foreach (w :: Nat) (x :: Nat) -> Box p w h -> Box p (minus w x) h
clipH w x b = case cmp w x of
  GTNat d -> snd (boxHorCut x (S d) b)
  LTNat _ -> Clear
  EQNat -> Clear

clipV :: Cut p => foreach (h :: Nat) (y :: Nat) -> Box p w h -> Box p w (minus h y)
clipV h y b = case cmp h y of
  GTNat d -> snd (boxVerCut y (S d) b)
  LTNat _ -> Clear
  EQNat -> Clear

clip :: Cut p => foreach (w :: Nat) (h :: Nat) (x :: Nat) (y :: Nat)
     -> Box p w h -> Box p (minus w x) (minus h y)
clip w h x y b = clipV h y (clipH w x b)

fitH :: Cut p => foreach (w1 :: Nat) (w2 :: Nat) -> Box p w1 h -> Box p w2 h
fitH w1 w2 b = case cmp w1 w2 of
  LTNat d -> Hor w1 (S d) b Clear
  EQNat -> b
  GTNat d -> fst (boxHorCut w2 (S d) b)

fitV :: Cut p => foreach (h1 :: Nat) (h2 :: Nat) -> Box p w h1 -> Box p w h2
fitV h1 h2 b = case cmp h1 h2 of
  LTNat d -> Ver h1 (S d) b Clear
  EQNat -> b
  GTNat d -> fst (boxVerCut h2 (S d) b)

fit :: Cut p => foreach (w1 :: Nat) (h1 :: Nat) (w2 :: Nat) (h2 :: Nat)
    -> Box p w1 h1 -> Box p w2 h2
fit w1 h1 w2 h2 b = fitV h1 h2 (fitH w1 w2 b)

crop :: Cut p => foreach (x :: Nat) (y :: Nat) (w :: Nat) (h :: Nat) (s :: Nat) (t :: Nat)
     -> Box p s t -> Box p w h
crop x y w h s t b = fit (minus s x) (minus t y) w h (clip s t x y b)

------------------------------------------------------------------------------
-- 7.x The editor's pure layer. With Pi over lists, wrapping runtime strings
--     needs no existentials at all: the size is a function of the input.

type CharMatrix = Matrix Char
type CharBox w h = Box CharMatrix w h

instance Cut (Matrix e) where
  horCut m n (Mat ess) = let ps = vmap (vchop m n) ess
                         in (Mat (vmap fst ps), Mat (vmap snd ps))
  verCut m n (Mat ess) = case vchop m n ess of (tess, bess) -> (Mat tess, Mat bess)

renderCharBox :: foreach (w :: Nat) (h :: Nat) -> CharBox w h -> CharMatrix w h
renderCharBox _ _ (Stuff css) = css
renderCharBox w h Clear       = Mat (vcopies h (vcopies w ' '))
renderCharBox w _ (Ver h1 h2 b1 b2) =
  Mat (unMat (renderCharBox w h1 b1) `vappend` unMat (renderCharBox w h2 b2))
renderCharBox _ h (Hor w1 w2 b1 b2) =
  Mat (vcopies h vappend `vapp` unMat (renderCharBox w1 h b1)
                         `vapp` unMat (renderCharBox w2 h b2))

stringsOfCharMatrix :: CharMatrix w h -> [String]
stringsOfCharMatrix (Mat vs) = toList (toList <$> vs)

len :: [a] -> Nat
len []       = Z
len (_ : xs) = S (len xs)

maxWidth :: [[a]] -> Nat
maxWidth []       = Z
maxWidth (s : ss) = maxN (len s) (maxWidth ss)

toVec :: forall a. foreach (xs :: [a]) -> Vec (len xs) a
toVec []       = V0
toVec (x : xs) = x :> toVec xs

wrapString :: foreach (s :: String) -> CharBox (len s) (S Z)
wrapString s = Stuff (Mat (toVec s :> V0))

wrapStrings :: foreach (ss :: [String]) -> CharBox (maxWidth ss) (len ss)
wrapStrings []       = Clear
wrapStrings (s : ss) =
  juxV (len s) (S Z) (maxWidth ss) (len ss) (wrapString s) (wrapStrings ss)

------------------------------------------------------------------------------
-- Demo (in the playground, evaluate `main` at the ghci> prompt)

v5 :: Vec (S (S (S (S (S Z))))) Char
v5 = 'a' :> 'b' :> 'c' :> 'd' :> 'e' :> V0

boxLines :: [String] -> [String]
boxLines ss = stringsOfCharMatrix (renderCharBox (maxWidth ss) (len ss) (wrapStrings ss))

cropLines :: [String] -> Int -> Int -> Int -> Int -> [String]
cropLines ss xi yi wi hi =
  let x = intToNat xi
      y = intToNat yi
      w = intToNat wi
      h = intToNat hi
  in stringsOfCharMatrix
       (renderCharBox w h (crop x y w h (maxWidth ss) (len ss) (wrapStrings ss)))

-- Each runtime input reads `{- getLine -} pure "..."`: delete `pure "..."`
-- and the comment braces to read from stdin instead (needs a real GHC build
-- of the fork; the playground's stdin is empty, so there you keep the pure).
-- No `main :: IO ()` signature: under DependentTypes, `()` in a type means
-- the unit *value*, so the signature doesn't kind-check.
main = do
  let boxed = map (\l -> "|" ++ l ++ "|")
  putStrLn "-- vtake / vtrunc / varity"
  print (vtake (S (S Z)) (S (S (S Z))) v5)
  print (vtrunc (S (S Z)) (1 :> 2 :> 3 :> 4 :> V0 :: Vec (S (S (S (S Z)))) Int) :: Vec (S (S Z)) Int)
  print (varity (+) (3 :> 4 :> V0 :: Vec (S (S Z)) Int))

  putStrLn "-- applicative, matrices, monad"
  print (xpose (Mat ((1 :> 2 :> 3 :> V0) :> (4 :> 5 :> 6 :> V0) :> V0) :: Matrix Int (S (S (S Z))) (S (S Z))))
  print (idMatrix (S (S (S Z))))
  print ((1 :> 2 :> V0) >>= \x -> x :> (10 * x) :> V0 :: Vec (S (S Z)) Int)

  putStrLn "-- merge sort with runtime Nats"
  nums <- {- getLine -} pure "3 1 4 1 5 9 2 6"
  print (sort (map (intToNat . read) (words nums)))

  putStrLn "-- procrustes to runtime lengths"
  lens <- {- getLine -} pure "7 2"
  mapM_ (\t -> let n = intToNat (read t) in print (procrustes '.' (S (S (S (S (S Z))))) n v5))
        (words lens)

  putStrLn "-- boxes from runtime strings, then a runtime crop"
  strs <- {- getLine -} pure "hello dependent haskell world"
  region <- {- getLine -} pure "2 1 6 2"
  let ss = words strs
  mapM_ putStrLn (boxed (boxLines ss))
  case map read (words region) of
    [x, y, w, h] -> do
      putStrLn ("cropped to " ++ region ++ ":")
      mapM_ putStrLn (boxed (cropLines ss x y w h))
    _ -> putStrLn "region needs four numbers: x y w h"