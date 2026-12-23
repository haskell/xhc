{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Pair a b = MkPair a b

data Exists (p :: b -> Type) where
  MkExists :: forall (b :: Type) (p :: b -> Type).
              foreach (y :: b) -> p y -> Exists p

data Factor (p :: Pair a b -> Type) (r :: a -> Type) (e :: Exists p) where
  MkFactor :: forall a b (p :: Pair a b -> Type) (r :: a -> Type)
                     (x :: a) (y :: b) (w :: p (MkPair x y)).
              r x -> Factor p r (MkExists (MkPair x y) w)

data Res (p :: Pair a b -> Type) (e1 :: Exists p) (e2 :: Exists p) where
  MkRes :: forall a b (p :: Pair a b -> Type)
                  (p1 :: Pair a b) (w1 :: p p1)
                  (p2 :: Pair a b) (w2 :: p p2).
           Int -> Res p (MkExists p1 w1) (MkExists p2 w2)

data Tag (x :: Pair Int Bool) where
  MkTag :: Int -> Tag x

data Witness (a :: Int) where
  MkWitness :: Int -> Witness a

-- | Two nested retained constructor patterns inside a lambda before a GADT match.
lamNested :: forall a b (p :: Pair a b -> Type) (r :: a -> Type).
             (forall (x :: a). r x -> Int) ->
             foreach (e1 :: Exists p) (e2 :: Exists p) ->
             Factor p r e2 ->
             Res p e1 e2
lamNested f =
  \(MkExists (MkPair _ _) _) (MkExists (MkPair _ _) _) (MkFactor rx) ->
    MkRes (f rx)

-- | Same pattern shape in a top-level function equation using bound fields.
eqNested :: (forall (x :: Int). Witness x -> Int) ->
            foreach (e1 :: Exists Tag) (e2 :: Exists Tag) ->
            Factor Tag Witness e2 ->
            Res Tag e1 e2
eqNested f (MkExists (MkPair _ y1) w1)
           (MkExists (MkPair _ y2) w2)
           (MkFactor rx) =
  case (w1, w2) of
    (MkTag t1, MkTag t2) ->
      MkRes (f rx + t1 + t2 + (if y1 then 10 else 0) + (if y2 then 20 else 0))

-- | Mixed outer ordinary constructor wrapping a retained-field constructor
-- with a nested constructor field before a GADT match.
data MixedFactor (p :: Pair a b -> Type) (q :: Pair (Exists p) c) where
  MkMixedFactor :: forall a b c (p :: Pair a b -> Type)
                          (x :: a) (y :: b) (w :: p (MkPair x y)) (z :: c).
                   Int -> MixedFactor p (MkPair (MkExists (MkPair x y) w) z)

mixedLam :: forall a b c (p :: Pair a b -> Type).
            foreach (q :: Pair (Exists p) c) ->
            MixedFactor p q ->
            (q :~: q, Int)
mixedLam = \(MkPair (MkExists (MkPair _ _) _) _) (MkMixedFactor k) -> (Refl, k)

-- | Multi-row matching on nested constructors inside a retained-field constructor.
data Flag a = FlagOff a | FlagOn a

data FlagTag (x :: Flag Int) where
  MkFlagTag :: FlagTag x

multiRow :: foreach (e :: Exists FlagTag) -> (e :~: e) -> Int
multiRow (MkExists (FlagOff n) _) Refl = n
multiRow (MkExists (FlagOn  n) _) Refl = n + 100

-- | User alias on a nested retained field before a GADT match.
aliasLam :: forall a b (p :: Pair a b -> Type) (r :: a -> Type).
            (forall (x :: a). r x -> Int) ->
            foreach (e :: Exists p) ->
            Factor p r e ->
            (e :~: e, Int)
aliasLam f = \(MkExists _p@(MkPair _ _) _) (MkFactor rx) -> (Refl, f rx)

readRes :: Res p e1 e2 -> Int
readRes (MkRes n) = n

runWith :: foreach (x1 :: Int) (x2 :: Int) (pBad :: Pair Int Bool) ->
           Tag (MkPair x1 True) -> Tag (MkPair x2 False) -> Tag pBad -> IO ()
runWith x1 x2 pBad t1 t2 tBoom = do
  let unWit :: forall (x :: Int). Witness x -> Int
      unWit (MkWitness k) = k
  -- Force the results while leaving unused inner fields unevaluated.
  print (readRes (lamNested @Int @Bool @Tag @Witness unWit
                    (MkExists (MkPair x1 True) t1)
                    (MkExists (MkPair x2 False) t2)
                    (MkFactor (MkWitness 7))))
  print (readRes (eqNested unWit (MkExists (MkPair x1 True) t1)
                                 (MkExists (MkPair x2 False) t2)
                                 (MkFactor (MkWitness 7))))
  print (snd (mixedLam @Int @Bool @Char @Tag
                (MkPair (MkExists (MkPair x1 True) t1) 'c')
                (MkMixedFactor 13)))
  let bf = MkExists (FlagOff 5) MkFlagTag :: Exists FlagTag
      bt = MkExists (FlagOn  5) MkFlagTag :: Exists FlagTag
  print (multiRow bf Refl, multiRow bt Refl)
  print (snd (aliasLam @Int @Bool @Tag @Witness unWit
                (MkExists (MkPair x2 False) t2)
                (MkFactor (MkWitness 7))))
  -- Matching the outer or nested constructor forces bottom; unused fields stay lazy.
  r <- try (evaluate (readRes (lamNested @Int @Bool @Tag @Witness unWit
                                 (MkExists pBad tBoom)
                                 (MkExists (MkPair x2 False) t2)
                                 (MkFactor (MkWitness 7))))) :: IO (Either ErrorCall Int)
  print (either (const True) (const False) r)

main :: IO ()
main =
  let x1 = error "unused first x" :: Int
      x2 = error "unused second x" :: Int
      pBad = error "nested pair forced" :: Pair Int Bool
  in runWith x1 x2 pBad (MkTag 1) (MkTag 2) (MkTag 3)
