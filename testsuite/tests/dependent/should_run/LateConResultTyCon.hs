{-# LANGUAGE DependentTypes, StandaloneKindSignatures, TypeFamilies #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import LateConResultTyConProv

type UnAtM :: forall (m :: Maybe (Fin (S Z))) -> AtM (S Z) m -> Bool
type family UnAtM m a where
  UnAtM (Just i) ('AtM (S Z) i) = True

type UnAtS :: forall (i :: Fin (S (S Z))) -> AtS (S (S Z)) i -> Bool
type family UnAtS i a where
  UnAtS (FS i) ('AtS (S Z) i) = True

promotedM :: UnAtM (Just (FZ @Z)) ('AtM (S Z) (FZ @Z)) :~: True
promotedM = Refl

promotedS :: UnAtS (FS (FZ @Z)) ('AtS (S Z) (FZ @Z)) :~: True
promotedS = Refl

{-# NOINLINE sampleAtM #-}
sampleAtM :: AtM (S (S Z)) (Just (FS (FZ @Z)))
sampleAtM = AtM (S (S Z)) (type (FS (FZ @Z)))

{-# NOINLINE sampleAtS #-}
sampleAtS :: AtS (S (S Z)) (FS (FZ @Z))
sampleAtS = AtS (S Z) (type (FZ @Z))

{-# NOINLINE sampleTriple #-}
sampleTriple :: Triple (S Z) (Just (FZ @Z)) (TagJustZ @Z)
sampleTriple = Triple (S Z) (type (FZ @Z)) (type (TagJustZ @Z))

{-# NOINLINE sampleIndexedMaybe #-}
sampleIndexedMaybe :: IndexedMaybe (S (S Z)) (Maybe Int)
sampleIndexedMaybe = IndexedMaybe (S (S Z)) 99

main :: IO ()
main =
  case (promotedM, promotedS) of
    (Refl, Refl) -> do
      print (fst (readAtM sampleAtM))
      print (fst (readAtMJust sampleAtM))
      print (fst (readAtS sampleAtS))
      print (fst (readTriple sampleTriple))
      print (readIndexedMaybe sampleIndexedMaybe)
