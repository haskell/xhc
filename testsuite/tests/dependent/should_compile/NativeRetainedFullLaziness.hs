{-# LANGUAGE DependentTypes #-}

module NativeRetainedFullLaziness (equalIndexRep) where

import Data.Type.Equality ((:~:)(Refl))

data Ty = LiftedType | Prim Bool
data Rep = Lifted | IntRep | WordRep

data Wf t where
  Boxed :: Wf LiftedType
  Unboxed :: Wf (Prim p)

repOf :: foreach (t :: Ty) -> Wf t -> Rep
repOf t wf = case wf of
  Boxed -> Lifted
  Unboxed -> case t of
    Prim False -> IntRep
    Prim True -> WordRep

eqRep :: foreach (a :: Rep) (b :: Rep) -> Maybe (a :~: b)
eqRep Lifted Lifted = Just Refl
eqRep IntRep IntRep = Just Refl
eqRep WordRep WordRep = Just Refl
eqRep _ _ = Nothing

equalIndexRep :: foreach (a :: Ty) (b :: Ty) -> Wf a -> Wf b -> Bool
equalIndexRep a b wa wb = case eqRep (repOf a wa) (repOf b wb) of
  Just Refl -> True
  Nothing -> False
