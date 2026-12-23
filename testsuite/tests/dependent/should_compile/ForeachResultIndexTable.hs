{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Another module reduces the tables of ForeachResultIndexTableLib.
module ForeachResultIndexTable where

import Data.Type.Equality ((:~:) (Refl))
import ForeachResultIndexTableLib

pickTy :: forall (a :: Tm STy) (e :: Tm SE). pick STy ('Repl a e) :~: a
pickTy = Refl

pickE :: forall (a :: Tm STy) (e :: Tm SE). pick SE ('Repl a e) :~: e
pickE = Refl

pickOrJust :: forall (s :: Sort) (r :: Repl) (y :: Nat). pickOr s r (Just y) :~: Leaf y
pickOrJust = Refl

pickOrNothing :: forall (a :: Tm STy) (e :: Tm SE). pickOr SE ('Repl a e) Nothing :~: e
pickOrNothing = Refl

substTmVar :: forall (s :: Sort) (r :: Repl) (x :: Nat). substTm r ('Var s x) :~: 'Leaf x
substTmVar = Refl

pickPlainTy :: forall (a :: Plain) (e :: Plain). pickPlain STy ('ReplPlain a e) :~: a
pickPlainTy = Refl
