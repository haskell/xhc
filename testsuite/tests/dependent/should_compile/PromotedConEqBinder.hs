{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- GHC infers the kind of 'Con OAll as'. The rewriter reduces sortOf OAll in
-- the kind argument, so it casts the argument of the coercion binder of 'Con.
-- See (EQ5) in Note [Respecting definitional equality] in GHC.Core.TyCo.Rep.
module PromotedConEqBinder where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data Sort = STy | SE
data Field = FOne Sort | FUnder Field
data Op = OAll | OApp

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OApp = SE

arity :: Op -> List Field
arity OAll = [FUnder (FOne STy)]
arity OApp = [FOne SE, FOne SE]

data Tm (s :: Sort) where
  Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s

data Args (fs :: List Field) where
  ANil :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)

data Arg (f :: Field) where
  Here :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)

conRefl :: forall (as :: Args (arity OAll)). Con OAll as :~: Con OAll as
conRefl = Refl

conReflNode :: forall (b :: Tm STy).
               Con OAll (ACons (Under (Here b)) ANil)
                 :~: Con OAll (ACons (Under (Here b)) ANil)
conReflNode = Refl
