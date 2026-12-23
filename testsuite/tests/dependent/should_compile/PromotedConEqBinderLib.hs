{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module PromotedConEqBinderLib where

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
