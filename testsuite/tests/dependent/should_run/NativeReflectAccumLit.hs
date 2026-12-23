{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- A walk over a list of tags with an accumulator, with a list literal in
-- the accumulator step. With rewrite rules on (-O1, -O2), the desugarer
-- writes the list literal [ref e] with build. GHC must still give fields
-- its equations, so that fieldsLemma holds at every optimisation level.
module NativeReflectAccumLit where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data Tg = Tm | Ty

data E = C | S E

data T = P (List T) | L

ref :: E -> T
ref C = P []
ref (S e) = P (ref e : [])

app :: List T -> List T -> List T
app [] ys = ys
app (x : xs) ys = x : app xs ys

fields :: List Tg -> List E -> List T -> List T
fields [] _ acc = acc
fields (Ty : ord) es acc = fields ord es acc
fields (Tm : ord) (e : es) acc = fields ord es (app acc [ref e])
fields (Tm : _) [] acc = acc

fieldsLemma :: foreach (e :: E) -> fields (Tm : []) (e : []) [] :~: ref e : []
fieldsLemma _ = Refl
