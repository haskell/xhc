{-# LANGUAGE DependentTypes, NoListTuplePuns, RankNTypes #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- The list literal [ref e] in fields is a call of build at -O1. A rule of
-- this module for build can change it, so GHC refuses fieldsLemma.
module NativeReflectAccumLitRule where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)
import GHC.Exts (build)

{-# RULES "build/drop" forall (g :: forall b. (T -> b -> b) -> b -> b). build g = [] #-}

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
