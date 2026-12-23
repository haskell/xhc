{-# LANGUAGE DependentTypes #-}
module NativeBodyExport where

import Data.Type.Equality ((:~:) (Refl))
import NativeBodyExportProv (Nat (..), Vec (..), pr (..), half, st, halfVec)
import NativeBodyExportReexport (twice (..))
import NativeBodyExportNoList (dec (..))

-- pr (..): the body reduces pr (Succ n) to n.
safeTail :: Vec a n -> Either (n :~: Zero) (Vec a (pr n))
safeTail Nil = Left Refl
safeTail (_ :> t) = Right t

-- half: the type only. The call is equal only to itself, so it agrees
-- with the type of halfVec in the defining module.
sameHalf :: Vec Bool (half (Succ (Succ Zero)))
sameHalf = halfVec

-- The re-exported st keeps its type.
tailAgain :: Vec a n -> Vec a (pr n)
tailAgain = st

-- twice (..) through a re-exporting module, and dec from a module without
-- an export list.
two :: Vec Bool (twice (Succ Zero))
two = True :> False :> Nil

one :: Vec Bool (dec (Succ (Succ Zero)))
one = True :> Nil
