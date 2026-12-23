{-# LANGUAGE TypeFamilies #-}
module ZapProvider (Recurse, provider) where

type family Recurse a where
    Recurse [a] = Recurse a
    Recurse Int = Bool

{-# INLINE provider #-}
provider :: () -> Recurse [Int]
provider () = True
