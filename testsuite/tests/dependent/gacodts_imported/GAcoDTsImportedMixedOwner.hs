{-# LANGUAGE GAcoDTs #-}

module GAcoDTsImportedMixedOwner where

import qualified Observers as O (Stream, hd)
import qualified Storage as S (Stream(Cons))

data Local where
  tl :: Local -> Bool

bad :: Bool -> O.Stream Bool
O.hd (bad x) = x
tl (bad x) = x
