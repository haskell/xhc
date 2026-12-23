{-# LANGUAGE ExplicitLevelImports, GAcoDTs #-}

module GAcoDTsImportedStageUsage (observe) where

import quote qualified Provider as QuoteOwner (Stream(Cons))
import qualified Facade as RuntimeOwner (Stream(Cons))
import quote qualified Provider as O (hd, tl)
import qualified Provider as O (hd, tl)
import qualified Provider as R (Stream, hd, tl)

make :: Bool -> R.Stream Bool
O.hd (make x) = x
O.tl (make x) = make (not x)

observe :: (Bool, Bool)
observe = (R.hd (make True), R.hd (R.tl (make True)))
