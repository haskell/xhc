{-# LANGUAGE GAcoDTs #-}

module Qualified (fromFacade) where

import qualified Facade as F

{-# NOINLINE fromFacade #-}
fromFacade :: Bool -> F.Stream Bool
F.hd (fromFacade b) = b
F.tl (fromFacade b) = fromFacade b
