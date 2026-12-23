module Lookalike (hd) where

import qualified Provider as P

hd :: P.Stream a -> a
hd = P.hd
