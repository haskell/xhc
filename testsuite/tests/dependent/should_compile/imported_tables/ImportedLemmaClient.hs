{-# LANGUAGE DependentTypes #-}
module ImportedLemmaClient (useLemma) where

import Data.Type.Equality ((:~:) (..))
import ImportedLemma (andTrue)

useLemma :: (True && False) :~: False
useLemma = andTrue @False
