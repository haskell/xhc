{-# LANGUAGE DependentTypes #-}
module WithheldBodyCallbackFailDef (R (MkR), getA) where

-- Record selector getA is exported without (..), so its body is withheld.
data R = MkR { getA :: Bool }
