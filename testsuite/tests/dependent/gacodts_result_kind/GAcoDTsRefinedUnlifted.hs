{-# LANGUAGE GAcoDTs,GADTs,DataKinds,MagicHash #-}
module GAcoDTsRefinedUnlifted where
import GHC.Exts (Int#)
data N = Z | S N
data C (n :: N) where
  obs :: C ('S k) -> Int#
