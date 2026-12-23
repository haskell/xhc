{-# LANGUAGE GAcoDTs, GADTs, DataKinds, MagicHash #-}
module GAcoDTsShadowedUnlifted where
import GHC.Exts (Int#)
data N = Z | S N
data C (n :: N) where
  obs :: C ('S n) -> Int#
