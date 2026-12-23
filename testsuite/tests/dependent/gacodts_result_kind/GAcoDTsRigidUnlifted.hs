{-# LANGUAGE GAcoDTs, GADTs, DataKinds, MagicHash #-}
module GAcoDTsRigidUnlifted where
import GHC.Exts (Int#)
data N = Z | S N
data C (n :: N) where
  obs :: C 'Z -> Int#
