{-# LANGUAGE LogicalTypes, MagicHash #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module LogicalDynamicSequenceRebuild (rebuildSequence) where

import qualified Data.Sequence.Internal as Seq
import GHC.Exts (Int(I#), (+#))
import LogicalNewtypeFieldProvider (SequenceBox(..))

-- Build the sequence from the finite lists supplied by the validator.
rebuildSequence :: [[Bool]] -> SequenceBox
rebuildSequence rows = build Seq.EmptyT rows
  where
    build tree [] = SequenceBox (Seq.Seq tree)
    build tree (row : rest) = build (snocTree elementSize tree (Seq.Elem row)) rest

elementSize :: Seq.Elem a -> Int
elementSize _ = I# 1#

nodeSize :: Seq.Node a -> Int
nodeSize node = case node of
  Seq.Node2 size _ _ -> size
  Seq.Node3 size _ _ _ -> size

sumSize :: Int -> Int -> Int
sumSize (I# a) (I# b) = I# (a +# b)

-- In the overflowing digit branch, recursion enters the stored middle subtree.
snocTree :: (a -> Int) -> Seq.FingerTree a -> a -> Seq.FingerTree a
snocTree measure tree value = case tree of
  Seq.EmptyT -> Seq.Single value
  Seq.Single x -> Seq.Deep (sumSize (measure x) (measure value)) (Seq.One x) Seq.EmptyT (Seq.One value)
  Seq.Deep size left middle right ->
    let nextSize = sumSize size (measure value)
    in case right of
      Seq.One a -> Seq.Deep nextSize left middle (Seq.Two a value)
      Seq.Two a b -> Seq.Deep nextSize left middle (Seq.Three a b value)
      Seq.Three a b c -> Seq.Deep nextSize left middle (Seq.Four a b c value)
      Seq.Four a b c d ->
        let node = Seq.Node3 (sumSize (measure a) (sumSize (measure b) (measure c))) a b c
        in Seq.Deep nextSize left (snocTree nodeSize middle node) (Seq.Two d value)
