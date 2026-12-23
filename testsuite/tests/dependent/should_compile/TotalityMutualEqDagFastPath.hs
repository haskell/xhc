{-# LANGUAGE DependentTypes #-}

-- Regression tests for Stage-0 structural SCT with cyclic-SCC pruning:
-- 1. A 12-function mutual SCC whose multi-column pattern matches emit
--    desugared fail_ continuation join points (acyclic SctEq edges) while
--    every recursive call strictly decreases the last parameter and the other
--    7 parameters generate S_7 (5040 > maxSctGraphs = 4096).
-- 2. A 6-function check/synth mutual SCC with SctEq wrapper edges
--    (cCheck -> cSynth, cCheckKind -> cSynthKind) and a strict decrease on
--    every cycle while the other 7 parameters generate S_7.
module TotalityMutualEqDagFastPath where

data Tag = TA | TB | TC
data Tree = Leaf | Branch Tree Tree

-- 1. 12-function SCC with multi-column equations (desugaring to fail_ join
--    points with SctEq edges) and strict decrease on the last Tree parameter.
{-# TOTAL w0 #-}
w0 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w0 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w0 a b c d e f g t (Branch l r) =
  w1 b a c d e f g t l + w2 b c d e f g a t r

{-# TOTAL w1 #-}
w1 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w1 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w1 a b c d e f g t (Branch l r) =
  w2 b a c d e f g t l + w3 b c d e f g a t r

{-# TOTAL w2 #-}
w2 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w2 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w2 a b c d e f g t (Branch l r) =
  w3 b a c d e f g t l + w4 b c d e f g a t r

{-# TOTAL w3 #-}
w3 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w3 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w3 a b c d e f g t (Branch l r) =
  w4 b a c d e f g t l + w5 b c d e f g a t r

{-# TOTAL w4 #-}
w4 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w4 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w4 a b c d e f g t (Branch l r) =
  w5 b a c d e f g t l + w6 b c d e f g a t r

{-# TOTAL w5 #-}
w5 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w5 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w5 a b c d e f g t (Branch l r) =
  w6 b a c d e f g t l + w7 b c d e f g a t r

-- Nested multi-column patterns emit fail_ continuations (acyclic SctEq chain).
{-# TOTAL w6 #-}
w6 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w6 a b c d e f g TA Leaf                  = a + b + c + d + e + f + g
w6 a b c d e f g TB (Branch Leaf r)       = w7 b a c d e f g TC r
w6 a b c d e f g TC (Branch (Branch l _) r) = w8 b a c d e f g TA l + w9 b c d e f g a TB r
w6 a b c d e f g _  Leaf                  = a + b + c + d + e + f + g
w6 a b c d e f g t  (Branch l r)          = w7 b a c d e f g t l + w8 b c d e f g a t r

{-# TOTAL w7 #-}
w7 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w7 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w7 a b c d e f g t (Branch l r) =
  w8 b a c d e f g t l + w9 b c d e f g a t r

{-# TOTAL w8 #-}
w8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w8 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w8 a b c d e f g t (Branch l r) =
  w9 b a c d e f g t l + w10 b c d e f g a t r

{-# TOTAL w9 #-}
w9 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w9 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w9 a b c d e f g t (Branch l r) =
  w10 b a c d e f g t l + w11 b c d e f g a t r

{-# TOTAL w10 #-}
w10 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w10 a b c d e f g _ Leaf = a + b + c + d + e + f + g
w10 a b c d e f g t (Branch l r) =
  w11 b a c d e f g t l + w0 b c d e f g a t r

{-# TOTAL w11 #-}
w11 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tag -> Tree -> Int
w11 a b c d e f g TA Leaf         = a + b + c + d + e + f + g
w11 a b c d e f g TB Leaf         = a + b + c + d + e + f + g
w11 a b c d e f g TC Leaf         = a + b + c + d + e + f + g
w11 a b c d e f g TA (Branch l r) = w0 b a c d e f g TB l + w1 b c d e f g a TC r
w11 a b c d e f g TB (Branch l r) = w1 b a c d e f g TC l + w2 b c d e f g a TA r
w11 a b c d e f g TC (Branch l r) = w2 b a c d e f g TA l + w0 b c d e f g a TB r

-- 2. 6-function check/synth mutual SCC with SctEq wrapper edges
--    (cCheck -> cSynth and cCheckKind -> cSynthKind).
{-# TOTAL cWfKind #-}
cWfKind :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cWfKind a b c d e f g Leaf         = a + b + c + d + e + f + g
cWfKind a b c d e f g (Branch l r) = cCheckKind b a c d e f g l + cWfKind b c d e f g a r

{-# TOTAL cCheckKind #-}
cCheckKind :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cCheckKind a b c d e f g t = cSynthKind a b c d e f g t

{-# TOTAL cSynthKind #-}
cSynthKind :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cSynthKind a b c d e f g Leaf         = a + b + c + d + e + f + g
cSynthKind a b c d e f g (Branch l r) = cWfKind b a c d e f g l + cSynth b c d e f g a r

{-# TOTAL cCoSynth #-}
cCoSynth :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cCoSynth a b c d e f g Leaf         = a + b + c + d + e + f + g
cCoSynth a b c d e f g (Branch l r) = cCheckKind b a c d e f g l + cCheck b c d e f g a r

{-# TOTAL cSynth #-}
cSynth :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cSynth a b c d e f g Leaf         = a + b + c + d + e + f + g
cSynth a b c d e f g (Branch l r) = cCheck b a c d e f g l + cCoSynth b c d e f g a r

{-# TOTAL cCheck #-}
cCheck :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Tree -> Int
cCheck a b c d e f g t = cSynth a b c d e f g t
