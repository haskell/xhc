{-# LANGUAGE DependentTypes #-}

-- Check that structural recursion over a large algebraic datatype with many
-- constructors terminates without exceeding the size-change call graph limit.
module TotalityLargeAdtSct where

data BigExpr
  = E01 BigExpr | E02 BigExpr | E03 BigExpr | E04 BigExpr | E05 BigExpr
  | E06 BigExpr | E07 BigExpr | E08 BigExpr | E09 BigExpr | E10 BigExpr
  | E11 BigExpr | E12 BigExpr | E13 BigExpr | E14 BigExpr | E15 BigExpr
  | E16 BigExpr | E17 BigExpr | E18 BigExpr | E19 BigExpr | E20 BigExpr
  | E21 BigExpr | E22 BigExpr | E23 BigExpr | E24 BigExpr | E25 BigExpr
  | ELeaf

data Tag
  = T01 | T02 | T03 | T04 | T05 | T06 | T07 | T08 | T09 | T10
  | T11 | T12 | T13 | T14 | T15 | T16 | T17 | T18 | T19 | T20
  | T21 | T22 | T23 | T24 | T25

walk :: BigExpr -> Tag -> Bool
walk ELeaf   _ = True
walk (E01 x) t = walkTag x t
walk (E02 x) t = walkTag x t
walk (E03 x) t = walkTag x t
walk (E04 x) t = walkTag x t
walk (E05 x) t = walkTag x t
walk (E06 x) t = walkTag x t
walk (E07 x) t = walkTag x t
walk (E08 x) t = walkTag x t
walk (E09 x) t = walkTag x t
walk (E10 x) t = walkTag x t
walk (E11 x) t = walkTag x t
walk (E12 x) t = walkTag x t
walk (E13 x) t = walkTag x t
walk (E14 x) t = walkTag x t
walk (E15 x) t = walkTag x t
walk (E16 x) t = walkTag x t
walk (E17 x) t = walkTag x t
walk (E18 x) t = walkTag x t
walk (E19 x) t = walkTag x t
walk (E20 x) t = walkTag x t
walk (E21 x) t = walkTag x t
walk (E22 x) t = walkTag x t
walk (E23 x) t = walkTag x t
walk (E24 x) t = walkTag x t
walk (E25 x) t = walkTag x t

walkTag :: BigExpr -> Tag -> Bool
walkTag x T01 = walk x T02
walkTag x T02 = walk x T03
walkTag x T03 = walk x T04
walkTag x T04 = walk x T05
walkTag x T05 = walk x T06
walkTag x T06 = walk x T07
walkTag x T07 = walk x T08
walkTag x T08 = walk x T09
walkTag x T09 = walk x T10
walkTag x T10 = walk x T11
walkTag x T11 = walk x T12
walkTag x T12 = walk x T13
walkTag x T13 = walk x T14
walkTag x T14 = walk x T15
walkTag x T15 = walk x T16
walkTag x T16 = walk x T17
walkTag x T17 = walk x T18
walkTag x T18 = walk x T19
walkTag x T19 = walk x T20
walkTag x T20 = walk x T21
walkTag x T21 = walk x T22
walkTag x T22 = walk x T23
walkTag x T23 = walk x T24
walkTag x T24 = walk x T25
walkTag x T25 = walk x T01
