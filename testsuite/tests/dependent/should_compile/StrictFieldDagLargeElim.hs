{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}
-- A DAG of strict newtype fields. Each Pk has two strict fields of the type
-- below it, so there are 2^28 paths but only 58 types. The domain D has a
-- lazy field, so the table takes the ordinary domain path, and only the
-- expansion of the rows walks the DAG. The expansion checks the field types
-- for a strict cycle. This check must visit each type once. The test has a
-- short time limit for this reason. The rows of f then exceed the limit
-- ('maxEmbRows'), so the table for f declines.
-- See Note [Strict fields in source tables] in GHC.Tc.Gen.SourceTable.
module StrictFieldDagLargeElim where

import Data.Kind (Type)

data P0 = A0 | B0
newtype N0 = MkN0 P0
data P1 = MkP1 !N0 !N0 | Z1
newtype N1 = MkN1 P1
data P2 = MkP2 !N1 !N1 | Z2
newtype N2 = MkN2 P2
data P3 = MkP3 !N2 !N2 | Z3
newtype N3 = MkN3 P3
data P4 = MkP4 !N3 !N3 | Z4
newtype N4 = MkN4 P4
data P5 = MkP5 !N4 !N4 | Z5
newtype N5 = MkN5 P5
data P6 = MkP6 !N5 !N5 | Z6
newtype N6 = MkN6 P6
data P7 = MkP7 !N6 !N6 | Z7
newtype N7 = MkN7 P7
data P8 = MkP8 !N7 !N7 | Z8
newtype N8 = MkN8 P8
data P9 = MkP9 !N8 !N8 | Z9
newtype N9 = MkN9 P9
data P10 = MkP10 !N9 !N9 | Z10
newtype N10 = MkN10 P10
data P11 = MkP11 !N10 !N10 | Z11
newtype N11 = MkN11 P11
data P12 = MkP12 !N11 !N11 | Z12
newtype N12 = MkN12 P12
data P13 = MkP13 !N12 !N12 | Z13
newtype N13 = MkN13 P13
data P14 = MkP14 !N13 !N13 | Z14
newtype N14 = MkN14 P14
data P15 = MkP15 !N14 !N14 | Z15
newtype N15 = MkN15 P15
data P16 = MkP16 !N15 !N15 | Z16
newtype N16 = MkN16 P16
data P17 = MkP17 !N16 !N16 | Z17
newtype N17 = MkN17 P17
data P18 = MkP18 !N17 !N17 | Z18
newtype N18 = MkN18 P18
data P19 = MkP19 !N18 !N18 | Z19
newtype N19 = MkN19 P19
data P20 = MkP20 !N19 !N19 | Z20
newtype N20 = MkN20 P20
data P21 = MkP21 !N20 !N20 | Z21
newtype N21 = MkN21 P21
data P22 = MkP22 !N21 !N21 | Z22
newtype N22 = MkN22 P22
data P23 = MkP23 !N22 !N22 | Z23
newtype N23 = MkN23 P23
data P24 = MkP24 !N23 !N23 | Z24
newtype N24 = MkN24 P24
data P25 = MkP25 !N24 !N24 | Z25
newtype N25 = MkN25 P25
data P26 = MkP26 !N25 !N25 | Z26
newtype N26 = MkN26 P26
data P27 = MkP27 !N26 !N26 | Z27
newtype N27 = MkN27 P27
data P28 = MkP28 !N27 !N27 | Z28
newtype N28 = MkN28 P28

data T = MkT !N28 | NoT
data D = MkD T

f :: D -> Type
f (MkD NoT) = Int
f _         = Bool

-- Polymorphic recursion: each type on the path is new. The table declines.
data L a = MkL !(L (Maybe a)) | NoL
data E = MkE (L Bool)

l :: E -> Type
l (MkE NoL) = Int
l _           = Bool
