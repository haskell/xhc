{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}
-- A DAG of lazy fields under a domain with a strict field. Each of Ak and Bk
-- has a field of each type below it, so there are 2^30 paths but only 62
-- types. The domain has a strict field, so the table takes the indexed domain
-- path, which checks the fields for strict positivity in each datatype that
-- they mention. The check must visit each datatype once. The test has a short
-- time limit for this reason.
-- See Note [Hereditary positivity in source tables] in GHC.Tc.Gen.SourceTable.
module StrictDomainDagLargeElim where

import Data.Kind (Type)

data A0 = A0a | A0b
data B0 = B0a | B0b
data A1 = MkA1 A0 B0 | ZA1
data B1 = MkB1 A0 B0 | ZB1
data A2 = MkA2 A1 B1 | ZA2
data B2 = MkB2 A1 B1 | ZB2
data A3 = MkA3 A2 B2 | ZA3
data B3 = MkB3 A2 B2 | ZB3
data A4 = MkA4 A3 B3 | ZA4
data B4 = MkB4 A3 B3 | ZB4
data A5 = MkA5 A4 B4 | ZA5
data B5 = MkB5 A4 B4 | ZB5
data A6 = MkA6 A5 B5 | ZA6
data B6 = MkB6 A5 B5 | ZB6
data A7 = MkA7 A6 B6 | ZA7
data B7 = MkB7 A6 B6 | ZB7
data A8 = MkA8 A7 B7 | ZA8
data B8 = MkB8 A7 B7 | ZB8
data A9 = MkA9 A8 B8 | ZA9
data B9 = MkB9 A8 B8 | ZB9
data A10 = MkA10 A9 B9 | ZA10
data B10 = MkB10 A9 B9 | ZB10
data A11 = MkA11 A10 B10 | ZA11
data B11 = MkB11 A10 B10 | ZB11
data A12 = MkA12 A11 B11 | ZA12
data B12 = MkB12 A11 B11 | ZB12
data A13 = MkA13 A12 B12 | ZA13
data B13 = MkB13 A12 B12 | ZB13
data A14 = MkA14 A13 B13 | ZA14
data B14 = MkB14 A13 B13 | ZB14
data A15 = MkA15 A14 B14 | ZA15
data B15 = MkB15 A14 B14 | ZB15
data A16 = MkA16 A15 B15 | ZA16
data B16 = MkB16 A15 B15 | ZB16
data A17 = MkA17 A16 B16 | ZA17
data B17 = MkB17 A16 B16 | ZB17
data A18 = MkA18 A17 B17 | ZA18
data B18 = MkB18 A17 B17 | ZB18
data A19 = MkA19 A18 B18 | ZA19
data B19 = MkB19 A18 B18 | ZB19
data A20 = MkA20 A19 B19 | ZA20
data B20 = MkB20 A19 B19 | ZB20
data A21 = MkA21 A20 B20 | ZA21
data B21 = MkB21 A20 B20 | ZB21
data A22 = MkA22 A21 B21 | ZA22
data B22 = MkB22 A21 B21 | ZB22
data A23 = MkA23 A22 B22 | ZA23
data B23 = MkB23 A22 B22 | ZB23
data A24 = MkA24 A23 B23 | ZA24
data B24 = MkB24 A23 B23 | ZB24
data A25 = MkA25 A24 B24 | ZA25
data B25 = MkB25 A24 B24 | ZB25
data A26 = MkA26 A25 B25 | ZA26
data B26 = MkB26 A25 B25 | ZB26
data A27 = MkA27 A26 B26 | ZA27
data B27 = MkB27 A26 B26 | ZB27
data A28 = MkA28 A27 B27 | ZA28
data B28 = MkB28 A27 B27 | ZB28
data A29 = MkA29 A28 B28 | ZA29
data B29 = MkB29 A28 B28 | ZB29
data A30 = MkA30 A29 B29 | ZA30
data B30 = MkB30 A29 B29 | ZB30

data T = MkT !A30 | NoT

f :: T -> Type
f NoT     = Int
f (MkT _) = Bool

-- The DAG in a negative position. The check asks whether A30 reaches a
-- target ('reachesTarget'), and checks A30 on its own.
data W = MkW (A30 -> Int)
data U = MkU !W | NoU

g :: U -> Type
g NoU     = Int
g (MkU _) = Bool
