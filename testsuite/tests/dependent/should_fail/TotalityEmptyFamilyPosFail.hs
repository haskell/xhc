{-# LANGUAGE DataKinds, DependentTypes, TypeFamilies #-}
-- Negative controls for equationless closed families in strict positivity:
-- recursive occurrences inside an empty closed family (directly, negatively,
-- or through a wrapper) and open families must stay non-positive.
module TotalityEmptyFamilyPosFail where

import Data.Kind (Type)
import Data.Void (Void)

type family Emp (x :: Type) :: Type where {}

data BadEmp = MkBadEmp (Emp BadEmp)

data BadEmpArrow = MkBadEmpArrow (Emp BadEmpArrow -> Void)

data EmpWrap (a :: Type) = MkEmpWrap (Emp a)

data BadEmpWrap = MkBadEmpWrap (EmpWrap BadEmpWrap)

type family OpenF (x :: Type) :: Type

data BadOpen = MkBadOpen (OpenF Int)
