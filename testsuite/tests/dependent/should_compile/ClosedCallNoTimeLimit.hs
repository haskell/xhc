{-# LANGUAGE DependentTypes #-}
-- A closed call in a type has no time limit. This call runs for about
-- 15 seconds in the interpreter. GHC gives the result 50000000 and Refl
-- type-checks. With a time limit of 10 seconds, the call became an opaque
-- term and the proof failed. The test uses -v0 to remove the notice that GHC
-- prints after 10 seconds, because the run time depends on the machine.
module ClosedCallNoTimeLimit where

import Data.Type.Equality ((:~:)(..))
import Numeric.Natural (Natural)

count :: Natural -> Natural -> Natural
count acc n = if n == 0 then acc else let next = acc + 1 in next `seq` count next (n - 1)

proof :: count 0 50000000 :~: 50000000
proof = Refl
