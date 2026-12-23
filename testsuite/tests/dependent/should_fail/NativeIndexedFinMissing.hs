{-# LANGUAGE DependentTypes, ListTuplePuns, LinearTypes, TypeFamilies #-}
-- Coverage of retained matches. The pattern-match checker reports each
-- possible missing row. It does not report rows that a later argument or
-- a declared equality refutes.
module NativeIndexedFinMissing where
import NativeIndexedFinGate
import PackedVecLibrary (Nat(..), Vec(..), sourceLength (..))
import ParameterizedIndexLibrary (Fin(..))

type family Unknown (g :: Gate) :: Bool where
    Unknown ('Open b) = 'True

type family Always (g :: Gate) :: Bool where
    Always ('Open b) = 'True
    Always ('Shut b) = 'True

inhabited :: foreach (g :: Gate) -> Ticket (Always g) -> Bool
inhabited (Open b) Granted = b

-- No warning: the type oracle treats Unknown ('Shut b) ~ 'True as
-- insoluble, so the forced witness refutes the Shut row.
stuck :: foreach (g :: Gate) -> Ticket (Unknown g) -> Bool
stuck (Open b) Granted = b

noSplit :: foreach (g :: Gate) -> Ticket (Ready g) -> Bool
noSplit (Open b) _ = b

lazySplit :: foreach (g :: Gate) -> Ticket (Ready g) -> Bool
lazySplit (Open b) ~Granted = b

unrelatedLen :: forall n m a. foreach (xs :: [a]) -> (m ~ sourceLength xs) => Fin n %1 -> a
unrelatedLen (x : _) FZ = x
unrelatedLen (_ : xs) (FS i) = unrelatedLen xs i

onlyNil :: forall a b. foreach (xs :: [a]) -> foreach (ys :: [b])
        -> (sourceLength xs ~ sourceLength ys) => Vec (a, b) (sourceLength xs)
onlyNil [] [] = VNil

unrelatedAmbient :: forall n p. (n ~ 'Z) => foreach (x :: Nat) -> foreach (y :: Nat)
                 -> (x ~ p, y ~ p) => Vec Bool x
unrelatedAmbient Z Z = VNil
