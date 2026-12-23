{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Sample.Induction where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, P)
import Sample.Rows (Join, Length(..), OtherLength)

rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl

bottomProof :: foreach (n %L :: Length) -> Join n 'Start :~: n
bottomProof Start = error "bottom proof"
bottomProof (Next k) = case bottomProof k of Refl -> Refl

unrelatedProof :: foreach (n %L :: Length) -> Join n 'Start :~: n
unrelatedProof Start = Refl
unrelatedProof (Next k) = case rightIdentity k of Refl -> Refl

wrongPredecessor :: foreach (n %L :: Length) -> Join n 'Start :~: n
wrongPredecessor Start = Refl
wrongPredecessor (Next k) = case wrongPredecessor (Next k) of Refl -> Refl

reversedProof :: foreach (n %L :: Length) -> n :~: Join n 'Start
reversedProof Start = Refl
reversedProof (Next k) = case reversedProof k of Refl -> Refl

otherFamily :: foreach (n %L :: Length) -> OtherLength n :~: n
otherFamily Start = Refl
otherFamily (Next k) = case otherFamily k of Refl -> Refl

programmaticProof :: foreach (n %P :: Length) -> Join n 'Start :~: n
programmaticProof Start = Refl
programmaticProof (Next k) = case programmaticProof k of Refl -> Refl
