{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
module ThickFinSubtermCert where

import Data.Type.Equality ((:~:) (Refl))
import ThickFinSubtermCertProv

recMFZero :: recMF (FZ :: Fin (Succ Zero)) :~: MFNothing
recMFZero = Refl

recMFOne :: recMF (FS FZ :: Fin (Succ (Succ Zero))) :~: MFJust FZ
recMFOne = Refl

recMFTwo :: recMF (FS (FS FZ) :: Fin (Succ (Succ (Succ Zero)))) :~: MFJust (FS FZ)
recMFTwo = Refl
