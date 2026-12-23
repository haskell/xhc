{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
module NonRecGuardSourceTable where

import Data.Type.Equality ((:~:)(..))
import NonRecGuardSourceTableLib

okNil :: validKeys PInt [] :~: True
okNil = Refl

okFloat :: validKeys PFloat [LInt 0] :~: False
okFloat = Refl

okMatch :: validKeys PInt [LInt 1, LInt 2] :~: True
okMatch = Refl

okMismatch :: validKeys PInt [LFloat 1] :~: False
okMismatch = Refl

okSecondMismatch :: validKeys PInt [LInt 1, LChar 2] :~: False
okSecondMismatch = Refl

okStandaloneMatch :: validKeysStandalone PChar [LChar 1, LChar 2] :~: True
okStandaloneMatch = Refl

okStandaloneFloat :: validKeysStandalone PDouble [LInt 0] :~: False
okStandaloneFloat = Refl

okStandaloneMismatch :: validKeysStandalone PChar [LInt 0] :~: False
okStandaloneMismatch = Refl

okSingleTrue :: validSingle PInt (LInt 1) :~: True
okSingleTrue = Refl

okSingleFalse :: validSingle PInt (LChar 1) :~: False
okSingleFalse = Refl

okHeadPrimTrue :: validHeadPrim PInt [PInt] :~: True
okHeadPrimTrue = Refl

okHeadPrimFalse :: validHeadPrim PInt [PChar] :~: False
okHeadPrimFalse = Refl
