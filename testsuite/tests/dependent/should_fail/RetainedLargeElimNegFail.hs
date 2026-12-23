{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module RetainedLargeElimNegFail where

import Data.Type.Equality ((:~:) (Refl))
import RetainedLargeElimNegLib

checkDN :: forall (f :: DirectNeg -> Nat). bigDN (MkDN Z f) :~: Int
checkDN = Refl

checkMutA :: forall (f :: MutB -> Nat). bigMutA (MkMutA Z f) :~: Int
checkMutA = Refl

checkMutA2 :: forall (b :: MutB2). bigMutA2 (MkMutA2 Z b) :~: Int
checkMutA2 = Refl

checkNN :: forall (l :: Loop). bigNN (MkNN Z l) :~: Int
checkNN = Refl

checkInd :: forall (m :: Mid). bigInd (MkInd Z m) :~: Int
checkInd = Refl

checkBG :: bigBG (MkBG Z NGNil) :~: Int
checkBG = Refl

checkTN :: forall (t :: TeleNeg BadTN). bigTN (MkBadTN Z t) :~: Int
checkTN = Refl

checkTP0 :: forall (f :: TelePos0 -> Nat). bigTP0 (MkBadTP0 Z f) :~: Int
checkTP0 = Refl

checkHide :: forall (h :: Hide BadHide). bigHide (MkBadHide Z h) :~: Int
checkHide = Refl

checkHide0 :: forall (f :: Hide0 -> Nat). bigHide0 (MkBadHide0 Z f) :~: Int
checkHide0 = Refl
