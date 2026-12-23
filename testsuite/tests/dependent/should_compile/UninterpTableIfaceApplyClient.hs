{-# LANGUAGE DependentTypes #-}
-- Loads Mid unfoldings while Defs.f is loaded from Defs as a VanillaId.
module UninterpTableIfaceApplyClient (call, callNoInline, callDirect, usePlain) where

import Data.Type.Equality ((:~:))
import UninterpTableIfaceApplyDefs (Nat(..), f)
import UninterpTableIfaceApplyMid (G(..), mk, mkNoInline, mkDirect)

usePlain :: Nat -> Bool
usePlain = f

call :: foreach (n :: Nat) -> Maybe (G n)
call n = mk n

callNoInline :: foreach (n :: Nat) -> Maybe (G n)
callNoInline n = mkNoInline n

callDirect :: foreach (n :: Nat) -> Maybe (f n :~: True)
callDirect n = mkDirect n
