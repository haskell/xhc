{-# LANGUAGE DependentTypes #-}
-- SpecConstr at -O2 must not specialise on a constructor with a type binder
-- after a retained field (MkR3): the specialisation would bind the type
-- variable before the field its kind mentions, and Core Lint rejected it.
-- See Note [SpecConstr and constructor telescopes].
module RetainedTeleSpecConstr where
import RetainedTeleSpecConstrDefs
-- strict consumers and producers: demand analysis, worker/wrapper, CPR
s1 :: R1 -> Int -> Int
s1 (MkR1 _ x) acc = if x > 0 then s1 (MkR1 Z (x - 1)) (acc + x) else acc
s2 :: R2 m -> Int
s2 (MkR2 _ x) = x * 2
s3 :: R3 -> Int -> Int
s3 r@(MkR3 n q x) acc = if x > 0 then s3 (MkR3 n q (x - 1)) (acc + x) else acc
s4 :: R4 -> Int
s4 (MkR4 _ _ _ x) = x + 1
s5 :: R5 m -> Int
s5 (MkR5 _ x) = x
mk1 :: Int -> R1
mk1 x = MkR1 Z (x + 1)
mk3 :: foreach (n :: Nat) -> Int -> R3
mk3 n x = MkR3 n @MkTag MkQ (x + 1)
-- a record of retained-constructor fields, unpacked
data W = W {-# UNPACK #-} !R1 {-# UNPACK #-} !R3 {-# UNPACK #-} !(R2 (S Z))
w :: W -> Int
w (W a b c) = s1 a 0 + s3 b 0 + s2 c
