{-# LANGUAGE DependentTypes, ExtendedLiterals, MagicHash, UnboxedTuples #-}

-- Trapping, out-of-range, variable-argument, and mutable-cell primops must
-- remain rejected as non-total.
module TotalityPrimOpsFail where

import GHC.Exts

{-# TOTAL badQuotZero #-}
badQuotZero :: Int -> Int
badQuotZero (I# n) = I# (quotInt# n 0#)

{-# TOTAL badQuotNegOne #-}
badQuotNegOne :: Int -> Int
badQuotNegOne (I# n) = I# (quotInt# n (-1#))

{-# TOTAL badRemZero #-}
badRemZero :: Int -> Int
badRemZero (I# n) = I# (remInt# n 0#)

{-# TOTAL badRemNegOne #-}
badRemNegOne :: Int -> Int
badRemNegOne (I# n) = I# (remInt# n (-1#))

{-# TOTAL badQuotRemNegOne #-}
badQuotRemNegOne :: Int -> (Int, Int)
badQuotRemNegOne (I# n) = case quotRemInt# n (-1#) of (# q, r #) -> (I# q, I# r)

{-# TOTAL badQuotVar #-}
badQuotVar :: Int -> Int -> Int
badQuotVar (I# n) (I# d) = I# (quotInt# n d)

{-# TOTAL badQuotInt8NegOne #-}
badQuotInt8NegOne :: Int8# -> Int8#
badQuotInt8NegOne n = quotInt8# n (-1#Int8)

{-# TOTAL badQuotWordZero #-}
badQuotWordZero :: Word -> Word
badQuotWordZero (W# w) = W# (quotWord# w 0##)

{-# TOTAL badQuotWordVar #-}
badQuotWordVar :: Word -> Word -> Word
badQuotWordVar (W# w) (W# d) = W# (quotWord# w d)

{-# TOTAL badQuotRemWord2 #-}
badQuotRemWord2 :: Word -> Word -> (Word, Word)
badQuotRemWord2 (W# h) (W# l) = case quotRemWord2# h l 2## of (# q, r #) -> (W# q, W# r)

{-# TOTAL badShiftNeg #-}
badShiftNeg :: Word -> Word
badShiftNeg (W# w) = W# (uncheckedShiftL# w (-1#))

{-# TOTAL badShiftTooBig #-}
badShiftTooBig :: Word -> Word
badShiftTooBig (W# w) = W# (uncheckedShiftL# w 64#)

{-# TOTAL badShiftVar #-}
badShiftVar :: Word -> Int -> Word
badShiftVar (W# w) (I# i) = W# (uncheckedShiftL# w i)

{-# TOTAL badSraNeg #-}
badSraNeg :: Int -> Int
badSraNeg (I# n) = I# (uncheckedIShiftRA# n (-1#))

{-# TOTAL badSraTooBig #-}
badSraTooBig :: Int -> Int
badSraTooBig (I# n) = I# (uncheckedIShiftRA# n 64#)

{-# TOTAL badShiftWord8TooBig #-}
badShiftWord8TooBig :: Word8# -> Word8#
badShiftWord8TooBig w = uncheckedShiftLWord8# w 8#

{-# TOTAL badChrNeg #-}
badChrNeg :: Char
badChrNeg = C# (chr# (-1#))

{-# TOTAL badChrTooBig #-}
badChrTooBig :: Char
badChrTooBig = C# (chr# 0x110000#)

{-# TOTAL badChrVar #-}
badChrVar :: Int -> Char
badChrVar (I# i) = C# (chr# i)

{-# TOTAL badMutVar #-}
badMutVar :: Int -> State# s -> (# State# s, MutVar# s Int #)
badMutVar = newMutVar#

{-# TOTAL badReadTVar #-}
badReadTVar :: TVar# s Int -> State# s -> (# State# s, Int #)
badReadTVar = readTVar#

{-# TOTAL badWriteTVar #-}
badWriteTVar :: TVar# s Int -> Int -> State# s -> State# s
badWriteTVar = writeTVar#
