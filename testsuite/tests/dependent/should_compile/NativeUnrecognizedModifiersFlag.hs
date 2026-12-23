{-# LANGUAGE Modifiers, DataKinds #-}

-- The flag -Wunrecognized-modifiers is an alias for
-- -Wunrecognised-modifiers. The test compiles with -Werror and
-- -Wno-unrecognized-modifiers, so the unrecognised modifier %True must
-- give no warning, and GHC must know the flag.
module NativeUnrecognizedModifiersFlag where

f :: Int %True -> Int
f x = x
