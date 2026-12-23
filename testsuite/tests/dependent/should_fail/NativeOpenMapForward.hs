{-# OPTIONS_GHC -fomit-interface-pragmas #-} {-# OPTIONS_GHC -fwrite-source-equations #-}
module NativeOpenMapForward (flipBool) where

flipBool :: Bool -> Bool
flipBool = not
