{-# LANGUAGE DataKinds, MagicHash, NoDependentTypes, TypeFamilies #-}
module NativeUnboxedCharPrimEscape where
import GHC.Exts (Char(C#), Char#)
type Escape :: Char -> Char#
type family Escape c where
  Escape ('C# x) = x
