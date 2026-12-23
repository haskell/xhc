{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LambdaCase #-}
module CharTableCompactDef
  ( mapChar (..)
  , isMapped (..)
  ) where

{-# NOINLINE mapChar #-}
mapChar :: Char -> Char
mapChar = \case
  'a' -> 'A'; 'b' -> 'B'; 'c' -> 'C'; 'd' -> 'D'; 'e' -> 'E'
  'f' -> 'F'; 'g' -> 'G'; 'h' -> 'H'; 'i' -> 'I'; 'j' -> 'J'
  'k' -> 'K'; 'l' -> 'L'; 'm' -> 'M'; 'n' -> 'N'; 'o' -> 'O'
  'p' -> 'P'; 'q' -> 'Q'; 'r' -> 'R'; 's' -> 'S'; 't' -> 'T'
  'u' -> 'U'; 'v' -> 'V'; 'w' -> 'W'; 'x' -> 'X'; 'y' -> 'Y'; 'z' -> 'Z'
  '\x00e0' -> '\x00c0'; '\x00e1' -> '\x00c1'; '\x00e2' -> '\x00c2'; '\x00e3' -> '\x00c3'
  '\x00e4' -> '\x00c4'; '\x00e5' -> '\x00c5'; '\x00e6' -> '\x00c6'; '\x00e7' -> '\x00c7'
  '\x00e8' -> '\x00c8'; '\x00e9' -> '\x00c9'; '\x00ea' -> '\x00ca'; '\x00eb' -> '\x00cb'
  '\x00ec' -> '\x00cc'; '\x00ed' -> '\x00cd'; '\x00ee' -> '\x00ce'; '\x00ef' -> '\x00cf'
  '\x00f0' -> '\x00d0'; '\x00f1' -> '\x00d1'; '\x00f2' -> '\x00d2'; '\x00f3' -> '\x00d3'
  '\x00f4' -> '\x00d4'; '\x00f5' -> '\x00d5'; '\x00f6' -> '\x00d6'
  '\x00f8' -> '\x00d8'; '\x00f9' -> '\x00d9'; '\x00fa' -> '\x00da'; '\x00fb' -> '\x00db'
  '\x00fc' -> '\x00dc'; '\x00fd' -> '\x00dd'; '\x00fe' -> '\x00de'
  '\x03b1' -> '\x0391'; '\x03b2' -> '\x0392'; '\x03b3' -> '\x0393'; '\x03b4' -> '\x0394'
  '\x03b5' -> '\x0395'; '\x03b6' -> '\x0396'; '\x03b7' -> '\x0397'; '\x03b8' -> '\x0398'
  '\x03b9' -> '\x0399'; '\x03ba' -> '\x039a'; '\x03bb' -> '\x039b'; '\x03bc' -> '\x039c'
  '\x03bd' -> '\x039d'; '\x03be' -> '\x039e'; '\x03bf' -> '\x039f'
  c -> c

{-# NOINLINE isMapped #-}
isMapped :: Char -> Bool
isMapped = \case
  'a' -> True; 'b' -> True; 'c' -> True; 'd' -> True; 'e' -> True
  'f' -> True; 'g' -> True; 'h' -> True; 'i' -> True; 'j' -> True
  'k' -> True; 'l' -> True; 'm' -> True; 'n' -> True; 'o' -> True
  'p' -> True; 'q' -> True; 'r' -> True; 's' -> True; 't' -> True
  'u' -> True; 'v' -> True; 'w' -> True; 'x' -> True; 'y' -> True; 'z' -> True
  'A' -> True; 'B' -> True; 'C' -> True; 'D' -> True; 'E' -> True
  'F' -> True; 'G' -> True; 'H' -> True; 'I' -> True; 'J' -> True
  'K' -> True; 'L' -> True; 'M' -> True; 'N' -> True; 'O' -> True
  'P' -> True; 'Q' -> True; 'R' -> True; 'S' -> True; 'T' -> True
  'U' -> True; 'V' -> True; 'W' -> True; 'X' -> True; 'Y' -> True; 'Z' -> True
  '0' -> True; '1' -> True; '2' -> True; '3' -> True; '4' -> True
  '5' -> True; '6' -> True; '7' -> True; '8' -> True; '9' -> True
  '!' -> True; '?' -> True; '.' -> True; ',' -> True; ':' -> True
  _ -> False
