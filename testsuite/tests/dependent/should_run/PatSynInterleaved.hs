{-# LANGUAGE ExplicitNamespaces, PatternSynonyms, RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables, TypeAbstractions, TypeApplications #-}
module Main where

import PatSynInterleavedLib

readR :: T a b -> (Int, a, b)
readR (R n a x b y) = (n, x :: a, y :: b)

readS :: U Bool Char -> (Int, Bool, Char)
readS (S n @Bool Char x y) = (n, x, y)

higherRank :: (forall a -> a -> a) -> (forall a -> a -> a)
higherRank (HRFun f) = f

main :: IO ()
main = do
  print (readR (R 4 (type Bool) True (type Char) 'r'))
  print (readS (S 7 @Bool Char False 's'))
  print (higherRank (HRFun (\_ x -> x)) Bool True)
