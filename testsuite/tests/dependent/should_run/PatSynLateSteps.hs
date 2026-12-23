{-# LANGUAGE ExplicitNamespaces, PatternSynonyms, RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables, TypeAbstractions, TypeApplications #-}
module Main where

import PatSynLateStepsLib

showContext :: T a -> (Int, String)
showContext (Context n a x) = (n, show (x :: a))

showContextAlias :: T a -> (Int, String)
showContextAlias (ContextAlias n a x) = (n, show (x :: a))

readLateEx :: Box -> Int
readLateEx (LateEx n a x) = n + length [x :: a]

showLateExCtx :: ShowBox -> (Int, String)
showLateExCtx (LateExCtx n a x) = (n, show (x :: a))

flipLateEq :: EqAfterBox a -> (Int, Bool)
flipLateEq (LateEq n a True)  = (n, False)
flipLateEq (LateEq n a False) = (n, True)

usePureLateCtx :: EqBox a -> (Bool, Int)
usePureLateCtx (PureLateCtx x n) = (not x, n)

showLateMix :: PairT a -> (Int, Bool, String)
showLateMix (LateMix n a b (x, y)) = (n, (x :: a) == x, show (y :: b))

showLateMulti :: Pair a -> (Int, Bool, String)
showLateMulti (LateMulti n a x b y) = (n, (x :: a) == x, show (y :: b))

showLeadVisLateCtx :: T a -> (Int, String)
showLeadVisLateCtx (LeadVisLateCtx a n x) = (n, show (x :: a))

showLateInvisEx :: InvisShowBox -> (Int, String)
showLateInvisEx (LateInvisEx n x) = (n, show x)

readQualRes :: (Show a => a -> a) -> Int
readQualRes (QualRes n) = n

main :: IO ()
main = do
  print (showContext (Context 1 Bool True))
  print (showContextAlias (ContextAlias 2 Char 'k'))
  print (readLateEx (LateEx 3 Bool False))
  print (showLateExCtx (LateExCtx 4 Int (42 :: Int)))
  print (flipLateEq (LateEq 5 Bool True))
  print (usePureLateCtx (PureLateCtx True 10))
  print (showLateMix (LateMix 11 Char Bool ('m', True)))
  print (showLateMulti (LateMulti 6 Char 'm' Bool False))
  print (showLeadVisLateCtx (LeadVisLateCtx Int 7 (99 :: Int)))
  print (showLateInvisEx (LateInvisEx 8 'q'))
  print (readQualRes id)
