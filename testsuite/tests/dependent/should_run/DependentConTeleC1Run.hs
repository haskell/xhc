{-# LANGUAGE DependentTypes #-}
-- Runtime and cross-module interface round-trip test for constructor
-- telescopes: prefix contexts and existentials combined with post-field
-- telescopes, post-field class constraints, and constructed indices.
module Main where

import DependentConTeleC1Lib

showVec :: Show a => Vec n a -> String
showVec VNil = "[]"
showVec (VCons x xs) = show x ++ ":" ++ showVec xs

runPrefCtx :: PrefCtx a m -> (Int, String)
runPrefCtx (MkPrefCtx n x (VCons y ys)) =
  (toInt n, show x ++ "|" ++ show y ++ ":" ++ showVec ys)

runPrefEx :: PrefEx (S Z) -> (Int, String)
runPrefEx (MkPrefEx n (VCons y VNil)) = (toInt n, show y)

runPrefBoth :: PrefBoth (S n) -> (Int, String)
runPrefBoth (MkPrefBoth n x) = (toInt n, show x)

runPostClass :: PostClass a -> (Int, String)
runPostClass (MkPostClass n x) = (toInt n, show x)

runPostDepClass :: PostDepClass -> (Int, String)
runPostDepClass (MkPostDepClass n @(t :: Tag n) MkQ) =
  (toInt n, tagLabel (Proxy :: Proxy t))

runPostMixed :: PostMixed m -> (Int, String)
runPostMixed (MkPostMixed n x (VCons y ys)) =
  (toInt n, show x ++ "|" ++ show y ++ ":" ++ showVec ys)

runIx :: Ix -> Int
runIx (MkIx n @_ MkQ) = toInt n

runIxReq :: IxReq -> Int
runIxReq (MkIxReq n _ MkQ) = toInt n

runIxEq :: IxEq (S n) -> Int
runIxEq (MkIxEq n @_ MkQ) = toInt n

main :: IO ()
main = do
  print (runPrefCtx (MkPrefCtx Z (42 :: Int) (VCons 42 VNil)))
  print (runPrefEx (MkPrefEx (S Z) (VCons 7 VNil)))
  print (runPrefBoth (MkPrefBoth (S Z) True))
  print (runPostClass (MkPostClass (S (S Z)) "ok"))
  print (runPostDepClass (MkPostDepClass Z @MkTag MkQ))
  print (runPostDepClass (MkPostDepClass (S Z) @MkTag MkQ))
  print (runPostMixed (MkPostMixed Z "hi" (VCons 9 VNil)))
  print (runIx (MkIx (S Z) @MkTag MkQ))
  print (runIxReq (MkIxReq (S (S Z)) MkTag MkQ))
  print (runIxEq (MkIxEq (S Z) @MkTag MkQ))
