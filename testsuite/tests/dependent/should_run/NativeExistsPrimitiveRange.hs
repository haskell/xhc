{-# LANGUAGE DependentTypes, MagicHash #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import GHC.Exists (data Pack)
import GHC.Exts (Int(I#), isTrue#, (<#))

{-# NOINLINE nonzero #-}
nonzero :: (exists a. (a, Int)) -> Bool
nonzero pkg =
    case (case pkg of Pack @_ (_, I# n) -> n) of
        0# -> False
        _  -> True

{-# NOINLINE below17 #-}
below17 :: (exists a. (a, Int)) -> Bool
below17 pkg = isTrue# ((case pkg of Pack @_ (_, I# n) -> n) <# 17#)

packInt :: Int -> exists a. (a, Int)
packInt n = Pack @Bool (error "unused field", n)

expectFieldError :: Bool -> IO Bool
expectFieldError value = do
    result <- try @ErrorCall (evaluate value)
    pure $ case result of
        Left err -> takeWhile (/= '\n') (displayException err) == "reached field"
        Right _  -> False

main :: IO ()
main = do
    let bad = packInt (error "reached field")
    print (nonzero (packInt 0), nonzero (packInt 9),
           below17 (packInt 9), below17 (packInt 17))
    caseDemand <- expectFieldError (nonzero bad)
    cmpDemand <- expectFieldError (below17 bad)
    print (caseDemand, cmpDemand)
