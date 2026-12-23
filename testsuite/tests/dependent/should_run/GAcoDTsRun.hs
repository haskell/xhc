{-# LANGUAGE DataKinds #-}

module Main where

import Control.Exception (ErrorCall, evaluate, try)
import GAcoDTsProvider

main :: IO ()
main = do
  print (hd (tl (repeatS (42 :: Int))))
  print (hd (partialS (error "unused argument")))
  print (partialS (error "unused argument") `seq` True)
  print (label (trace False :: Trace n), label (next (trace False)))
  receiver <- try (evaluate (hd (error "receiver"))) :: IO (Either ErrorCall Bool)
  tailField <- try (evaluate (tl (partialS ()))) :: IO (Either ErrorCall (Stream Bool))
  print (failed receiver, failed tailField)
  where
    failed (Left _) = True
    failed (Right _) = False
