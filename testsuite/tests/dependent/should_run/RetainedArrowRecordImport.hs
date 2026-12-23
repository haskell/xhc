{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import RetainedArrowRecordTypes

main :: IO ()
main = case lenPromotedEq of
  Refl -> do
    let lazy :: M Maybe
        lazy = MkM (S Z) (Just (VCons 5 VNil))
        strict :: SMap Maybe
        strict = MkSMap (S Z) (Just (VCons 7 VNil))
        sized :: Sized Z
        sized = MkSized (S Z) (VCons 3 VNil)
    print ( len lazy, fmap sumVec (use lazy)
          , lenS strict, fmap sumVec (useS strict)
          , sumVec (useN Z sized) )
