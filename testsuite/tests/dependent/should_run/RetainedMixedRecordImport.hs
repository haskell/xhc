{-# LANGUAGE DependentTypes #-}
module Main where

import Control.Exception (RecSelError, evaluate, try)
import Data.Type.Equality ((:~:)(Refl))
import RetainedMixedRecordTypes

retainedLen :: len ('With Z VNil) :~: Z
retainedLen = Refl

plainLen :: len ('Without (S Z)) :~: S Z
plainLen = Refl

firstLen :: lenFirst ('WithoutFirst Z) :~: Z
firstLen = Refl

lastLen :: lenFirst ('WithLast (S Z) (VCons (9 :: Int) VNil)) :~: S Z
lastLen = Refl

main :: IO ()
main = case (retainedLen, plainLen, firstLen, lastLen) of
  (Refl, Refl, Refl, Refl) -> do
    print ( len (Without (S Z)), lenFirst (WithoutFirst Z)
          , sumVec (getPayload (With (S Z) (VCons 3 VNil)))
          , sumVec (getPayloadFirst (WithLast (S Z) (VCons 7 VNil))) )
    result <- try @RecSelError (evaluate (sumVec (getPayload (Without Z))))
    case result of
      Left _ -> print True
      Right _ -> print False
