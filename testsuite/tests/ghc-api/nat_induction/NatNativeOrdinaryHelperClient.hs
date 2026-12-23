{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isInfixOf)
import Sample.OrdinaryHelper (helper, transport)
import Sample.Rows (Length(..), Row(..))

main :: IO ()
main = do
  let value = case transport @('Next 'Start) @Int (Cell 9 End) of
        Cell n End -> n
      cold = const True (helper (error "unused ordinary helper"))
  failure <- try @ErrorCall (evaluate (helper True))
  let demanded = case failure of
        Left err -> "forced ordinary helper" `isInfixOf` displayException err
        Right _ -> False
  print (value, helper False, cold, demanded)
