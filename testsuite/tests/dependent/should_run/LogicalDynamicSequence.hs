{-# LANGUAGE LogicalTypes, TypeApplications #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (unless)
import Data.Bits (testBit)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import qualified Data.Sequence as Seq
import qualified Data.Sequence.Internal as Internal
import GHC.TerminationMode (L)
import LogicalDynamicSequenceValidator (validateSequence)
import LogicalNewtypeFieldProvider (SequenceBox(..))
import System.Environment (getArgs)

main :: IO ()
main = do
  [countArg, saltArg] <- getArgs
  let count = read countArg
      salt = read saltArg :: Int
      rows = [ [ testBit (i + salt) bit | bit <- [0 .. 10] ] | i <- [0 .. count - 1] ]
      original = Seq.fromList rows
      agrees input = validateSequence input (\checked -> case checked of
        SequenceBox rebuilt -> Seq.length rebuilt == Seq.length input && toList rebuilt == toList input)
      index = count `div` 2
      payload = take 3 (rows !! index) ++ error "deep list tail"
      bottom = Seq.update index payload original
      shouldNotEnter :: SequenceBox %L -> Bool
      shouldNotEnter _unused = error "callback entered"
  check "input tree depth" (case original of Internal.Seq tree -> depth tree >= 3)
  check "element order and length" (agrees original)
  check "empty sequence" (agrees Seq.empty)
  check "shallow length" (Seq.length bottom == count)
  check "unused validation" (const True (validateSequence (error "unused input") shouldNotEnter))
  outcome <- try @ErrorCall (evaluate (validateSequence bottom shouldNotEnter))
  check "validation before callback" (case outcome of
    Left exc -> "deep list tail" `isInfixOf` displayException exc
    Right _ -> False)
  putStrLn "checked sequence preserves length, order and input demand"

check :: String -> Bool -> IO ()
check description ok = unless ok (error description)

depth :: Internal.FingerTree a -> Int
depth tree = case tree of
  Internal.Deep _ _ middle _ -> 1 + depth middle
  _ -> 0
