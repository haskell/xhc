module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isPrefixOf)
import qualified Observers as O (hd, tl)
import SplitClient (first, observeLocal, second)

main :: IO ()
main = do
  print (O.hd (first True), O.hd (first False),
         O.hd (O.tl (second False)), observeLocal True,
         first (error "first argument demanded") `seq` True,
         second (error "second argument demanded") `seq` True)
  tailResult <- try (evaluate (O.hd (O.tl (first True))))
  headResult <- try (evaluate (O.hd (second True)))
  print (demanded "first tail demanded" tailResult,
         demanded "second head demanded" headResult)

demanded :: String -> Either ErrorCall Bool -> Bool
demanded tag (Left err) = tag `isPrefixOf` displayException err
demanded _ (Right _) = False
