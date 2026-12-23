module Main (main) where

import EvalPluginCase (count, flag)
import qualified EvalPluginEmpty as Ordinary
import qualified EvalPluginNative as Native

main :: IO ()
main = print (flag, count, Native.value, Ordinary.value)
