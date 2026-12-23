module Main where

import BoolIndexed (example, observeTF)
import BoolTransport (transport)

main :: IO ()
main = print (observeTF (transport True False example))
