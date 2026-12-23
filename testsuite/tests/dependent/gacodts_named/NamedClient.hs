module Main (main) where

import NamedProvider

main :: IO ()
main = print
  ( case repeatS False of Cons x xs -> (x, hd xs)
  , hd (tl (Cons False (repeatS True)))
  , case (Cons (error "head") (error "tail") :: Stream Int) of Cons _ _ -> True
  , walkOrdinary (Step End)
  )
