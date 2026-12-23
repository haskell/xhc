{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)

data Colour = Red | Green

checked :: forall (c %L :: Colour). Proxy c
checked = Proxy

forward :: forall (c %L :: Colour). Proxy c
forward = checked @c

red :: Proxy 'Red
red = checked @'Red

green :: Proxy 'Green
green = forward @'Green

#ifdef PROGRAMMATIC
wrong :: forall (c :: Colour). Proxy c
wrong = checked @c
#endif
#ifdef NO_ARGUMENT
wrong :: Proxy 'Red
wrong = checked
#endif
#ifdef WILDCARD
wrong :: Proxy 'Red
wrong = checked @_
#endif
#ifdef WRONG_KIND
wrong :: Proxy 'Red
wrong = checked @'True
#endif
#ifdef BAD_DOMAIN
wrong :: forall (c %L :: Bool -> Bool). Proxy c
wrong = Proxy
#endif
#ifdef BAD_FORMATION
wrong :: (forall a. a -> a) -> (forall (c %L :: Colour). Proxy c)
wrong _ = Proxy
#endif
#ifdef OPEN_DOMAIN
wrong :: forall a (tag %L :: Maybe a). Proxy tag
wrong = Proxy
#endif
#ifdef AMBIGUOUS
wrong :: forall a (c %L :: Colour). Num a => Proxy c
wrong = Proxy
#endif

main :: IO ()
main = case (red, green) of
  (Proxy, Proxy) -> putStrLn "red,green"
