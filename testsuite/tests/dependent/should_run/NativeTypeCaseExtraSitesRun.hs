{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}
module Main where

import Data.Kind (Type)

data SBool (b :: Bool) where
  STrue  :: SBool True
  SFalse :: SBool False

-- 1. Type case in a class method signature (ground and capturing a class parameter).
class Pick (b :: Bool) (a :: Type) where
  pick :: case b of { True -> a; False -> Int }
  pickWith :: SBool b -> a -> case b of { True -> a; False -> Int }

instance Pick True String where
  pick = "ok"
  pickWith STrue s = s

instance Pick False String where
  pick = 7
  pickWith SFalse _ = 8

-- 2. Type case in an expression annotation.
exprAnnInt :: Int
exprAnnInt = (42 :: case True of { True -> Int; False -> String })

exprAnnRefined :: forall (b :: Bool). SBool b -> (case b of { True -> Int; False -> Bool }) -> Int
exprAnnRefined STrue  x = (x :: case b of { True -> Int; False -> Bool }) + 1
exprAnnRefined SFalse x = if (x :: case b of { True -> Int; False -> Bool }) then 1 else 0

-- 3. Type case in a lambda pattern signature.
lamPatGround :: Int
lamPatGround = (\(x :: case True of { True -> Int; False -> String }) -> x + 1) 41

lamPatRefined :: forall (b :: Bool). SBool b -> (case b of { True -> Int; False -> Bool }) -> Int
lamPatRefined STrue  = \(x :: case b of { True -> Int; False -> Bool }) -> x + 2
lamPatRefined SFalse = \(x :: case b of { True -> Int; False -> Bool }) -> if x then 3 else 4

main :: IO ()
main = do
  putStrLn (pick @True @String)
  print (pick @False @String)
  putStrLn (pickWith STrue "with")
  print (pickWith SFalse "ignored")
  print exprAnnInt
  print (exprAnnRefined STrue 10)
  print (exprAnnRefined SFalse True)
  print lamPatGround
  print (lamPatRefined STrue 97)
  print (lamPatRefined SFalse False)
