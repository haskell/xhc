{-# LANGUAGE DependentTypes, TypeOperators #-}
module Main (main) where

import Control.Exception (Exception, evaluate, throw, try)
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import Data.Typeable (Typeable)

data LocalException = LocalException deriving Show
instance Exception LocalException

data ParseFailure (a :: Type) = ParseFailure deriving Show
instance Typeable a => Exception (ParseFailure a)

class Mark a where
  mark :: a -> Bool

instance Mark Bool where
  mark True = False
  mark False = True

data Choice = First | Second deriving Eq

markProof :: mark True :~: False
markProof = Refl

eqProof :: (First == Second) :~: False
eqProof = Refl

main :: IO ()
main = case (markProof, eqProof) of
  (Refl, Refl) -> do
    print (mark True, First == Second)
    local <- try (evaluate (throw LocalException :: Bool))
    parse <- try (evaluate (throw (ParseFailure :: ParseFailure Bool) :: Bool))
      :: IO (Either (ParseFailure Bool) Bool)
    case (local, parse) of
      (Left LocalException, Left ParseFailure) -> putStrLn "caught"
      _ -> fail "expected both exceptions"
