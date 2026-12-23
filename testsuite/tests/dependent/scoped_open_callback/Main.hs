{-# LANGUAGE CPP, DataKinds, DependentTypes, GADTs, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import Provider

#if defined(WRONG)
proof :: forall (y :: Nat) (z :: Nat). Proxy y -> Proxy z -> app (konPair y z) Z :~: y
proof _ _ = Refl
#elif defined(WRONG_CLOSED)
proof :: app (kon Z) (S Z) :~: S Z
proof = Refl
#elif defined(WRONG_CLOSED_PAIR)
proof :: app (konPair Z (S Z)) Z :~: Z
proof = Refl
#elif defined(DEMAND)
proof :: forall (y :: Nat). Proxy y -> observe (kon y) Z :~: True
proof _ = Refl
#elif defined(DEMAND_CLOSED)
proof :: observe (kon Z) (S Z) :~: True
proof = Refl
#elif defined(DEMAND_CLOSED_STRICT)
proof :: observe (konStrict Z) (S Z) :~: True
proof = Refl
#elif defined(STRICT_CALLBACK)
proof :: forall (y :: Nat). Proxy y -> app (konStrict y) Z :~: Z
proof _ = Refl
#elif defined(SCOPE)
proof :: forall (y :: Nat). Proxy y -> (forall (z :: Nat). Proxy z -> app (kon z) Z :~: y)
proof _ _ = Refl
#elif defined(GIVEN)
proof :: forall (y :: Nat) (c :: Nat -> Constraint). c y => Proxy c -> Proxy y -> app (kon y) Z :~: y
proof _ _ = Refl
#elif defined(LEXICAL)
proof :: forall (y :: Type). Select y => Proxy y -> app (choose (Proxy @y)) Z :~: Z
proof _ = Refl
#elif defined(WITHHELD_CLOSED_ONE)
proof :: app (kon Z) (S Z) :~: Z
proof = Refl
#elif defined(WITHHELD_CLOSED_TWO)
proof :: app (konPair Z (S Z)) Z :~: S Z
proof = Refl
#elif defined(WITHHELD_CLOSED_STRICT)
proof :: app (konStrict Z) (S Z) :~: Z
proof = Refl
#else
#if !defined(WITHHELD_TWO)
one :: forall (y :: Nat). Proxy y -> app (kon y) Z :~: y
one _ = Refl

-- The callback captures y. Its argument x has a separate scope entry.
independent :: forall (y :: Nat) (x :: Nat). Proxy y -> Proxy x -> app (kon y) x :~: y
independent _ _ = Refl

closedOne :: app (kon Z) (S Z) :~: Z
closedOne = Refl

closedOpenArg :: forall (x :: Nat). Proxy x -> app (kon Z) x :~: Z
closedOpenArg _ = Refl
#endif

#if !defined(WITHHELD_ONE)
two :: forall (y :: Nat) (z :: Nat). Proxy y -> Proxy z -> app (konPair y z) Z :~: z
two _ _ = Refl

closedTwo :: app (konPair Z (S Z)) Z :~: S Z
closedTwo = Refl

closedTwoS :: app (konPair Z (S Z)) (S Z) :~: Z
closedTwoS = Refl

closedStrict :: app (konStrict Z) (S Z) :~: Z
closedStrict = Refl
#endif

#if defined(WITHHELD_ONE) || defined(WITHHELD_TWO)
main :: IO ()
main = pure ()
#else
lambda :: forall (y :: Nat). Proxy y -> app (\_ -> y) Z :~: y
lambda _ = Refl

lexicalTerm :: Select y => Proxy y -> Nat
lexicalTerm y = app (choose y) Z

main :: IO ()
main = case one (Proxy :: Proxy (S Z)) of
  Refl -> case closedOne of
    Refl -> do
      print (app (kon (S Z)) (error "unused input"))
      print (app (kon Z) (error "unused closed input"))
      result <- try (evaluate (observe (kon (error "callback demanded")) Z)) :: IO (Either ErrorCall Bool)
      case result of
        Left err | takeWhile (/= '\n') (displayException err) == "callback demanded" -> putStrLn "callback demanded"
        _ -> error "callback demand changed"
      strictResult <- try (evaluate (app (konStrict (error "strict arg demanded")) (S Z))) :: IO (Either ErrorCall Nat)
      case strictResult of
        Left err | takeWhile (/= '\n') (displayException err) == "strict arg demanded" -> putStrLn "strict arg demanded"
        _ -> error "strict callback demand changed"
#endif
#endif
