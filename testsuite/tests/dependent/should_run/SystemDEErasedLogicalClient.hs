{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications, TypeFamilies #-}
module Main (main) where

import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import qualified SystemDEErasedLogicalProvider as Paint

red :: Proxy 'Paint.Red
red = Paint.checked @'Paint.Red

present :: forall (b %L :: Bool). Proxy ('Just b)
present = Paint.checkedMaybe @('Just b)

nested :: forall (b %L :: Bool). Proxy ('Right ('Just b) :: Either Bool (Maybe Bool))
nested = Paint.checkedEither @('Right ('Just b))

#ifdef PROGRAMMATIC_PARAMETER
wrongMaybe :: forall (b :: Bool). Proxy ('Just b)
wrongMaybe = Paint.checkedMaybe @('Just b)
#endif
#ifdef FAMILY_PARAMETER
type family Flag :: Bool
wrongMaybe :: Proxy ('Just Flag)
wrongMaybe = Paint.checkedMaybe @('Just Flag)
#endif

forward :: forall (c %L :: Paint.Colour). Proxy c
forward = Paint.checked @c

green :: Proxy 'Paint.Green
green = forward @'Paint.Green

one :: Proxy ('Paint.Succ 'Paint.Zero)
one = Paint.successor @'Paint.Zero

two :: Proxy ('Paint.Succ ('Paint.Succ 'Paint.Zero))
two = Paint.checkedNat @('Paint.Succ ('Paint.Succ 'Paint.Zero))

forwardNat :: forall (n %L :: Paint.Nat). Proxy ('Paint.Succ n)
forwardNat = Paint.checkedNat @('Paint.Succ n)

forwarded :: Proxy ('Paint.Succ 'Paint.Zero)
forwarded = forwardNat @'Paint.Zero

afterConstructor :: (Proxy ('Paint.Succ 'Paint.Zero), Bool)
afterConstructor = Paint.checkedAfter True @('Paint.Succ 'Paint.Zero)

afterLexical :: forall (n %L :: Paint.Nat). Bool -> (Proxy ('Paint.Succ n), Bool)
afterLexical value = Paint.checkedAfter value @('Paint.Succ n)

afterTwoConstructed :: (Proxy ('Paint.Succ 'Paint.Zero), (Bool, Char))
afterTwoConstructed = (Paint.checkedAfterTwo True 'x') @('Paint.Succ 'Paint.Zero)

afterTwoLexical :: forall (n %L :: Paint.Nat). Bool -> Char -> (Proxy ('Paint.Succ n), (Bool, Char))
afterTwoLexical value tag = (Paint.checkedAfterTwo value) tag @('Paint.Succ n)

#ifdef PROGRAMMATIC
wrong :: forall (c :: Paint.Colour). Proxy c
wrong = Paint.checked @c
#endif
#ifdef NO_ARGUMENT
wrong :: Proxy 'Paint.Red
wrong = Paint.checked
#endif
#ifdef WILDCARD
wrong :: Proxy 'Paint.Red
wrong = Paint.checked @_
#endif

#ifdef PROGRAMMATIC_TAIL
wrongNat :: forall (n :: Paint.Nat). Proxy ('Paint.Succ n)
wrongNat = Paint.checkedNat @('Paint.Succ n)
#endif
#ifdef NO_NAT_ARGUMENT
wrongNat :: Proxy ('Paint.Succ 'Paint.Zero)
wrongNat = Paint.checkedNat
#endif
#ifdef WILDCARD_TAIL
wrongNat :: Proxy ('Paint.Succ 'Paint.Zero)
wrongNat = Paint.checkedNat @('Paint.Succ _)
#endif
#ifdef FAMILY_TAIL
type family End :: Paint.Nat where
  End = 'Paint.Zero

wrongNat :: Proxy ('Paint.Succ 'Paint.Zero)
wrongNat = Paint.checkedNat @('Paint.Succ End)
#endif
#ifdef WRONG_TAIL_KIND
wrongNat :: Proxy ('Paint.Succ 'Paint.Zero)
wrongNat = Paint.checkedNat @('Paint.Succ 'Paint.Red)
#endif

#ifdef PROGRAMMATIC_AFTER
wrongAfter :: forall (n :: Paint.Nat). Bool -> (Proxy ('Paint.Succ n), Bool)
wrongAfter value = Paint.checkedAfter value @('Paint.Succ n)
#endif
#ifdef WILDCARD_AFTER
wrongAfter :: (Proxy 'Paint.Zero, Bool)
wrongAfter = Paint.checkedAfter True @_
#endif
#ifdef OMITTED_AFTER
wrongAfter :: (Proxy 'Paint.Zero, Bool)
wrongAfter = Paint.checkedAfter True
#endif
#ifdef PARTIAL_AFTER
observeZero :: (Proxy 'Paint.Zero, Bool) -> Bool
observeZero = snd

wrongAfter :: Bool
wrongAfter = observeZero (Paint.checkedAfter False)
#endif
#ifdef WRONG_AFTER_KIND
wrongAfter :: (Proxy 'Paint.Zero, Bool)
wrongAfter = Paint.checkedAfter True @'False
#endif

#ifdef PROGRAMMATIC_AFTER_TWO
wrongTwo :: forall (n :: Paint.Nat). Bool -> Char -> (Proxy ('Paint.Succ n), (Bool, Char))
wrongTwo value tag = Paint.checkedAfterTwo value tag @('Paint.Succ n)
#endif
#ifdef WILDCARD_AFTER_TWO
wrongTwo :: (Proxy 'Paint.Zero, (Bool, Char))
wrongTwo = Paint.checkedAfterTwo True 'x' @_
#endif
#ifdef OMITTED_AFTER_TWO
wrongTwo :: (Proxy 'Paint.Zero, (Bool, Char))
wrongTwo = Paint.checkedAfterTwo True 'x'
#endif
#ifdef PARTIAL_AFTER_TWO
observeZeroTwo :: (Proxy 'Paint.Zero, (Bool, Char)) -> (Bool, Char)
observeZeroTwo = snd

wrongTwo :: (Bool, Char)
wrongTwo = observeZeroTwo (Paint.checkedAfterTwo False 'y')
#endif

main :: IO ()
main = case (red, green, one, two, forwarded) of
  (Proxy, Proxy, Proxy, Proxy, Proxy) ->
    case fst (Paint.checkedAfter (error "unused input") @'Paint.Zero) of
      Proxy -> do
        putStrLn "imported red,green and Nat"
        print (Paint.checkedMaybe @'Nothing, present @'False, nested @'True)
        print (snd afterConstructor, snd (afterLexical @'Paint.Zero False))
        case fst (Paint.checkedAfterTwo (error "unused value") (error "unused tag") @'Paint.Zero) of
          Proxy -> print (snd afterTwoConstructed, snd (afterTwoLexical @'Paint.Zero False 'y'))
