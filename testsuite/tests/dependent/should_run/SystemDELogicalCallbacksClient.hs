{-# LANGUAGE CPP, DataKinds, PolyKinds, RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables, TypeAbstractions, TypeApplications #-}
#if defined(INLINE_EXTENSION_OFF)
{-# LANGUAGE NoDependentTypes #-}
#else
{-# LANGUAGE DependentTypes, LogicalTypes #-}
#endif
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L, P)
import SystemDELogicalCallbacksProvider

#if defined(INLINE_EXTENSION_OFF)
main :: IO ()
main = case (atProgrammatic (\ @m -> Proxy @m), atZero (\ @m -> Proxy @m)) of
  (Proxy, Proxy) -> pure ()
#else
ordinaryCallback :: forall (n %P :: Nat). Proxy n
ordinaryCallback = Proxy

shadow :: forall (n :: Bool). Proxy n -> Proxy 'Z
shadow _ = atZero (\ @n -> callback @n)

main :: IO ()
main = do
  case ( atZero callback, atLexical @'Z callback
       , atSuccessor @('S 'Z) True callback, atProgrammatic ordinaryCallback
       , atZero (\ @m -> callback @m), shadow (Proxy @'True) ) of
    (Proxy, Proxy, Proxy, Proxy, Proxy, Proxy) ->
      print (ignoreCallback partial && ignoreCallback (\ @m -> error "unused inline callback"))
  demanded <- try (evaluate (atZero partial)) :: IO (Either ErrorCall (Proxy 'Z))
  case demanded of
    Left err | takeWhile (/= '\n') (displayException err) == "callback demanded" ->
      putStrLn "callback demanded"
    _ -> error "expected callback exception"

#if defined(PROGRAMMATIC_OPERAND)
bad :: forall (n %P :: Nat). (forall (m %L :: Nat). Proxy m) -> Proxy n
bad call = call @n
#elif defined(WILDCARD_OPERAND)
bad :: (forall (n %L :: Nat). Proxy n) -> Proxy 'Z
bad call = call @_
#elif defined(IMPLICIT_OPERAND)
bad :: (forall (n %L :: Nat). Proxy n) -> Proxy 'Z
bad call = call
#elif defined(PROGRAMMATIC_CALLBACK)
bad :: Proxy 'Z
bad = atZero ordinaryCallback
#elif defined(POLYMORPHIC_CALLBACK)
ordinary :: forall k (n :: k). Proxy n
ordinary = Proxy
bad :: Proxy 'Z
bad = atZero ordinary
#elif defined(DEEP_CALLBACK_TO_P)
bad :: (forall (n %P :: Nat). Proxy n) -> Proxy 'Z
bad = atZero
#elif defined(DEEP_CALLBACK_TO_L)
ordinary :: (forall (n %P :: Nat). Proxy n) -> Proxy 'Z
ordinary call = call @'Z
bad :: (forall (n %L :: Nat). Proxy n) -> Proxy 'Z
bad = ordinary
#elif defined(INLINE_WILDCARD)
bad :: Proxy 'Z
bad = atZero (\ @_ -> Proxy)
#elif defined(INLINE_PROGRAMMATIC)
bad :: forall (n %P :: Nat). Proxy n -> Proxy 'Z
bad _ = atZero (\ @m -> callback @n)
#elif defined(INLINE_WRONG_RESULT)
bad :: Proxy 'Z
bad = atZero (\ @m -> Proxy @'Z)
#endif
#endif
