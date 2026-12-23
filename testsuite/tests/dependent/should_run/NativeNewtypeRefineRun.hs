{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}

-- Cross-module strict pattern refinement on lifted newtype domains: inner
-- algebraic constructors, explicit bangs, nested newtypes, cases, retained
-- fields, inlining cast cancellation, and laziness/strictness demand checks.
module Main where

import Control.Exception (SomeException, evaluate, try)
import Data.Proxy (Proxy (..))
import NativeNewtypeRefineRunProv

expectBoom :: String -> Int -> IO ()
expectBoom label val = do
  r <- try (evaluate val) :: IO (Either SomeException Int)
  case r of
    Left _  -> putStrLn (label ++ ": strict")
    Right v -> error (label ++ ": expected exception, got " ++ show v)

main :: IO ()
main = do
  let n0 = Zero
      n1 = Succ Zero
      n2 = Succ n1
      w0 = MkWrap n0
      w1 = MkWrap n1
      w2 = MkWrap n2
      ww1 = MkW2 (MkW1 n1)
      wi = MkWI 7
      xi = 7 :: Int
      rw = MkRecWrap n2
      bot = undefined :: Wrap

  print (innerMatch (MkWrap Zero) Proxy)
  print (innerMatch (MkWrap (Succ Zero)) Proxy)
  print (innerMatch (MkWrap (plus n1 n1)) Proxy)
  print (innerMatch w2 Proxy)

  print (nestedNewtypeMatch (MkW2 (MkW1 Zero)) Proxy)
  print (nestedNewtypeMatch (MkW2 (MkW1 (Succ Zero))) Proxy)
  print (nestedNewtypeMatch (MkW2 (MkW1 (plus n1 n1))) Proxy)
  print (nestedNewtypeMatch ww1 Proxy)

  print (deepMatch (MkWrap Zero) Proxy)
  print (deepMatch (MkWrap (Succ Zero)) Proxy)
  print (deepMatch (MkWrap (Succ (Succ Zero))) Proxy)

  print (bangOuter (MkWrap (Succ Zero)) Proxy)
  print (bangOuter (MkWrap (plus n1 n1)) Proxy)
  print (bangOuter w2 Proxy)
  print (bangInner (MkWrap (Succ Zero)) Proxy)
  print (bangInner (MkWrap (plus n1 n1)) Proxy)
  print (bangNested (MkW2 (MkW1 (Succ Zero))) Proxy)
  print (bangNested (MkW2 (MkW1 (plus n1 n1))) Proxy)
  print (bangMid (MkW2 (MkW1 n2)) Proxy)
  print (bangOpaque (MkWI 7) Proxy)
  print (bangOpaque (MkWI xi) Proxy)
  print (bangOpaque wi Proxy)
  print (bangRec (MkRecWrap n2) Proxy)
  print (bangRec rw Proxy)

  print (mixedMatch w0 Proxy)
  print (mixedMatch w2 Proxy)
  print (guardedBang w0 Proxy)
  print (guardedBang w1 Proxy)

  print (laterCol True w0 Proxy)
  print (laterCol True w1 Proxy)
  print (laterCol False w2 Proxy)

  print (twoCol w0 w0 Proxy)
  print (twoCol w0 w2 Proxy)
  print (twoCol w1 w2 Proxy)

  print (caseInner w0 Proxy)
  print (caseInner w2 Proxy)
  print (caseBang w2 Proxy)
  print (caseCall n0 Proxy)
  print (caseCall n2 Proxy)

  print (boxInner (MkBox w0 Proxy))
  print (boxInner (MkBox w2 Proxy))
  print (boxBang (MkBox w2 Proxy))

  print (lazyIgnore bot Proxy)
  print (caseLazy bot Proxy)
  let boom = error "boom" :: Nat
  print (lazyIgnore (MkWrap (plus boom Zero)) Proxy)
  print (caseLazy (MkWrap (plus boom Zero)) Proxy)
  expectBoom "bangIgnore" (bangIgnore bot Proxy)
  expectBoom "bangInnerIgnore" (bangInnerIgnore bot Proxy)
  expectBoom "bangOuter" (bangOuter bot Proxy)
  expectBoom "bangInner" (bangInner bot Proxy)
  expectBoom "caseBang" (caseBang bot Proxy)
  expectBoom "innerMatch" (innerMatch bot Proxy)
