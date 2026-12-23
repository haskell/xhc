{-# LANGUAGE DependentTypes, DataKinds, TypeApplications #-}
module Main where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import NativeNewtypeRetainedRunProv

main :: IO ()
main = do
  let n1 = Succ Zero
      boom :: Nat
      boom = error "forced boom!"
      boomWrap :: Wrap
      boomWrap = error "forced wrap!"
  print (tagWrap (MkWrap Zero) Proxy)
  print (tagWrap (MkWrap (Succ Zero)) Proxy)
  print (tagWrap (MkWrap n1) Proxy)
  print (tagWrap (MkWrap (plus n1 n1)) Proxy)
  print (tagWrap2 (MkWrap2 (MkWrap (Succ Zero))) Proxy)
  print (tagSyn (MkWrap Zero) Proxy)
  print (tagId (MkId Zero) Proxy)
  print (tagId @Nat (MkId (Succ Zero)) Proxy)
  print (tagPoly (MkPoly (Succ Zero)) Proxy)
  print (invisWrap (Proxy @('MkWrap 'Zero)))
  print (invisWrap (Proxy @('MkWrap ('Succ 'Zero))))
  print (invisWrap (Proxy @('MkWrap n1)))
  -- Laziness: bottom inner var, bottom computed call, bottom wrap.
  print (tagWrap (MkWrap boom) Proxy)
  print (tagWrap (MkWrap (plus boom Zero)) Proxy)
  print (tagWrap boomWrap Proxy)
  -- Retained GADT field and non-refining lazy match.
  print (boxIsSucc mkBoxZero, boxIsSucc mkBoxSucc)
  print (boxToInt mkBoxZero, boxToInt mkBoxSucc)
  print (boxLazy (MkBox boomWrap Proxy))
  -- Dependent record and retained-result GADT.
  let r = MkDepRec (MkWrap (Succ Zero)) Proxy
  print (case r of MkDepRec _ _ -> (1 :: Int))
  print (case mkTagZero of MkTag _ -> (2 :: Int))
  -- Cast field inside nested newtype and valid opaque coerce let-binding.
  print (withCastField Refl n1)
  print (opaqueCoerceLet n1)
