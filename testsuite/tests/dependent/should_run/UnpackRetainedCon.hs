{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:)(Refl))
import UnpackRetainedConDefs

{-# NOINLINE readCount #-}
readCount :: OptionalCount -> (Int, Int)
readCount (WithCount n payload) = (natToInt n, payloadCount payload)
readCount (NoCount n) = (natToInt n, 0)

{-# NOINLINE readBoxedCount #-}
readBoxedCount :: BoxedCount -> (Int, Int)
readBoxedCount (BoxedCount n payload) = (natToInt n, payloadCount payload)

{-# NOINLINE observe #-}
observe :: IndexedPayload -> Int
observe (PackedPayload b (Payload field n)) = fieldValue b field + n

{-# NOINLINE readProof #-}
readProof :: ProofField a b -> b
readProof (ProofField _ Refl Proxy x) = x

throws :: IO a -> IO Bool
throws action = do
  result <- try (action >> pure ()) :: IO (Either ErrorCall ())
  pure $ case result of
    Left _   -> True
    Right () -> False

main :: IO ()
main = do
  let n2 = S (S Z)
      p  = MkPrefixUnpack 10 n2 Proxy
      s  = MkSuffixUnpack n2 () 20 (3, 4) Proxy
      a  = MkAutoStrictUnpack n2 30 Proxy
      nt = MkNewtypeUnpack n2 (Tag 40) Proxy
      ix :: IndexedUnpack n2
      ix = MkIndexedUnpack n2 () 50 (5, 6)
      tl = MkTeleUnpack n2 () 60 Proxy
      ec = MkExCtxUnpack n2 70 True
  print (evalPrefix p)
  print (evalSuffix s)
  print (evalAuto a)
  print (evalNewtype nt)
  print (evalIndexed ix)
  print (evalTele tl)
  putStrLn (evalExCtx ec)
  -- Pattern-match imported unpacked retained constructors directly in the client.
  case (p, s, ix, tl) of
    ( MkPrefixUnpack x1 n1 Proxy
      , MkSuffixUnpack _ () x2 (u, v) Proxy
      , MkIndexedUnpack _ () x3 (w, z)
      , MkTeleUnpack _ () x4 Proxy ) ->
        print (natToInt n1 + x1 + x2 + u + v + x3 + w + z + x4)
  print ( readCount (WithCount n2 (CountedPayload 80))
        , readBoxedCount (BoxedCount n2 (CountedPayload 80))
        , readCount (NoCount n2) )
  unpackedDemand <- throws (evaluate (WithCount n2 (error "unpacked payload")))
  boxedDemand <- throws (evaluate (BoxedCount n2 (error "boxed payload")))
  print (unpackedDemand, boxedDemand)
  print ( observe (PackedPayload True (Payload (WhenTrue 7) 2))
        , observe (PackedPayload False (Payload (WhenFalse 7) 2)) )
  print (readProof (withProof True))
