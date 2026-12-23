{-# LANGUAGE DataKinds #-}

module RefinedSurfaceClient where

import Data.Proxy (Proxy(..))
import RefinedSurfaceProvider

second :: Prefix ('Succ ('Succ 'Zero)) Bool -> Bool
second s = peek (rest s)

chosen :: Bool
chosen = second (makePrefix True)

inResult :: Prefix ('Succ 'Zero) Bool -> (Proxy Int, Proxy Char)
inResult prefix = (polymorphic prefix Proxy, polymorphic prefix Proxy)

sameWitness :: Proxy 'Zero
sameWitness = witness (linked ())
