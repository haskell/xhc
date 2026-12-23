{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}
module Main where

import Data.Maybe (isJust, isNothing)
import Type.Reflection

-- Verify that Typeable kind representations for Char-indexed GADTs encode
-- KindRepTypeLitS TypeLitChar as an Addr# (matching typeCharTypeRep) and pass
-- Core Lint and STG Lint at both -O0 and -O2.
data IsChar (c :: Char) where
  MkIsA      :: IsChar 'a'
  MkIsLambda :: IsChar '\955'
  MkIsNul    :: IsChar '\0'

main :: IO ()
main = do
  let rA      = typeRep @'MkIsA
      rLambda = typeRep @'MkIsLambda
      rNul    = typeRep @'MkIsNul
  print ( isJust    (eqTypeRep (typeRepKind rA)      (typeRep @(IsChar 'a')))
        , isJust    (eqTypeRep (typeRepKind rLambda) (typeRep @(IsChar '\955')))
        , isJust    (eqTypeRep (typeRepKind rNul)    (typeRep @(IsChar '\0')))
        , isNothing (eqTypeRep (typeRepKind rA)      (typeRep @(IsChar 'b')))
        )
