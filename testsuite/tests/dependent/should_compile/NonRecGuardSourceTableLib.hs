{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
-- Regression test: non-recursive functions with an inline boolean case over a
-- certified predicate (including when an outer scrutinee was already split and
-- at the root with zero outer cases) synthesize and retain a #guard: selector.
module NonRecGuardSourceTableLib
  ( PrimTy(..)
  , PrimLit(..)
  , litType(..)
  , samePrim(..)
  , orderedAfter(..)
  , validKeys(..)
  , validKeysNil
  , validKeysStandalone(..)
  , validSingle(..)
  , validHeadPrim(..)
  ) where

import Data.Type.Equality ((:~:)(..))
import GHC.List (List)

data PrimTy = PInt | PChar | PFloat | PDouble | PByteArray
data PrimLit = LInt Int | LChar Int | LFloat Int

litType :: PrimLit -> PrimTy
litType (LInt _) = PInt
litType (LChar _) = PChar
litType (LFloat _) = PFloat

samePrim :: PrimTy -> PrimTy -> Bool
samePrim PInt PInt = True
samePrim PChar PChar = True
samePrim _ _ = False

orderedAfter :: PrimLit -> List PrimLit -> Bool
orderedAfter _ [] = True
orderedAfter prev (key : keys) = case samePrim (litType prev) (litType key) of
  False -> False
  True -> orderedAfter key keys

-- Used in a local type (early batch B0).
validKeys :: PrimTy -> List PrimLit -> Bool
validKeys _ [] = True
validKeys PFloat (_ : _) = False
validKeys PDouble (_ : _) = False
validKeys PByteArray (_ : _) = False
validKeys p (key : keys) = case samePrim p (litType key) of
  True -> orderedAfter key keys
  False -> False

validKeysNil :: foreach (p :: PrimTy) -> validKeys p [] :~: True
validKeysNil _ = Refl

-- Not used locally; must still publish a complete nominal table at module end.
validKeysStandalone :: PrimTy -> List PrimLit -> Bool
validKeysStandalone _ [] = True
validKeysStandalone PFloat (_ : _) = False
validKeysStandalone PDouble (_ : _) = False
validKeysStandalone PByteArray (_ : _) = False
validKeysStandalone p (key : keys) = case samePrim p (litType key) of
  True -> orderedAfter key keys
  False -> False

-- Zero outer cases with a predicate guard directly at the root.
validSingle :: PrimTy -> PrimLit -> Bool
validSingle p key = case samePrim p (litType key) of
  True -> True
  False -> False

-- Matches argument 1 with an exported predicate; must stay nominal at -O1/-O2.
validHeadPrim :: PrimTy -> List PrimTy -> Bool
validHeadPrim _ [] = True
validHeadPrim p (k : _) = case samePrim p k of
  False -> False
  True -> True
