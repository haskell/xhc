{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
-- A string literal at a list kind is the promoted list of its characters.
-- See Note [String literals at a list kind] in GHC.Tc.Gen.HsType.
module NativeStringLiteralKind where

import Data.Kind (Type)
import Data.List (List)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import GHC.TypeLits (Symbol)

type S :: String
type S = "ab"

synonym :: S :~: ['a', 'b']
synonym = Refl

signature :: ("ab" :: List Char) :~: ['a', 'b']
signature = Refl

empty :: ("" :: String) :~: ([] :: List Char)
empty = Refl

closedCall :: reverse "abc" :~: "cba"
closedCall = Refl

closedSignature :: length ("abc" :: String) :~: 3
closedSignature = Refl

symbol :: Proxy ("ab" :: Symbol)
symbol = Proxy

inferred :: Proxy "ab"
inferred = Proxy

type F :: Symbol -> Type
type family F s where
  F "ab" = Bool

symbolFamily :: F "ab" :~: Bool
symbolFamily = Refl
