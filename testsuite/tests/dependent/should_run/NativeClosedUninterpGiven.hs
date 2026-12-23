{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main (main) where

import Data.Char (isDigit (..), isSpace (..), toLower (..), toUpper (..))
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(..))
import GHC.TypeLits (KnownChar, charVal)
import NativeClosedUninterpGivenProv (boomUpper (..), openUpper (..), secretUpper)

-- Open calls to imported functions without source tables, grounded by Givens.
upperGiven :: forall (c :: Char). (c ~ 'q') => toUpper c :~: 'Q'
upperGiven = Refl

lowerGiven :: forall (c :: Char). (c ~ 'Q') => toLower c :~: 'q'
lowerGiven = Refl

digitGiven :: forall (c :: Char). (c ~ '7') => isDigit c :~: True
digitGiven = Refl

-- Imported library function through a type synonym parameter.
type Space (c :: Char) = isSpace c

spaceSyn :: Space ' ' :~: True
spaceSyn = Refl

spaceSynNo :: Space 'x' :~: False
spaceSynNo = Refl

-- Constraint propagation when the concrete character arrives at a call site.
toUpperVal :: forall (c :: Char) (uc :: Char).
              (toUpper c ~ uc, KnownChar uc) => Proxy c -> Char
toUpperVal _ = charVal (Proxy @uc)

-- GADT match introducing a Given equality.
data SameChar (c :: Char) (d :: Char) where
  SameChar :: SameChar c c

viaGadt :: forall (c :: Char). SameChar c 'a' -> toUpper c :~: 'A'
viaGadt SameChar = Refl

-- Nested open calls grounded by a Given.
nestedGiven :: forall (c :: Char). (c ~ 'z') => toLower (toUpper c) :~: 'z'
nestedGiven = Refl

-- Given reduction propagating into another equality.
givenToUpper :: forall (c :: Char) (uc :: Char).
                (c ~ 'm', toUpper c ~ uc) => Proxy c -> Proxy uc -> uc :~: 'M'
givenToUpper _ _ = Refl

-- Cross-module imported function with exported body.
openProvGiven :: forall (c :: Char). (c ~ 'q') => openUpper c :~: 'Q'
openProvGiven = Refl

-- Withheld and erroring functions keep reflexivity when grounded.
secretRefl :: forall (c :: Char). (c ~ 'q') => secretUpper c :~: secretUpper c
secretRefl = Refl

boomRefl :: forall (c :: Char). (c ~ 'q') => boomUpper c :~: boomUpper c
boomRefl = Refl

main :: IO ()
main =
  case ( upperGiven @'q'
       , lowerGiven @'Q'
       , digitGiven @'7'
       , spaceSyn
       , spaceSynNo
       , viaGadt SameChar
       , nestedGiven @'z'
       , givenToUpper (Proxy @'m') (Proxy @'M')
       , openProvGiven @'q'
       , secretRefl @'q'
       , boomRefl @'q'
       ) of
    (Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl) -> do
      print (toUpperVal (Proxy @'q'))
      print (toUpperVal (Proxy @'a'))
