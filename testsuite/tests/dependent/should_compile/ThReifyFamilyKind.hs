{-# LANGUAGE DataKinds, DependentTypes, EmptyDataDecls, GADTs #-}
{-# LANGUAGE StandaloneKindSignatures, TemplateHaskell, TypeFamilies, TypeOperators #-}
module ThReifyFamilyKind where

import qualified Data.Kind as K
import Data.Type.Equality ((:~:)(Refl))
import Language.Haskell.TH (reifyType)

data G (b :: Bool)

type family F (b :: Bool) :: K.Type where
  F b = G b

$(pure [])

type CopyF :: $(reifyType ''F)
type CopyF = F

type CopyG :: $(reifyType ''G)
type CopyG = G

proof :: CopyF 'True :~: CopyG 'True
proof = Refl
