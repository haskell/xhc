{-# LANGUAGE DataKinds, DependentTypes, EmptyDataDecls #-}
{-# LANGUAGE StandaloneKindSignatures, TemplateHaskell, TypeFamilies #-}
module ThReifyFamilyKindMismatch where

import qualified Data.Kind as K
import Language.Haskell.TH (reifyType)

type family F (b :: Bool) :: K.Type where
  F b = Bool

$(pure [])

type Copy :: $(reifyType ''F)
data Copy b
