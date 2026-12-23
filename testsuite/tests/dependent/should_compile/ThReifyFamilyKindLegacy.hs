{-# LANGUAGE DataKinds, EmptyDataDecls, NoDependentTypes #-}
{-# LANGUAGE StandaloneKindSignatures, TemplateHaskell, TypeFamilies #-}
module ThReifyFamilyKindLegacy where

import Control.Monad (unless)
import qualified Data.Kind as K
import Language.Haskell.TH (Type(..), reifyType)

data G (b :: Bool)

type family F (b :: Bool) :: K.Type where
  F b = G b

$(pure [])

$(do family <- reifyType ''F
     datatype <- reifyType ''G
     let ordinaryKind = AppT (AppT ArrowT (ConT ''Bool)) StarT
     unless (family == ordinaryKind && datatype == ordinaryKind) $
       fail (show (family, datatype))
     pure [])

type CopyG :: $(reifyType ''G)
data CopyG b

type CopyF :: $(reifyType ''F)
type family CopyF b where
  CopyF b = G b
