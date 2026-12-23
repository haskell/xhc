{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TemplateHaskell #-}
module ThReifyKindIndex where

import Language.Haskell.TH hiding (Q)
import ThReifyKindIndexLib

$(do info <- reify ''P
     case info of
       TyConI (DataD ctx _ bs k [RetainedGadtC [_] args _] ds) ->
         pure [DataD ctx (mkName "P2") bs k [RetainedGadtC [mkName "MkP2"] args (ConT (mkName "P2"))] ds]
       _ -> fail (show info))

data P3 where
  MkP3 :: foreach (n :: Nat) -> Q n ('MkTag :: Tag n) -> P3

useP2 :: P2 -> Nat
useP2 (MkP2 n MkQ) = n

useP3 :: P3 -> Nat
useP3 (MkP3 n MkQ) = n
