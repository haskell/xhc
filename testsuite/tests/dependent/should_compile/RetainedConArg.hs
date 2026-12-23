{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- Ordinary and promotable retained constructors of opaque datatypes can be
-- passed directly as retained arguments whose value the result type mentions.
module RetainedConArg
  ( lawRU, lawR, lawTmApp, lawWApp, lawPApp
  , appRULeaf, appRUNode, appRUNested, appRUInfer
  , appRLeaf, appRNode, appRInfer
  , appTmVar, appTmConNil, appTmConCons, appWNode, appPNode
  ) where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib
import RetainedCaseRefine (lawTm, isVarShift)

-- Unindexed mixed datatype RU (RULeaf and RUNode).
lawRU :: foreach (t :: RU) -> sizeRU t :~: sizeRU t
lawRU _ = Refl

appRULeaf :: sizeRU RULeaf :~: Z
appRULeaf = lawRU (RULeaf :: RU)

appRUNode :: sizeRU (RUNode Z RULeaf) :~: S Z
appRUNode = lawRU (RUNode Z RULeaf)

appRUNested :: sizeRU (RUNode (S Z) (RUNode Z RULeaf)) :~: S (S Z)
appRUNested = lawRU (RUNode (S Z) (RUNode Z RULeaf))

appRUInfer :: Bool
appRUInfer = case lawRU (RUNode Z RULeaf) of Refl -> True

-- Indexed mixed datatype R (RLeaf and RNode).
lawR :: forall (n :: Nat). foreach (t :: R n) -> sizeR t :~: sizeR t
lawR _ = Refl

appRLeaf :: sizeR (RLeaf :: R Z) :~: Z
appRLeaf = lawR RLeaf

appRNode :: sizeR (RNode Z (RLeaf :: R Z)) :~: S Z
appRNode = lawR (RNode Z RLeaf)

appRInfer :: Bool
appRInfer = case lawR (RNode Z (RLeaf :: R Z)) of Refl -> True

-- Retained constructor whose later field type mentions the retained field via
-- a type family (Args (arity k) n).
lawTmApp :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawTmApp = lawTm

appTmVar :: sizeTm (shiftTm (Var Z :: Tm Z)) :~: S Z
appTmVar = lawTmApp (Var Z)

appTmConNil :: sizeTm (shiftTm (Con Z ANil :: Tm Z)) :~: S Z
appTmConNil = lawTmApp (Con Z ANil)

appTmConCons :: sizeTm (shiftTm (Con (S Z) (ACons (Var Z) (ACons (Var Z) ANil)) :: Tm Z))
             :~: S (S (S Z))
appTmConCons = lawTmApp (Con (S Z) (ACons (Var Z) (ACons (Var Z) ANil)))

appIsVar :: isVar (shiftTm (Con Z ANil :: Tm Z)) :~: False
appIsVar = isVarShift (Con Z ANil)

-- Retained field after a plain field (WNode).
lawWApp :: foreach (t :: W) -> sizeW t :~: sizeW t
lawWApp _ = Refl

appWNode :: sizeW (WNode (S Z) Z VNil) :~: S Z
appWNode = lawWApp (WNode (S Z) Z VNil)

-- Two retained fields (PNode).
lawPApp :: forall (n :: Nat). foreach (t :: P n) -> sizeP t :~: sizeP t
lawPApp _ = Refl

appPNode :: sizeP (PNode Z Z VNil VNil (PLeaf :: P Z)) :~: Z
appPNode = lawPApp (PNode Z Z VNil VNil PLeaf)
