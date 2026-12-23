{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, LinearTypes, NoListTuplePuns #-}
-- A match on a foreach value whose datatype has a constructor with a
-- retained field gives each branch the equality t ~ 'C fields. This is true
-- for a case and for the equations of a function.
module RetainedCaseRefine
  ( isVarShift, lawTm, lawArgs, isVarShiftE, lawTmE, lawArgsE ) where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

-- Each branch needs only its own Given.
isVarShift :: forall (n :: Nat). foreach (t :: Tm n) -> isVar (shiftTm t) :~: isVar t
isVarShift t = case t of
  Var _ -> Refl
  Con _ _ -> Refl

-- The Given names the fields of the match. The claim is in the signature of
-- a helper, because an expression signature in a branch does not see the
-- refinement of the scrutinee.
needSize :: forall (n :: Nat) (m :: Nat). foreach (t :: Tm n) (as :: Args m n)
         -> sizeTm t :~: S (sizeArgs as) -> Bool
needSize _ _ Refl = True

ownFields :: forall (n :: Nat). foreach (t :: Tm n) -> Bool
ownFields t = case t of
  Var _ -> True
  Con _ as -> needSize t as Refl

-- Mutual induction over Tm and Args.
lawTm :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawTm t = case t of
  Var _ -> Refl
  Con _ as -> case lawArgs as of
    Refl -> Refl

lawArgs :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n)
        -> sizeArgs (shiftArgs as) :~: sizeArgs as
lawArgs as = case as of
  ANil -> Refl
  ACons t rest -> case lawTm t of
    Refl -> case lawArgs rest of
      Refl -> Refl

-- The same laws by equations.
isVarShiftE :: forall (n :: Nat). foreach (t :: Tm n) -> isVar (shiftTm t) :~: isVar t
isVarShiftE (Var _) = Refl
isVarShiftE (Con _ _) = Refl

lawTmE :: forall (n :: Nat). foreach (t :: Tm n) -> sizeTm (shiftTm t) :~: sizeTm t
lawTmE (Var _) = Refl
lawTmE (Con _ as) = case lawArgsE as of
  Refl -> Refl

lawArgsE :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n)
         -> sizeArgs (shiftArgs as) :~: sizeArgs as
lawArgsE ANil = Refl
lawArgsE (ACons t rest) = case lawTmE t of
  Refl -> case lawArgsE rest of
    Refl -> Refl

-- Each branch returns a witness whose index is the promoted constructor.
data TmShape (t :: Tm n) where
  VarShape :: TmShape (Var x)
  ConShape :: TmShape (Con k as)

tmShape :: forall (n :: Nat). foreach (t :: Tm n) -> TmShape t
tmShape t = case t of
  Var _ -> VarShape
  Con _ _ -> ConShape

tmShapeE :: forall (n :: Nat). foreach (t :: Tm n) -> TmShape t
tmShapeE (Var _) = VarShape
tmShapeE (Con _ _) = ConShape

-- A mixed datatype whose retained constructor has a plain payload.
data RShape (t :: R n) where
  LeafShape :: RShape RLeaf
  NodeShape :: RShape (RNode k u)

rShape :: forall (n :: Nat). foreach (t :: R n) -> RShape t
rShape t = case t of
  RLeaf -> LeafShape
  RNode _ _ -> NodeShape

needNode :: forall (n :: Nat). foreach (t :: R n) (u :: R n) -> sizeR t :~: S (sizeR u) -> Bool
needNode _ _ Refl = True

sizeRNode :: forall (n :: Nat). foreach (t :: R n) -> Bool
sizeRNode t = case t of
  RLeaf -> True
  RNode _ u -> needNode t u Refl

-- Two retained fields.
needP :: forall (n :: Nat). foreach (t :: P n) (a :: Nat) (u :: P n)
      -> sizeP t :~: plus a (sizeP u) -> Bool
needP _ _ _ Refl = True

sizePNode :: forall (n :: Nat). foreach (t :: P n) -> Bool
sizePNode t = case t of
  PLeaf -> True
  PNode a _ _ _ u -> needP t a u Refl

-- A retained field after a plain field.
needW :: foreach (t :: W) (m :: Nat) (k :: Nat) -> sizeW t :~: plus m k -> Bool
needW _ _ _ Refl = True

sizeWNode :: foreach (t :: W) -> Bool
sizeWNode t = case t of
  WLeaf -> True
  WNode m k _ -> needW t m k Refl

-- A function-valued retained field.
needF :: forall (n :: Nat). foreach (t :: F n) (g :: Nat -> Nat) -> applyF t :~: g Z -> Bool
needF _ _ Refl = True

applyFNode :: forall (n :: Nat). foreach (t :: F n) -> Bool
applyFNode t = case t of
  FLeaf -> True
  FNode g _ -> needF t g Refl

-- Every constructor is retained, and none has the shape of a package.
data TwoR where
  MkTwoR :: foreach (a :: Nat) -> foreach (b :: Nat) -> TwoR

data TwoRShape (t :: TwoR) where
  TwoRShape :: TwoRShape (MkTwoR a b)

twoRShape :: foreach (t :: TwoR) -> TwoRShape t
twoRShape t = case t of
  MkTwoR _ _ -> TwoRShape

data One where
  MkOne :: foreach (n :: Nat) -> One

data OneShape (t :: One) where
  OneShape :: OneShape (MkOne n)

oneShape :: foreach (t :: One) -> OneShape t
oneShape t = case t of
  MkOne _ -> OneShape

data PW where
  MkPW :: Nat -> foreach (k :: Nat) -> V k -> PW

data PWShape (t :: PW) where
  PWShape :: PWShape (MkPW m k v)

pwShape :: foreach (t :: PW) -> PWShape t
pwShape t = case t of
  MkPW _ _ _ -> PWShape

-- Pattern wrappers (bangs and type signatures), guards, and wildcard fallback.
ownFieldsWrapped :: forall (n :: Nat). foreach (t :: Tm n) -> Bool
ownFieldsWrapped t = case t of
  Con !k !as -> needSize t as Refl
  _          -> True

ownFieldsSig :: forall (n :: Nat). foreach (t :: Tm n) -> Bool
ownFieldsSig t = case t of
  Con (k :: Nat) (as :: Args (arity k) n) | True -> needSize t as Refl
  _ -> True

-- A retained constructor with a linear payload field.
data LTm (n :: Nat) where
  LVar :: Nat -> LTm n
  LCon :: foreach (k :: Nat) -> Args (arity k) n %1 -> LTm n

data LTmShape (t :: LTm n) where
  LVarShape :: LTmShape (LVar x)
  LConShape :: LTmShape (LCon k as)

lTmShape :: forall (n :: Nat). foreach (t :: LTm n) -> LTmShape t
lTmShape t = case t of
  LVar _   -> LVarShape
  LCon _ _ -> LConShape
