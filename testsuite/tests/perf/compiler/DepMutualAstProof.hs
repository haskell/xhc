{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

-- | Compile-time benchmark for mutually recursive index datatypes,
-- certified source equations, GADT typing proofs, and -O2 simplification.
-- See Note [Mutually recursive AST proof benchmark].
module DepMutualAstProof where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

{- Note [Mutually recursive AST proof benchmark]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
DepMutualAstProof models a small dependent-type proof kernel that stresses five
compiler paths together:
1. Native index domain checks across a 5-way mutually recursive syntax clique
   (Kind, Ty, Expr, Co, Repl) with derived Eq instances.
2. Speculative desugaring and pattern-match checking under
   -Werror=incomplete-patterns alongside local derived instances.
3. Cached indexed-GADT constructor metadata on multi-constructor judgments.
4. Per-module source-table dependency verification across repeated open calls.
5. O(V+E) implicit-existential pre-scans over mutually recursive closed families.
6. Simplifier application-spine hole typing at -O2 for wide foreach telescopes.
-}

-- | Peano natural numbers for de Bruijn indices.
data Nat = Zero | Succ Nat
  deriving (Eq)

-- | Shift a de Bruijn index at cutoff c.
shiftVar :: Nat -> Nat -> Nat
shiftVar Zero x = Succ x
shiftVar (Succ _) Zero = Zero
shiftVar (Succ c) (Succ x) = Succ (shiftVar c x)

-- | Mutually recursive syntax clique.
data Kind
  = KStar
  | KTy Ty
  | KFun Kind Kind
  deriving (Eq)

data Ty
  = TBase
  | TVar Nat
  | TArr Ty Ty
  | TPi Ty Ty
  | TAll Kind Ty
  | TApp Ty Ty
  | TCast Ty Co
  | TTm Expr
  deriving (Eq)

data Expr
  = EVar Nat
  | ELam Ty Expr
  | EApp Expr Expr
  | ECast Expr Co
  | ELet Ty Expr Expr
  | EPair Expr Expr
  | EAnn Expr Ty Kind
  | EUse Repl Expr
  deriving (Eq)

data Co
  = CoRefl Ty
  | CoSym Co
  | CoTrans Co Co
  | CoArr Co Co
  | CoPi Co Co
  | CoApp Co Co
  | CoStep Expr Expr
  | CoCon (List Co)
  deriving (Eq)

data Repl
  = MkRepl Ty Expr Co Kind (List Ty)
  deriving (Eq)

-- | Structural shifts across the mutually recursive clique.
shiftKind :: Nat -> Kind -> Kind
shiftKind _ KStar = KStar
shiftKind c (KTy t) = KTy (shiftTy c t)
shiftKind c (KFun k1 k2) = KFun (shiftKind c k1) (shiftKind (Succ c) k2)

shiftTy :: Nat -> Ty -> Ty
shiftTy _ TBase = TBase
shiftTy c (TVar x) = TVar (shiftVar c x)
shiftTy c (TArr a b) = TArr (shiftTy c a) (shiftTy c b)
shiftTy c (TPi a b) = TPi (shiftTy c a) (shiftTy (Succ c) b)
shiftTy c (TAll k b) = TAll (shiftKind c k) (shiftTy (Succ c) b)
shiftTy c (TApp f a) = TApp (shiftTy c f) (shiftTy c a)
shiftTy c (TCast t g) = TCast (shiftTy c t) (shiftCo c g)
shiftTy c (TTm e) = TTm (shiftExpr c e)

shiftExpr :: Nat -> Expr -> Expr
shiftExpr _ (EVar x) = EVar x
shiftExpr c (ELam t b) = ELam (shiftTy c t) (shiftExpr c b)
shiftExpr c (EApp f a) = EApp (shiftExpr c f) (shiftExpr c a)
shiftExpr c (ECast e g) = ECast (shiftExpr c e) (shiftCo c g)
shiftExpr c (ELet t a b) = ELet (shiftTy c t) (shiftExpr c a) (shiftExpr c b)
shiftExpr c (EPair a b) = EPair (shiftExpr c a) (shiftExpr c b)
shiftExpr c (EAnn e t k) = EAnn (shiftExpr c e) (shiftTy c t) (shiftKind c k)
shiftExpr c (EUse r e) = EUse (shiftRepl c r) (shiftExpr c e)

shiftCo :: Nat -> Co -> Co
shiftCo c (CoRefl t) = CoRefl (shiftTy c t)
shiftCo c (CoSym g) = CoSym (shiftCo c g)
shiftCo c (CoTrans g1 g2) = CoTrans (shiftCo c g1) (shiftCo c g2)
shiftCo c (CoArr g1 g2) = CoArr (shiftCo c g1) (shiftCo c g2)
shiftCo c (CoPi g1 g2) = CoPi (shiftCo c g1) (shiftCo (Succ c) g2)
shiftCo c (CoApp g1 g2) = CoApp (shiftCo c g1) (shiftCo c g2)
shiftCo c (CoStep e1 e2) = CoStep (shiftExpr c e1) (shiftExpr c e2)
shiftCo c (CoCon gs) = CoCon (shiftCos c gs)

shiftCos :: Nat -> List Co -> List Co
shiftCos _ [] = []
shiftCos c (g : gs) = shiftCo c g : shiftCos c gs

shiftRepl :: Nat -> Repl -> Repl
shiftRepl c (MkRepl t e g k ts) = MkRepl (shiftTy c t) (shiftExpr c e) (shiftCo c g) (shiftKind c k) (shiftCtx c ts)

-- | Coercion endpoints with mutual recursion across lists.
coLeft :: Co -> Ty
coLeft (CoRefl t) = t
coLeft (CoSym g) = coRight g
coLeft (CoTrans g1 _) = coLeft g1
coLeft (CoArr g1 g2) = TArr (coLeft g1) (coLeft g2)
coLeft (CoPi g1 g2) = TPi (coLeft g1) (coLeft g2)
coLeft (CoApp g1 g2) = TApp (coLeft g1) (coLeft g2)
coLeft (CoStep e1 _) = TTm e1
coLeft (CoCon gs) = foldTyApps (coLefts gs)

coRight :: Co -> Ty
coRight (CoRefl t) = t
coRight (CoSym g) = coLeft g
coRight (CoTrans _ g2) = coRight g2
coRight (CoArr g1 g2) = TArr (coRight g1) (coRight g2)
coRight (CoPi g1 g2) = TPi (coRight g1) (coRight g2)
coRight (CoApp g1 g2) = TApp (coRight g1) (coRight g2)
coRight (CoStep _ e2) = TTm e2
coRight (CoCon gs) = foldTyApps (coRights gs)

coLefts :: List Co -> List Ty
coLefts [] = []
coLefts (g : gs) = coLeft g : coLefts gs

coRights :: List Co -> List Ty
coRights [] = []
coRights (g : gs) = coRight g : coRights gs

foldTyApps :: List Ty -> Ty
foldTyApps [] = TBase
foldTyApps (t : []) = t
foldTyApps (t : ts) = TApp t (foldTyApps ts)

-- | Context lookup.
lookupCtx :: List Ty -> Nat -> Maybe Ty
lookupCtx [] _ = Nothing
lookupCtx (t : _) Zero = Just t
lookupCtx (_ : ts) (Succ x) = lookupCtx ts x

shiftCtx :: Nat -> List Ty -> List Ty
shiftCtx _ [] = []
shiftCtx c (t : ts) = shiftTy c t : shiftCtx c ts

-- | Shift commutes with foldTyApps.
shiftFoldTyApps :: foreach (c :: Nat) (ts :: List Ty) -> foldTyApps (shiftCtx c ts) :~: shiftTy c (foldTyApps ts)
shiftFoldTyApps _ [] = Refl
shiftFoldTyApps _ (_ : []) = Refl
shiftFoldTyApps c (_ : t2 : ts) = case shiftFoldTyApps c (t2 : ts) of
  Refl -> Refl

-- | Shift commutes with coercion endpoints.
shiftCoLeft :: foreach (c :: Nat) (g :: Co) -> coLeft (shiftCo c g) :~: shiftTy c (coLeft g)
shiftCoLeft _ (CoRefl _) = Refl
shiftCoLeft c (CoSym g) = shiftCoRight c g
shiftCoLeft c (CoTrans g1 _) = shiftCoLeft c g1
shiftCoLeft c (CoArr g1 g2) = case shiftCoLeft c g1 of
  Refl -> case shiftCoLeft c g2 of
    Refl -> Refl
shiftCoLeft c (CoPi g1 g2) = case shiftCoLeft c g1 of
  Refl -> case shiftCoLeft (Succ c) g2 of
    Refl -> Refl
shiftCoLeft c (CoApp g1 g2) = case shiftCoLeft c g1 of
  Refl -> case shiftCoLeft c g2 of
    Refl -> Refl
shiftCoLeft _ (CoStep _ _) = Refl
shiftCoLeft c (CoCon gs) = case shiftCoLefts c gs of
  Refl -> shiftFoldTyApps c (coLefts gs)

shiftCoRight :: foreach (c :: Nat) (g :: Co) -> coRight (shiftCo c g) :~: shiftTy c (coRight g)
shiftCoRight _ (CoRefl _) = Refl
shiftCoRight c (CoSym g) = shiftCoLeft c g
shiftCoRight c (CoTrans _ g2) = shiftCoRight c g2
shiftCoRight c (CoArr g1 g2) = case shiftCoRight c g1 of
  Refl -> case shiftCoRight c g2 of
    Refl -> Refl
shiftCoRight c (CoPi g1 g2) = case shiftCoRight c g1 of
  Refl -> case shiftCoRight (Succ c) g2 of
    Refl -> Refl
shiftCoRight c (CoApp g1 g2) = case shiftCoRight c g1 of
  Refl -> case shiftCoRight c g2 of
    Refl -> Refl
shiftCoRight _ (CoStep _ _) = Refl
shiftCoRight c (CoCon gs) = case shiftCoRights c gs of
  Refl -> shiftFoldTyApps c (coRights gs)

shiftCoLefts :: foreach (c :: Nat) (gs :: List Co) -> coLefts (shiftCos c gs) :~: shiftCtx c (coLefts gs)
shiftCoLefts _ [] = Refl
shiftCoLefts c (g : gs) = case shiftCoLeft c g of
  Refl -> case shiftCoLefts c gs of
    Refl -> Refl

shiftCoRights :: foreach (c :: Nat) (gs :: List Co) -> coRights (shiftCos c gs) :~: shiftCtx c (coRights gs)
shiftCoRights _ [] = Refl
shiftCoRights c (g : gs) = case shiftCoRight c g of
  Refl -> case shiftCoRights c gs of
    Refl -> Refl

-- | Indexed GADT typing judgment over the syntax clique.
type HasType :: List Ty -> Expr -> Ty -> Type
data HasType ctx e t where
  TyVar  :: forall ctx x t. lookupCtx ctx x :~: Just t -> HasType ctx (EVar x) t
  TyLam  :: forall ctx a b body. HasType (a : ctx) body b -> HasType ctx (ELam a body) (TArr a b)
  TyApp  :: forall ctx f arg a b. HasType ctx f (TArr a b) -> HasType ctx arg a -> HasType ctx (EApp f arg) b
  TyCast :: forall ctx e g. HasType ctx e (coLeft g) -> HasType ctx (ECast e g) (coRight g)
  TyLet  :: forall ctx e1 e2 a b. HasType ctx e1 a -> HasType (a : ctx) e2 b -> HasType ctx (ELet a e1 e2) b
  TyPair :: forall ctx e1 e2 a b. HasType ctx e1 a -> HasType ctx e2 b -> HasType ctx (EPair e1 e2) (TApp a b)
  TyAnn  :: forall ctx e t k. HasType ctx e t -> HasType ctx (EAnn e t k) t
  TyUse  :: forall ctx r e t. HasType ctx e t -> HasType ctx (EUse r e) t

-- | Small-step reduction judgment.
type Step :: Expr -> Expr -> Type
data Step e1 e2 where
  StAppL  :: forall f1 f2 a. Step f1 f2 -> Step (EApp f1 a) (EApp f2 a)
  StAppR  :: forall f a1 a2. Step a1 a2 -> Step (EApp f a1) (EApp f a2)
  StCast  :: forall e1 e2 g. Step e1 e2 -> Step (ECast e1 g) (ECast e2 g)
  StLet   :: forall a a1 a2 b. Step a1 a2 -> Step (ELet a a1 b) (ELet a a2 b)
  StPairL :: forall a1 a2 b. Step a1 a2 -> Step (EPair a1 b) (EPair a2 b)
  StPairR :: forall a b1 b2. Step b1 b2 -> Step (EPair a b1) (EPair a b2)
  StAnn   :: forall e1 e2 t k. Step e1 e2 -> Step (EAnn e1 t k) (EAnn e2 t k)
  StUse   :: forall r e1 e2. Step e1 e2 -> Step (EUse r e1) (EUse r e2)

-- | Lookup stability under shifting.
lookupShift ::
  forall (t :: Ty).
  foreach (c :: Nat) (ctx :: List Ty) (x :: Nat) ->
  lookupCtx ctx x :~: Just t ->
  lookupCtx (shiftCtx c ctx) x :~: Just (shiftTy c t)
lookupShift _ [] _ eq = case eq of {}
lookupShift _ (_ : _) Zero Refl = Refl
lookupShift c (_ : ts) (Succ x) eq = lookupShift c ts x eq

-- | Wide-telescope preservation proof over HasType and Step.
preserveWide ::
  forall (ctx :: List Ty) (t :: Ty).
  foreach (e1 :: Expr) (e2 :: Expr) (c :: Nat) (r :: Repl) (g :: Co) (k :: Kind) ->
  HasType ctx e1 t ->
  Step e1 e2 ->
  HasType ctx e2 t
preserveWide (EApp f1 _) (EApp f2 _) c r g k (TyApp df da) (StAppL st) =
  TyApp (preserveWide f1 f2 c r g k df st) da
preserveWide (EApp _ a1) (EApp _ a2) c r g k (TyApp df da) (StAppR st) =
  TyApp df (preserveWide a1 a2 c r g k da st)
preserveWide (ECast e1 _) (ECast e2 _) c r g k (TyCast de) (StCast st) =
  TyCast (preserveWide e1 e2 c r g k de st)
preserveWide (ELet _ a1 _) (ELet _ a2 _) c r g k (TyLet de1 db) (StLet st) =
  TyLet (preserveWide a1 a2 c r g k de1 st) db
preserveWide (EPair a1 _) (EPair a2 _) c r g k (TyPair de1 de2) (StPairL st) =
  TyPair (preserveWide a1 a2 c r g k de1 st) de2
preserveWide (EPair _ b1) (EPair _ b2) c r g k (TyPair de1 de2) (StPairR st) =
  TyPair de1 (preserveWide b1 b2 c r g k de2 st)
preserveWide (EAnn e1 _ _) (EAnn e2 _ _) c r g k (TyAnn de) (StAnn st) =
  TyAnn (preserveWide e1 e2 c r g k de st)
preserveWide (EUse _ e1) (EUse _ e2) c r g k (TyUse de) (StUse st) =
  TyUse (preserveWide e1 e2 c r g k de st)

-- | Shift preserves typing and exercises repeated coLeft/coRight reductions.
shiftTyping ::
  forall (t :: Ty).
  foreach (c :: Nat) (ctx :: List Ty) (e :: Expr) ->
  HasType ctx e t ->
  HasType (shiftCtx c ctx) (shiftExpr c e) (shiftTy c t)
shiftTyping c ctx (EVar x) (TyVar eq) =
  TyVar (lookupShift c ctx x eq)
shiftTyping c ctx (ELam a body) (TyLam dbody) =
  TyLam (shiftTyping c (a : ctx) body dbody)
shiftTyping c ctx (EApp f arg) (TyApp df da) =
  TyApp (shiftTyping c ctx f df) (shiftTyping c ctx arg da)
shiftTyping c ctx (ECast e g) (TyCast de) =
  case shiftCoLeft c g of
    Refl -> case shiftCoRight c g of
      Refl -> TyCast (shiftTyping c ctx e de)
shiftTyping c ctx (ELet a e1 e2) (TyLet de1 de2) =
  TyLet (shiftTyping c ctx e1 de1) (shiftTyping c (a : ctx) e2 de2)
shiftTyping c ctx (EPair e1 e2) (TyPair de1 de2) =
  TyPair (shiftTyping c ctx e1 de1) (shiftTyping c ctx e2 de2)
shiftTyping c ctx (EAnn e _ _) (TyAnn de) =
  TyAnn (shiftTyping c ctx e de)
shiftTyping c ctx (EUse _ e) (TyUse de) =
  TyUse (shiftTyping c ctx e de)

data Pair a b = MkPair a b

-- | Repeated open source-table uses across multiple proof signatures.
coSymLeft :: foreach (g :: Co) -> coLeft (CoSym g) :~: coRight g
coSymLeft _ = Refl

coSymRight :: foreach (g :: Co) -> coRight (CoSym g) :~: coLeft g
coSymRight _ = Refl

coArrEnds ::
  foreach (g1 :: Co) (g2 :: Co) ->
  Pair (coLeft (CoArr g1 g2) :~: TArr (coLeft g1) (coLeft g2))
       (coRight (CoArr g1 g2) :~: TArr (coRight g1) (coRight g2))
coArrEnds _ _ = MkPair Refl Refl

coPiEnds ::
  foreach (g1 :: Co) (g2 :: Co) ->
  Pair (coLeft (CoPi g1 g2) :~: TPi (coLeft g1) (coLeft g2))
       (coRight (CoPi g1 g2) :~: TPi (coRight g1) (coRight g2))
coPiEnds _ _ = MkPair Refl Refl

coAppEnds ::
  foreach (g1 :: Co) (g2 :: Co) ->
  Pair (coLeft (CoApp g1 g2) :~: TApp (coLeft g1) (coLeft g2))
       (coRight (CoApp g1 g2) :~: TApp (coRight g1) (coRight g2))
coAppEnds _ _ = MkPair Refl Refl
