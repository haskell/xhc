{-# LANGUAGE DependentTypes, RequiredTypeArguments, TypeFamilies, UndecidableInstances, DataKinds, GADTs, PolyKinds, ExplicitForAll #-}
-- Constructor patterns on a foreach argument after leading visible forall ->
-- binders should keep the required-forall skolems in scope across the entire
-- match group for single-equation newtypes and multi-equation datatypes.
module RetainedLeadingReqForAllMatch where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Types (Matchability(Unmatchable))

type U = Unmatchable

type family MonadEq (m :: Type -> Type) (a :: Type) (x :: m a) (y :: m a) :: Type
type family PureOp (m :: Type -> Type) (a :: Type) (x :: a) :: m a
type family BindOp (m :: Type -> Type) (a :: Type) (b :: Type) (mx :: m a) (k :: a %U -> m b) :: m b

type BindComp ::
  forall (m :: Type -> Type) a b c.
  (a %U -> m b) -> (b %U -> m c) -> a %U -> m c
type family BindComp @m @a @b @c f g x where
  BindComp @m @a @b @c f g x = BindOp m b c (f x) g

class LawfulMonad (m :: Type -> Type) where
  mRefl :: forall a. forall (x :: m a) -> MonadEq m a x x
  mTrans ::
    forall a.
    forall (x :: m a) (y :: m a) (z :: m a) ->
    MonadEq m a x y ->
    MonadEq m a y z ->
    MonadEq m a x z
  mBindCong ::
    forall a b.
    forall (my :: m a) (f :: a %U -> m b) (g :: a %U -> m b) ->
    foreach (mx :: m a) ->
    MonadEq m a mx my ->
    (foreach (x :: a) -> MonadEq m b (f x) (g x)) ->
    MonadEq m b (BindOp m a b mx f) (BindOp m a b my g)
  mAssoc ::
    forall a b c.
    forall (f :: a %U -> m b) (g :: b %U -> m c) ->
    foreach (mx :: m a) ->
    MonadEq m c (BindOp m b c (BindOp m a b mx f) g) (BindOp m a c mx (BindComp @m @a @b @c f g))

-- Multi-equation algebraic datatype instance (with and without @a @b binders).
data MyMaybe a = MyNothing | MyJust a

type instance MonadEq MyMaybe a x y = x :~: y
type instance PureOp MyMaybe a x = MyJust x
type family BindMyMaybe (mx :: MyMaybe a) (k :: a %U -> MyMaybe b) :: MyMaybe b where
  BindMyMaybe MyNothing _ = MyNothing
  BindMyMaybe (MyJust x) k = k x
type instance BindOp MyMaybe a b mx k = BindMyMaybe mx k

instance LawfulMonad MyMaybe where
  mRefl _ = Refl
  mTrans _ _ _ Refl Refl = Refl
  mBindCong @a @b my f g MyNothing Refl _ = Refl
  mBindCong @a @b my f g (MyJust x) Refl fg = fg x
  mAssoc f g MyNothing = Refl
  mAssoc f g (MyJust _) = Refl

-- Single-equation algebraic wrapper around an abstract monad application (IdentityT shape).
data IdT (m :: Type -> Type) a = MkIdT (m a)

runIdT :: forall m a. IdT m a -> m a
runIdT (MkIdT x) = x

type IdStep :: forall (m :: Type -> Type) a b. (a %U -> IdT m b) -> a %U -> m b
type family IdStep @m @a @b k x where
  IdStep @m @a @b k x = runIdT (k x)

newtype IdTEq m a (x :: IdT m a) (y :: IdT m a) =
  MkIdTEq { unIdTEq :: MonadEq m a (runIdT x) (runIdT y) }

type instance MonadEq (IdT m) a x y = IdTEq m a x y
type instance PureOp (IdT m) a x = MkIdT (PureOp m a x)
type instance BindOp (IdT m) a b mx k = MkIdT (BindOp m a b (runIdT mx) (IdStep @m @a @b k))

instance LawfulMonad m => LawfulMonad (IdT m) where
  mRefl x = MkIdTEq (mRefl (type (runIdT x)))
  mTrans x y z (MkIdTEq e1) (MkIdTEq e2) =
    MkIdTEq (mTrans (type (runIdT x)) (type (runIdT y)) (type (runIdT z)) e1 e2)
  mBindCong @a @b my f g (MkIdT inner) (MkIdTEq eq) fg =
    MkIdTEq
      ( mBindCong
          (type (runIdT my))
          (type (IdStep @m @a @b f))
          (type (IdStep @m @a @b g))
          inner
          eq
          (\x -> case fg x of MkIdTEq eqK -> eqK)
      )
  mAssoc @a @b @c f g (MkIdT inner) =
    MkIdTEq
      ( mTrans
          (type (BindOp m b c (BindOp m a b inner (IdStep @m @a @b f)) (IdStep @m @b @c g)))
          (type (BindOp m a c inner (BindComp @m @a @b @c (IdStep @m @a @b f) (IdStep @m @b @c g))))
          (type (BindOp m a c inner (IdStep @m @a @c (BindComp @(IdT m) @a @b @c f g))))
          (mAssoc (type (IdStep @m @a @b f)) (type (IdStep @m @b @c g)) inner)
          ( mBindCong
              inner
              (type (BindComp @m @a @b @c (IdStep @m @a @b f) (IdStep @m @b @c g)))
              (type (IdStep @m @a @c (BindComp @(IdT m) @a @b @c f g)))
              inner
              (mRefl inner)
              (\x -> mRefl (type (BindOp m b c (runIdT (f x)) (IdStep @m @b @c g))))
          )
      )

-- Single-equation algebraic wrapper around a function field (ReaderT shape)
-- plus partial-arity head matching.
data RdT r (m :: Type -> Type) a = MkRdT (r -> m a)

type family UnRdT (mx :: RdT r m a) (env :: r) :: m a where
  UnRdT (MkRdT fn) env = fn env

type RdStep :: forall r (m :: Type -> Type) a b. (a %U -> RdT r m b) -> r -> a %U -> m b
type family RdStep @r @m @a @b k env x where
  RdStep @r @m @a @b k env x = UnRdT (k x) env

newtype RdTEq r m a (x :: RdT r m a) (y :: RdT r m a) =
  MkRdTEq (foreach (env :: r) -> MonadEq m a (UnRdT x env) (UnRdT y env))

type instance MonadEq (RdT r m) a x y = RdTEq r m a x y
type instance PureOp (RdT r m) a x = MkRdT (\_ -> PureOp m a x)
type instance BindOp (RdT r m) a b mx k =
  MkRdT (\env -> BindOp m a b (UnRdT mx env) (RdStep @r @m @a @b k env))

instance LawfulMonad m => LawfulMonad (RdT r m) where
  mRefl x = MkRdTEq (\env -> mRefl (type (UnRdT x env)))
  mTrans x y z (MkRdTEq e1) (MkRdTEq e2) =
    MkRdTEq (\env -> mTrans (type (UnRdT x env)) (type (UnRdT y env)) (type (UnRdT z env)) (e1 env) (e2 env))
  mBindCong @a @b my f g (MkRdT fn) = \(MkRdTEq eq) fg ->
    MkRdTEq
      ( \env ->
          mBindCong
            (type (UnRdT my env))
            (type (RdStep @r @m @a @b f env))
            (type (RdStep @r @m @a @b g env))
            (fn env)
            (eq env)
            (\x -> case fg x of MkRdTEq eqK -> eqK env)
      )
  mAssoc @a @b @c f g (MkRdT fn) =
    MkRdTEq
      ( \env ->
          mTrans
            (type (BindOp m b c (BindOp m a b (fn env) (RdStep @r @m @a @b f env)) (RdStep @r @m @b @c g env)))
            (type (BindOp m a c (fn env) (BindComp @m @a @b @c (RdStep @r @m @a @b f env) (RdStep @r @m @b @c g env))))
            (type (BindOp m a c (fn env) (RdStep @r @m @a @c (BindComp @(RdT r m) @a @b @c f g) env)))
            (mAssoc (type (RdStep @r @m @a @b f env)) (type (RdStep @r @m @b @c g env)) (fn env))
            ( mBindCong
                (type (fn env))
                (type (BindComp @m @a @b @c (RdStep @r @m @a @b f env) (RdStep @r @m @b @c g env)))
                (type (RdStep @r @m @a @c (BindComp @(RdT r m) @a @b @c f g) env))
                (fn env)
                (mRefl (type (fn env)))
                (\x -> mRefl (type (BindOp m b c (UnRdT (f x) env) (RdStep @r @m @b @c g env))))
            )
      )

-- Multi-equation catch-style method on Either.
data MyEither e a = MyLeft e | MyRight a

type family CatchOp e (m :: Type -> Type) a (mx :: m a) (h :: e %U -> m a) :: m a
type instance MonadEq (MyEither e) a x y = x :~: y
type family CatchMyEither (mx :: MyEither e a) (h :: e %U -> MyEither e a) :: MyEither e a where
  CatchMyEither (MyLeft err) h = h err
  CatchMyEither (MyRight val) _ = MyRight val
type instance CatchOp e (MyEither e) a mx h = CatchMyEither mx h

meCatchCongR ::
  forall e a.
  forall (h1 :: e %U -> MyEither e a) (h2 :: e %U -> MyEither e a) ->
  foreach (mx :: MyEither e a) ->
  (foreach (err :: e) -> h1 err :~: h2 err) ->
  CatchOp e (MyEither e) a mx h1 :~: CatchOp e (MyEither e) a mx h2
meCatchCongR @e @a h1 h2 (MyLeft err) eq = eq err
meCatchCongR @e @a h1 h2 (MyRight _) _ = Refl
