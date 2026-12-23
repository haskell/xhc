{-# LANGUAGE DependentTypes, EmptyDataDecls, ImpredicativeTypes, StandaloneKindSignatures #-}
module TypeLambdaExpectedDependentKind where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)

data Box (x :: k)

type DepKind = forall (k :: Type) -> @U k %U -> Type
type BoxFn :: DepKind
type BoxFn = \(k :: Type) (x :: k) -> Box x

type Holds :: DepKind -> Type
data Holds f = Holds (Proxy (f Bool True))

callback :: Holds (\(k :: Type) (x :: k) -> Box x)
callback = Holds (Proxy :: Proxy (Box True))

type Identity :: forall (k :: Type) -> @U k %U -> k
type Identity = \(k :: Type) (x :: k) -> x

type AtBool :: Bool %U -> Type
type AtBool = BoxFn Bool

partial :: AtBool True :~: Box (Identity Bool True)
partial = Refl

type InferredBoolBox = (\(k :: Type) (x :: k) -> Box x) Bool

inferredPartial :: InferredBoolBox True :~: Box True
inferredPartial = Refl

inferredIdentity :: (\(k :: Type) -> \(x :: k) -> x) Bool True :~: True
inferredIdentity = Refl
