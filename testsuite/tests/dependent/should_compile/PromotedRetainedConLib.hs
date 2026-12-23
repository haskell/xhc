{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeFamilies #-}
module PromotedRetainedConLib where

import Data.Proxy (Proxy (..))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

-- 1. Single retained field, plain result.
data Single where
  MkSingle :: foreach (n :: Nat) -> Single

type family UnSingle (s :: Single) :: Nat where
  UnSingle ('MkSingle n) = n

-- 2. Single retained field, direct result index.
data Wrap (n :: Nat) where
  MkWrap :: foreach (n :: Nat) -> Wrap n

type family UnWrap (w :: Wrap n) :: Nat where
  UnWrap ('MkWrap n) = n

-- 3. Single retained field, computed result index (LTNatA).
data CmpA (m :: Nat) (n :: Nat) where
  LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))

-- 4. Single retained field + payload + result index.
data IndexedBox (n :: Nat) where
  MkIBox :: foreach (n :: Nat) -> Proxy n -> IndexedBox n

type PromSingle = 'MkSingle ('S 'Z)
type PromWrap   = 'MkWrap ('S ('S 'Z))
type PromLT01   = ('LTNatA 'Z :: CmpA 'Z ('S 'Z))
type PromLT13   = ('LTNatA ('S 'Z) :: CmpA ('S 'Z) ('S ('S ('S 'Z))))
type PromIBox   = ('MkIBox ('S 'Z) 'Proxy :: IndexedBox ('S 'Z))

proxyLT01 :: Proxy PromLT01
proxyLT01 = Proxy

proxyLT13 :: Proxy PromLT13
proxyLT13 = Proxy

proxyIBox :: Proxy PromIBox
proxyIBox = Proxy
