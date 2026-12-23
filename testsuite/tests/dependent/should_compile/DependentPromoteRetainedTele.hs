{-# LANGUAGE DependentTypes, TypeFamilies #-}
-- Client module testing cross-module promotion of constructors with post-field
-- equality and type telescopes, computed result indices, and type-family
-- pattern matching on promoted coercion-bearing constructors.
module DependentPromoteRetainedTele where

import Data.Type.Equality ((:~:)(..))
import DependentPromoteRetainedTeleLib

-- Direct client-side promoted uses of imported constructors.
type LocalLT      = ('LTNat (S Z) :: Cmp (S Z) (S (S (S Z))))
type LocalLTA     = ('LTNatA (S Z) :: CmpA (S Z) (S (S (S Z))))
type LocalFramed  = ('Framed (S Z) ('VCons 'True ('VCons 'False 'VNil)) :: Framed (S (S Z)))
type LocalStepped = ('Stepped ('Lit (S Z)) :: StepResult ('Add ('Lit Z) ('Lit (S Z))))
type LocalIx      = ('MkIx Z @'MkTag 'MkQ :: Ix)
type LocalIxReq   = ('MkIxReq Z 'MkTag 'MkQ :: IxReq)
type LocalIxEq    = ('MkIxEq Z @'MkTag 'MkQ :: IxEq (S Z))

-- Imported promoted type synonyms and type-family reductions.
pExLT :: UnLT ExLT :~: Z
pExLT = Refl

pLocalLT :: UnLT LocalLT :~: S Z
pLocalLT = Refl

pExFramed :: UnFramed ExFramed :~: Z
pExFramed = Refl

pLocalFramed :: UnFramed LocalFramed :~: S Z
pLocalFramed = Refl

pExIx :: UnIx ExIx :~: S Z
pExIx = Refl

pLocalIx :: UnIx LocalIx :~: Z
pLocalIx = Refl

-- Local type family matching on imported promoted constructor with post-field equality.
type family ClientUnLT (c :: Cmp m n) :: Nat where
  ClientUnLT ('LTNat z) = S z

pClientUnLT :: ClientUnLT ExLT :~: S Z
pClientUnLT = Refl

-- Check kind compatibility of exported and local promoted values.
pSameLT :: ExLT :~: ('LTNat 'Z :: Cmp (S Z) (S (S Z)))
pSameLT = Refl

pSameLTA :: ExLTA :~: ('LTNatA 'Z :: CmpA (S Z) (S (S Z)))
pSameLTA = Refl

pSameStepped :: ExStepped :~: ('Stepped ('Lit (S (S Z))) :: StepResult ('Add ('Lit (S Z)) ('Lit (S Z))))
pSameStepped = Refl

pSameIxEq :: ExIxEq :~: ('MkIxEq (S Z) @'MkTag 'MkQ :: IxEq (S (S Z)))
pSameIxEq = Refl
