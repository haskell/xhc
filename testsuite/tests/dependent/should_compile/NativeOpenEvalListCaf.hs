{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
module NativeOpenEvalListCaf where

import Data.Type.Equality ((:~:) (Refl))

-- Regression test for top-level 0-ary CAFs containing nested list literals
-- evaluated under -O2 (where dsExplicitList emits GHC.Internal.Base.build).
-- Must reduce well within the default -freduction-depth budget.
data Nat = Z | S Nat

data Ty = TCon Nat [Ty]

data Ctor = MkCtor [Ty] Ty

data Decl = MkDecl Nat [Ctor]

data Sig = MkSig [Decl]

sigCaf :: Sig
sigCaf =
  MkSig
    [ MkDecl Z
        [ MkCtor [] (TCon Z [])
        , MkCtor [TCon Z []] (TCon Z [])
        ]
    , MkDecl (S Z)
        [ MkCtor [] (TCon (S Z) [])
        , MkCtor [TCon Z [], TCon (S Z) []] (TCon (S Z) [TCon Z []])
        ]
    ]

type ExpectedSig =
  'MkSig
    '[ 'MkDecl 'Z
         '[ 'MkCtor '[] ('TCon 'Z '[])
          , 'MkCtor '[ 'TCon 'Z '[] ] ('TCon 'Z '[])
          ]
     , 'MkDecl ('S 'Z)
         '[ 'MkCtor '[] ('TCon ('S 'Z) '[])
          , 'MkCtor '[ 'TCon 'Z '[], 'TCon ('S 'Z) '[] ] ('TCon ('S 'Z) '[ 'TCon 'Z '[] ])
          ]
     ]

checkSigCaf :: sigCaf :~: ExpectedSig
checkSigCaf = Refl

wrapLists :: Nat -> [[Nat]]
wrapLists n = [[], [n], [n, S n]]

checkWrapLists :: foreach (n :: Nat) -> wrapLists n :~: '[ '[], '[n], '[n, 'S n] ]
checkWrapLists _ = Refl

data Vec (n :: Nat) where
  VNil  :: Vec 'Z
  VCons :: Nat -> Vec n -> Vec ('S n)

oneVecForall :: forall (n :: Nat). Vec n -> [Vec n]
oneVecForall x = [x]

checkOneVecForall :: oneVecForall 'VNil :~: '[ 'VNil ]
checkOneVecForall = Refl
