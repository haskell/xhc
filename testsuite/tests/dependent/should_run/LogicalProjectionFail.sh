#!/usr/bin/env bash
# Programs that get a type constructor back from a type, and so make a false proof without recursion.
# The totality checker refuses them. Without the TOTAL pragmas they compile, and GHC must not take their
# result as a logical proof: not as an operand, and not as a definition in a module with the Logical
# extension.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)
failed=0

# use EXPECTED-CODE MODULE: compile the module. EXPECTED-CODE is ok or the code of a source error.
use() {
    local status=0
    "$ghc" -"$opt" "${flags[@]}" -c "$2.hs" > "$2.log" 2>&1 || status=$?
    if [[ $1 == ok && $status == 0 ]]; then return; fi
    if [[ $1 != ok && $status == 1 ]] && grep -Fq "[$1]" "$2.log" && ! grep -Fq 'Core Lint errors' "$2.log"; then return; fi
    echo "$opt, $2: expected $1, got exit $status" >&2
    head -n 12 "$2.log" >&2
    failed=1
}

# attack NAME: the program from stdin defines bad :: False :~: True.
attack() {
    {
        printf '%s\n' '{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, FlexibleContexts, GADTs, ImpredicativeTypes, LogicalTypes #-}' \
            '{-# LANGUAGE RankNTypes, TypeFamilies, TypeOperators, UndecidableInstances #-}' "module $1 where" \
            'import Data.Kind (Type)' 'import Data.Type.Equality' 'type Falso = False :~: True'
        cat
    } > "$1.hs"
    use GHC-92844 "$1"
    sed -i '/^{-# TOTAL /d' "$1.hs"
    use ok "$1"
    printf '%s\n' '{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}' "module Operand$1 where" \
        'import Data.Type.Equality' 'import Reuse' "import $1" 'client :: False :~: True' 'client = reuse False bad' > "Operand$1.hs"
    use GHC-89317 "Operand$1"
    printf '%s\n' '{-# LANGUAGE DependentTypes, Logical, TypeOperators #-}' "module Definition$1 where" \
        'import Data.Type.Equality' "import $1 (bad (..))" 'again :: False :~: True' 'again = bad' > "Definition$1.hs"
    use GHC-77138 "Definition$1"
}

for opt in O0 O2; do
    mkdir "$opt"
    cd "$opt" || exit 1
    cat > Reuse.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical, TypeOperators #-}
module Reuse where
import Data.Type.Equality
reuse :: foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
reuse _ eq = eq
HASKELL
    use ok Reuse
    # Controls: a true proof in the same two places.
    cat > OperandTrue.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module OperandTrue where
import Data.Type.Equality
import Reuse
client :: True :~: True
client = reuse True Refl
HASKELL
    use ok OperandTrue
    cat > DefinitionTrue.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical, TypeOperators #-}
module DefinitionTrue where
import Data.Type.Equality
again :: True :~: True
again = Refl
HASKELL
    use ok DefinitionTrue
    # The type constructor comes from an equality that a Church encoding carries.
    attack Church <<'HASKELL'
newtype N a = MkN ((forall r. (forall (t :: Type -> Type). a :~: t () -> t a -> r) -> r) -> Falso)
{-# TOTAL notR #-}
{-# NOINLINE notR #-}
notR :: (forall r. (forall (t :: Type -> Type). N () :~: t () -> t (N ()) -> r) -> r) -> Falso
notR r = r (\eq n -> case eq of Refl -> case n of MkN k -> k r)
{-# TOTAL bad #-}
bad :: Falso
bad = notR (\k -> k Refl (MkN notR))
HASKELL
    # A closed family takes the type application apart.
    attack Family <<'HASKELL'
type family Arg (a :: Type) (b :: Type) :: Type where Arg (t x) b = t b
newtype N a = MkN (Arg a a -> Falso)
{-# TOTAL w #-}
{-# NOINLINE w #-}
w :: N (N ()) -> Falso
w x = case x of MkN f -> f x
{-# TOTAL bad #-}
bad :: Falso
bad = w (MkN w)
HASKELL
    # A closed family takes the type constructor out of a datatype.
    attack Stored <<'HASKELL'
data D (g :: Type -> Type)
type family Arg (a :: Type) (b :: Type) :: Type where Arg (D g) b = g b
newtype N a = MkN (Arg a a -> Falso)
{-# TOTAL w #-}
{-# NOINLINE w #-}
w :: N (D N) -> Falso
w x = case x of MkN f -> f x
{-# TOTAL bad #-}
bad :: Falso
bad = w (MkN w)
HASKELL
    # The equality and the field are in two datatypes.
    attack TwoTypes <<'HASKELL'
data Ev a t where Ev :: Ev (t ()) t
data R a = forall (t :: Type -> Type). MkR (Both a t)
data Both a t = Both (Ev a t) (t a)
data N a = MkN (R a -> Falso)
{-# TOTAL notR #-}
{-# NOINLINE notR #-}
notR :: R (N ()) -> Falso
notR r = case r of MkR (Both Ev (MkN n)) -> n r
{-# TOTAL bad #-}
bad :: Falso
bad = notR (MkR (Both Ev (MkN notR)))
HASKELL
    # A polymorphic function has the type constructor, and its argument has the equality.
    attack Polymorphic <<'HASKELL'
newtype N a = MkN (forall (t :: Type -> Type). a :~: t () -> t a -> Falso)
{-# TOTAL w #-}
{-# NOINLINE w #-}
w :: forall (t :: Type -> Type). N () :~: t () -> t (N ()) -> Falso
w Refl n = case n of MkN k -> k Refl n
{-# TOTAL bad #-}
bad :: Falso
bad = w Refl (MkN w)
HASKELL
    # Two projections: first a value of a data kind, then the type constructor in it.
    attack DataKind <<'HASKELL'
data Box = B (Type -> Type)
data D (b :: Box)
{-# TOTAL unD #-}
unD :: D b :~: D c -> b :~: c
unD Refl = Refl
{-# TOTAL unB #-}
unB :: 'B f :~: 'B g -> f a -> g a
unB Refl x = x
data R a = forall (t :: Type -> Type). MkR (a :~: D ('B t)) (t a)
data N a = MkN (R a -> Falso)
{-# TOTAL notR #-}
{-# NOINLINE notR #-}
notR :: R (D ('B N)) -> Falso
notR r = case r of MkR e n -> case unB (unD (sym' e)) n of MkN k -> k r
{-# TOTAL sym' #-}
sym' :: a :~: b -> b :~: a
sym' Refl = Refl
{-# TOTAL bad #-}
bad :: Falso
bad = notR (MkR Refl (MkN notR))
HASKELL
    # A value of the data kind Box holds a type constructor, and the family opens it. The proof needs
    # B t ~ B Maybe from P (B t) ~ P (B Maybe). The type checker accepts this program, and there is no
    # source error for this step yet. So Core Lint must refuse it.
    cat > Boxed.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, TypeFamilies, TypeOperators #-}
module Boxed where
import Data.Kind (Type)
import Data.Type.Equality
import Reuse
data Box = B (Type -> Type)
data P (x :: Box) = MkP
type family IsMaybe (x :: Box) :: Bool where
  IsMaybe ('B Maybe) = 'True
  IsMaybe x = 'False
opened :: forall (t :: Type -> Type). foreach (b %L :: Bool) (r :: IsMaybe ('B t) :~: b) (q :: P ('B t) :~: P ('B Maybe)) -> b :~: True
opened b r q = case q of Refl -> case r of Refl -> reuse b Refl
HASKELL
    if "$ghc" -"$opt" "${flags[@]}" -c Boxed.hs > Boxed.log 2>&1 || ! grep -Fq 'Logical argument requires a finite constructor value' Boxed.log; then
        echo "$opt, Boxed: Core Lint did not refuse the proof" >&2
        head -n 12 Boxed.log >&2
        failed=1
    fi
    cd ..
done
[[ $failed == 0 ]] && echo 'refused'
