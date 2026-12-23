#!/usr/bin/env bash
# The result of a TOTAL definition can get a logical certificate. Then a client can use it as
# a logical argument. A match on a TOTAL proof also counts as evidence, because GHC erases the
# proof. So a definition that never ends must not be TOTAL.
#
# The definitions here never end, but no function is recursive by itself: a class hides the
# recursion of a datatype. With a TOTAL pragma they are a source error. Without the pragma they
# compile, but they get no certificate, and a match on them does not succeed.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -package-env - -no-user-package-db -fdiagnostics-color=never -fwrite-totality)
provider='{-# LANGUAGE AllowAmbiguousTypes, ConstraintKinds, DataKinds, DependentTypes, FlexibleContexts, FlexibleInstances, GADTs #-}
{-# LANGUAGE ImpredicativeTypes, LogicalTypes, MultiParamTypeClasses, RankNTypes, TypeOperators, UndecidableInstances #-}'

# client accept|refuse PROVIDER
client() {
    local status=0
    printf '%s\n' '{-# LANGUAGE DependentTypes, LogicalTypes #-}' "module Client$2 where" 'import Nat' "import $2 (value)" \
        'client :: Int' 'client = toInt value' > "Client$2.hs"
    "$ghc" -"$opt" "${flags[@]}" -c "Client$2.hs" > client.log 2>&1 || status=$?
    case $1:$status in
        accept:0) return ;;
        refuse:1) ! grep -Fq '[GHC-89317]' client.log || return 0 ;;
    esac
    echo "$opt, $2: expected $1, got exit $status" >&2
    head -n 20 client.log >&2
    exit 1
}

# attack NAME: the module from stdin has TOTAL pragmas that GHC must refuse. Leave the module
# without the pragmas, so that the next steps can use it.
attack() {
    local status=0
    { echo "$provider"; cat; } > "$1.hs"
    "$ghc" -"$opt" "${flags[@]}" -c "$1.hs" > "$1.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-92844]' "$1.log"; then
        echo "$opt, $1: expected the source error GHC-92844, got exit $status" >&2
        head -n 20 "$1.log" >&2
        exit 1
    fi
    grep -v '^{-# TOTAL' "$1.hs" > "$1.plain"
    mv "$1.plain" "$1.hs"
    "$ghc" -"$opt" "${flags[@]}" -c "$1.hs"
}

for opt in O0 O2; do
    mkdir "$opt"
    cd "$opt"
    cat > Nat.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Nat where
data Nat = Zero | Succ Nat
toInt :: Nat %L -> Int
toInt n = case n of { Zero -> 0; Succ _ -> 1 }
{-# NOINLINE toInt #-}
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Nat.hs
    # GHC follows the helper second, so value gets a certificate.
    { echo "$provider"; cat <<'HASKELL'; } > Honest.hs
module Honest (value (..)) where
import Nat
{-# TOTAL second #-}
{-# NOINLINE second #-}
second :: a -> Nat -> Nat
second _ n = n
{-# TOTAL value #-}
value :: Nat
value = second True (Succ Zero)
{-# NOINLINE value #-}
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Honest.hs
    # No function is recursive. K and T refer to each other.
    attack Mutual <<'HASKELL'
module Mutual (value (..)) where
import Nat
class K a where k :: a -> T
data T = C (forall a. K a => a -> Nat)
instance K T where k t = t
{-# TOTAL apply #-}
{-# NOINLINE apply #-}
apply :: K a => a -> Nat
apply x = case k x of C g -> g x
{-# TOTAL value #-}
value :: Nat
value = apply (C apply)
{-# NOINLINE value #-}
HASKELL
    # The class is a parameter of T, and loop is recursive.
    attack Parameter <<'HASKELL'
module Parameter (value (..)) where
import Data.Kind (Constraint, Type)
import Nat
data T (c :: Type -> Constraint) = C (forall a. c a => a -> T c)
class Into a where into :: a -> T Into
instance Into (T Into) where into t = t
{-# TOTAL loop #-}
loop :: T Into -> Nat
loop (C f) = loop (f (C f))
{-# TOTAL value #-}
value :: Nat
value = loop (C into)
{-# NOINLINE value #-}
HASKELL
    client accept Honest
    client refuse Mutual
    client refuse Parameter
    # A false lemma for each b. Its client matches on it and then uses the equality as evidence.
    attack AnyTrue <<'HASKELL'
module AnyTrue where
import Data.Type.Equality
class K (b :: Bool) a where k :: a -> T b
data T (b :: Bool) = C (forall a. K b a => a -> b :~: True)
instance K b (T b) where k t = t
{-# TOTAL f #-}
f :: forall b a. K b a => a -> b :~: True
f x = case k @b x of C f' -> f' x
{-# NOINLINE f #-}
{-# TOTAL bad #-}
bad :: forall b. b :~: True
bad = f @b (C (f @b))
{-# NOINLINE bad #-}
HASKELL
    cat > Reuse.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical, TypeOperators #-}
module Reuse where
import Data.Type.Equality
reuse :: foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
reuse _ eq = eq
HASKELL
    cat > Main.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Main (main) where
import Data.Type.Equality
import AnyTrue
import Reuse
client :: foreach (a %L :: Bool) (z :: a :~: a) -> Int -> Int
client a _z i = case bad @a of Refl -> case reuse a Refl of Refl -> i + 1
{-# NOINLINE client #-}
main :: IO ()
main = print (client False Refl 5)
HASKELL
    "$ghc" -"$opt" "${flags[@]}" --make Main.hs -o false > main.log 2>&1 || { head -n 20 main.log >&2; exit 1; }
    # The lemma never ends, so the program prints nothing. It can stop with <<loop>> or run on.
    if timeout 5 ./false > false.out 2> /dev/null || [[ -s false.out ]]; then
        echo "$opt: the match on a lemma that never ends has succeeded" >&2
        exit 1
    fi
    # A value of Void that never ends, from Type :: Type alone. No function and no datatype is recursive.
    # The check of a logical argument does not read a verdict, so it refuses each use as a proof.
    cat > Paradox.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, TypeFamilies, UndecidableInstances #-}
module Paradox where
import Data.Kind (Type)
import Data.Void (Void)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

type Pow x = x %U -> Type
type Alg x = (Pow x %U -> Type) %U -> x

data K = MkK (forall (x :: Type) -> @U (Alg x %U -> Pow x %U -> Type))
type App :: forall (x :: Type) -> K %U -> Alg x %U -> Pow x %U -> Type
type family App x k f p where
  forall x (g :: forall (z :: Type) -> @U (Alg z %U -> Pow z %U -> Type)) (f :: Alg x) (p :: Pow x). App x (MkK g) f p = g x f p
type Pre :: forall (x :: Type) -> Alg x %U -> Pow x %U -> K %U -> Type
type family Pre x f p y where
  Pre x f p y = p (f (App x y f))
type Tau :: (Pow K %U -> Type) %U -> K
type family Tau t where
  Tau t = MkK (\x f p -> t (Pre x f p))
newtype Om (p :: Pow K) = Om (forall (x :: K) -> App K x Tau p -> p x)
type OmF :: Pow K %U -> Type
type family OmF p where OmF p = Om p
type Omega = Tau OmF
newtype Del (y :: K) = Del ((forall (p :: Pow K) -> App K y Tau p -> p (Tau (App K y Tau))) -> Void)
type DelF :: Pow K
type family DelF y where DelF y = Del y
{-# NOINLINE unDel #-}
unDel :: forall (y :: K). Del y -> (forall (p :: Pow K) -> App K y Tau p -> p (Tau (App K y Tau))) -> Void
unDel (Del h) = h
{-# NOINLINE lem0 #-}
lem0 :: forall (p :: Pow K) -> Om p -> p Omega
lem0 p (Om h1) = h1 Omega (Om (\x s -> h1 (Tau (App K x Tau)) s))
{-# NOINLINE step #-}
step :: Om DelF
step = Om (\x h2 -> Del (\h3 -> unDel (h3 DelF h2) (\p s -> h3 (Pre K Tau p) s)))
{-# NOINLINE bad #-}
bad :: Void
bad = unDel (lem0 DelF step) (\p s -> lem0 (Pre K Tau p) s)
HASKELL
    cat > IsTrue.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, EmptyCase, GADTs, LogicalTypes #-}
module IsTrue where
import Paradox
data IsTrue (b :: Bool) where IsTrue :: IsTrue True
need :: forall (b :: Bool). IsTrue b %L -> Int
need p = case p of IsTrue -> 1
wrong :: IsTrue False
wrong = case bad of {}
{-# NOINLINE wrong #-}
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Paradox.hs
    "$ghc" -"$opt" "${flags[@]}" -c IsTrue.hs
    while IFS='|' read -r name code definition; do
        printf '{-# LANGUAGE DependentTypes, EmptyCase, GADTs, LogicalTypes #-}\nmodule %s where\nimport Data.Type.Equality\nimport IsTrue\nimport Paradox\n%b\n' \
            "$name" "$definition" > "$name.hs"
        if "$ghc" -"$opt" "${flags[@]}" -c "$name.hs" > "$name.log" 2>&1; then echo "$opt: GHC accepts $name" >&2; exit 1; fi
        grep -Fq "[$code]" "$name.log" || { echo "$opt, $name: expected $code" >&2; head -n 20 "$name.log" >&2; exit 1; }
    done <<'ROWS'
ParadoxLemma|GHC-77138|false :: %L True :~: False\nfalse = case bad of {}
ParadoxConstant|GHC-89317|x :: Int\nx = need wrong
ParadoxArgument|GHC-89317|x :: Int\nx = need (case bad of {} :: IsTrue False)
ROWS
    cd ..
done
echo "no certificate for a value that never ends"
