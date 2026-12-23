#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
provider=LogicalIndexedPremiseProvider
client=LogicalIndexedPremise
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)
printf '%s\n' '(11,10)' '(11,11)' '(0,3)' 10 '(True,True)' '(True,True)' 11000 > expected

# A rejection must be a source error. A Core Lint failure is a compiler bug.
reject() {
    local name=$1 code=$2 status=0
    shift 2
    {
        printf '{-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes, MagicHash, ScopedTypeVariables #-}\n'
        printf 'module Reject where\nimport Data.Coerce (coerce)\nimport Data.Kind (Type)\nimport Unsafe.Coerce (unsafeCoerce)\n'
        printf 'import LogicalIndexedPremiseProvider\n'
        printf 'type Use a = MArr (Succ Zero) a %%1 -> (Ur a, MArr (Succ Zero) a)\n'
        cat
    } > "$name.hs"
    "$ghc" "${flags[@]}" -"$opt" "$@" -i -i../interfaces -c "$name.hs" > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$name.log" || grep -Fq 'Core Lint errors' "$name.log"; then
        head -n 60 "$name.log" >&2
        printf 'Expected the source error %s for %s at %s, got exit %s\n' "$code" "$name" "$opt" "$status" >&2
        return 1
    fi
}

for opt in O0 O2; do
    mkdir -p "$opt"/{provider,client,interfaces}
    (
        cd "$opt/provider"
        cp "$root/$provider.hs" .
        "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -fomit-interface-pragmas \
            -hidir ../interfaces -odir ../interfaces -c "$provider.hs"
        rm "$provider.hs"
    )
    (
        cd "$opt/client"
        cp "$root/$client.hs" .
        # At -O2 full laziness moves a proof out of a recursive function.
        "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -i -i../interfaces -c "$client.hs"
        "$ghc" "${flags[@]}" "$client.o" "../interfaces/$provider.o" -rtsopts -o main
        timeout 30 ./main +RTS -M1G -RTS

        # The same client reads the unfoldings of a provider that exposes them.
        mkdir exposed
        cp "$root/$provider.hs" "$root/$client.hs" exposed/
        (
            cd exposed
            "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -fexpose-all-unfoldings -c "$provider.hs"
            "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -c "$client.hs"
            "$ghc" "${flags[@]}" "$client.o" "$provider.o" -rtsopts -o main
            timeout 30 ./main +RTS -M1G -RTS | cmp - "$root/expected"
        )

        reject undefined-proof GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt undefined (UnsafeIdx 5#) m
HASKELL
        reject looping-proof GHC-89317 <<'HASKELL'
loop :: forall k n. Lt (Succ k) (Succ n)
loop = loop

bad :: Use a
bad m = readAt loop (UnsafeIdx 5#) m
HASKELL
        reject local-loop GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt (let p = p in p) (UnsafeIdx 5#) m
HASKELL
        reject programmatic-proof GHC-89317 <<'HASKELL'
bad :: forall k n a. Lt k n -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)
bad p i m = readAt p i m
HASKELL
        reject matched-field GHC-89317 <<'HASKELL'
bad :: forall k n a. Lt (Succ k) (Succ n) -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)
bad p i m = case p of LtSucc q -> readAt q i m
HASKELL
        reject partial-field GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt (LtSucc undefined) (UnsafeIdx 5#) m
HASKELL
        reject programmatic-field GHC-89317 <<'HASKELL'
bad :: forall k n a. Lt k n -> Idx (Succ k) -> MArr (Succ n) a %1 -> (Ur a, MArr (Succ n) a)
bad p i m = readAt (LtSucc p) i m
HASKELL
        reject imported-bottom GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt badProof (UnsafeIdx 5#) m
HASKELL
        reject coerced-proof GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt (unsafeCoerce ()) (UnsafeIdx 5#) m
HASKELL
        reject coerced-field GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt (LtSucc (unsafeCoerce LtZero)) (UnsafeIdx 5#) m
HASKELL
        reject bound-undefined GHC-89317 <<'HASKELL'
bad :: Use a
bad m = let p = undefined in readAt p (UnsafeIdx 5#) m
HASKELL
        reject call-result GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt (id LtZero) (UnsafeIdx 0#) m
HASKELL
        reject partial-constructor GHC-89317 <<'HASKELL'
bad :: Use a
bad m = readAt LtSucc (UnsafeIdx 5#) m
HASKELL
        reject deferred GHC-89317 -fdefer-type-errors <<'HASKELL'
bad :: Use a
bad m = readAt LtZero (UnsafeIdx 5# :: Idx (Succ Zero)) m
HASKELL

        # The indirect calls.
        reject dollar GHC-83865 <<'HASKELL'
bad :: Bool
bad = ignoreProof $ undefined
HASKELL
        reject alias GHC-89317 <<'HASKELL'
bad :: Bool
bad = let { g :: Lt Zero (Succ Zero) %L -> Bool; g = ignoreProof } in g undefined
HASKELL
        reject lambda GHC-89317 <<'HASKELL'
bad :: Use a
bad m = (\p -> readAt p) undefined (UnsafeIdx 5#) m
HASKELL
        reject case-alias GHC-89317 <<'HASKELL'
g :: Lt Zero (Succ Zero) %L -> Bool
g p = ignoreProof p

bad :: Bool
bad = case g of h -> h undefined
HASKELL
        reject mapped GHC-83865 <<'HASKELL'
bad :: [Bool]
bad = map ignoreProof [undefined]
HASKELL
        reject changed-mode GHC-18872 <<'HASKELL'
g :: Lt Zero (Succ Zero) %L -> Bool
g p = ignoreProof p

bad :: Bool
bad = (coerce g :: Lt Zero (Succ Zero) -> Bool) undefined
HASKELL

        # A finite proof of another proposition.
        reject wrong-index GHC-83865 <<'HASKELL'
bad :: Use a
bad m = readAt (LtSucc LtZero) (UnsafeIdx 1#) m
HASKELL
        reject wrong-signed-index GHC-89317 <<'HASKELL'
g :: Lt Zero (Succ Zero) %L -> Bool
g p = ignoreProof p

bad :: Bool
bad = g (LtSucc LtZero)
HASKELL
        reject wrong-variable GHC-89317 <<'HASKELL'
g :: Lt Zero (Succ Zero) %L -> Bool
g p = ignoreProof p

bad :: forall k n. Lt k n %L -> Bool
bad p = g p
HASKELL

        # The proof needs an equality from the context. The source check
        # does not trust one, whatever its origin.
        reject given-constraint GHC-89317 <<'HASKELL'
bad :: forall k a. (k ~ Zero) => Idx k -> Use a
bad i m = readAt (LtZero :: Lt k (Succ Zero)) i m
HASKELL
        # Here the caller fixes k, so the proof itself needs the equality. Compare
        # givenIndexFirst in the provider, where the proof fixes k.
        reject given-index-first GHC-89317 <<'HASKELL'
bad :: forall k. (k ~ Zero) => Idx k -> Bool
bad i = indexFirst @k i LtZero
HASKELL
        reject given-proof-first GHC-89317 <<'HASKELL'
bad :: forall k. (k ~ Zero) => Idx k -> Bool
bad i = proofFirst @k LtZero i
HASKELL

        # The proof fixes k to Zero and contradicts the assumption.
        reject false-index-first GHC-83865 <<'HASKELL'
bad :: forall k. (k ~ Succ Zero) => Idx k -> Bool
bad i = indexFirst i LtZero
HASKELL
        reject false-proof-first GHC-83865 <<'HASKELL'
bad :: forall k. (k ~ Succ Zero) => Idx k -> Bool
bad i = proofFirst LtZero i
HASKELL

        # readGiven takes the equality from its caller. If a caller defers a
        # false equality, the program must stop before it reads the array.
        {
            printf '{-# LANGUAGE DependentTypes, MagicHash #-}\nmodule Main (main) where\n'
            printf 'import LogicalIndexedPremiseProvider\nmain :: IO ()\n'
            printf 'main = case readGiven (UnsafeIdx 1# :: Idx (Succ Zero)) (newArr ()) of (Ur x, _) -> print x\n'
        } > FalseGiven.hs
        "$ghc" "${flags[@]}" -"$opt" -w -fdefer-type-errors -i -i../interfaces -c FalseGiven.hs
        "$ghc" "${flags[@]}" FalseGiven.o "../interfaces/$provider.o" -rtsopts -o false-given
        if timeout 30 ./false-given +RTS -M1G -RTS > false-given.out 2> false-given.err ||
            [[ -s false-given.out ]] || ! grep -Fq '(deferred type error)' false-given.err; then
            cat false-given.out false-given.err >&2
            echo "A false equality reached the array at $opt" >&2
            exit 1
        fi

        # The datatypes that the premise refuses.
        refuse() { reject "$1" GHC-89317; }
        refuse constrained-constructor <<'HASKELL'
data P (n :: Nat) where P :: forall (n :: Nat). (Zero ~ n) => P n
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse class-constructor <<'HASKELL'
data P (n :: Nat) where P :: forall (n :: Nat). Show (Idx n) => P n
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse type-parameter <<'HASKELL'
data P a (n :: Nat) where P :: forall a (n :: Nat). a -> P a (Succ n)
bad :: forall a n. P a n %L -> Int
bad _proof = 0
HASKELL
        refuse existential-index <<'HASKELL'
data Le (a :: Nat) (c :: Nat) where
  Trans :: forall (a :: Nat) (b :: Nat) (c :: Nat). Lt a b -> Lt b c -> Le a c
bad :: forall a c. Le a c %L -> Int
bad _proof = 0
HASKELL
        refuse existential-type <<'HASKELL'
data P (n :: Nat) where P :: forall a (n :: Nat). a -> P (Succ n)
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse function-field <<'HASKELL'
data P (n :: Nat) where P :: forall (n :: Nat). (Lt n n -> Int) -> P (Succ n)
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse negative <<'HASKELL'
data P (n :: Nat) where P :: forall (n :: Nat). (P n -> Int) -> P (Succ n)
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse nested-refusal <<'HASKELL'
data Q (n :: Nat) where Q :: forall (n :: Nat). (Int -> Int) -> Q n
data P (n :: Nat) where P :: forall (n :: Nat). Q n -> P (Succ n)
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse trusted <<'HASKELL'
{-# TRUSTED P #-}
data P (n :: Nat) where P :: forall (n :: Nat). P (Succ n)
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse newtype <<'HASKELL'
newtype P (n :: Nat) = P (Lt n (Succ n))
bad :: forall n. P n %L -> Int
bad _proof = 0
HASKELL
        refuse family-index <<'HASKELL'
plus :: Nat -> Nat -> Nat
plus Zero n = n
plus (Succ k) n = Succ (plus k n)
bad :: forall k n. Lt k (Succ (plus k n)) %L -> Int
bad _proof = 0
HASKELL
        refuse variable-head <<'HASKELL'
bad :: forall (p :: Nat -> Nat -> Type) k n. p k n %L -> Int
bad _proof = 0
HASKELL
        reject linear-proof GHC-89317 <<'HASKELL'
bad :: forall k n. Lt k n %1 %L -> Int
bad _proof = 0
HASKELL
    )
done
