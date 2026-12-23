#!/usr/bin/env bash
# A named constant is a logical proof if its definition in the same module is a proof. GHC puts the
# proof in the place of the name. See Note [Named proofs] in GHC.Tc.Gen.App.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint)
failed=0

fail() {
    echo "$opt, $1: $2" >&2
    [[ $# == 2 ]] || head -n 20 "$3" >&2
    failed=1
}

# module NAME [IMPORT]: write a module with the logical extension. The body comes from stdin.
module() {
    { printf '{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}\nmodule %s where\nimport Even\n%s\n' "$1" "${2:-}"; cat; } > "$1.hs"
}

# accept NAME: compile the module NAME. Its constant result must be the expected number.
accept() {
    local name=$1 expected=$2 out
    module "$name"
    "$ghc" -"$opt" "${flags[@]}" -c "$name.hs" > "$name.log" 2>&1 || { fail "$name" 'does not compile' "$name.log"; return; }
    run "$name" "$name" "$expected"
}

run() { # LABEL MODULE EXPECTED
    local label=$1 out
    mkdir -p "main-$label"
    printf 'module Main (main) where\nimport %s (result)\nmain :: IO ()\nmain = print result\n' "$2" > "main-$label/Main.hs"
    "$ghc" -"$opt" "${flags[@]}" --make "main-$label/Main.hs" -o "run-$label" -odir . -hidir . -main-is Main > "main-$label.log" 2>&1 ||
        { fail "$label" 'does not link' "main-$label.log"; return; }
    out=$(timeout 30 "./run-$label") || { fail "$label" 'does not run'; return; }
    [[ $out == "$3" ]] || fail "$label" "prints $out"
}

# reject NAME TEXT: the module NAME must be a source error that contains TEXT.
reject() {
    local name=$1 status=0
    "$ghc" -"$opt" "${flags[@]}" -c "$name.hs" > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$name.log" || grep -Fq 'Core Lint errors' "$name.log"; then
        fail "$name" "exit $status, expected the source error GHC-89317" "$name.log"
    elif ! tr -s ' \n' ' ' < "$name.log" | grep -Fq "$2"; then
        fail "$name" "the message does not say: $2" "$name.log"
    fi
}

level() {
    cat > Even.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Even where
data Nat = Zero | Succ Nat
data Even (n :: Nat) where
  EZ :: Even Zero
  ES :: forall (n :: Nat). Even n -> Even (Succ (Succ n))
-- The depth of the proof shows that GHC passes the right proof.
half :: forall (n :: Nat). Even n %L -> Int
half p = depth p
depth :: forall (n :: Nat). Even n -> Int
depth EZ = 0
depth (ES p) = 1 + depth p
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Even.hs > even.log 2>&1 || { fail Even 'does not compile' even.log; return; }

    accept Constant 1 <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = ES EZ
result :: Int
result = half two
HASKELL
    # A proof can use other constants, in each order of definition, with parentheses.
    accept Chain 3 <<'HASKELL'
result :: Int
result = half (ES four)
four :: Even (Succ (Succ (Succ (Succ Zero))))
four = (ES (two))
two :: Even (Succ (Succ Zero))
two = ES EZ
HASKELL
    # Each proof of a chain has two uses. With the optimiser, GHC shares the copies again, so the
    # size of the program grows with the length of the chain and not with its square.
    if [[ $opt != O0 ]]; then
        local length terms=()
        for length in 10 20; do
            {
                printf 'type T0 = Zero\nt0 :: Even T0\nt0 = EZ\n'
                for ((i = 1; i <= length; i++)); do
                    printf 'type T%d = Succ (Succ T%d)\nt%d :: Even T%d\nt%d = ES t%d\nu%d, v%d :: Int\nu%d = half t%d\nv%d = half t%d + 1\n' \
                        "$i" $((i-1)) "$i" "$i" "$i" $((i-1)) "$i" "$i" "$i" "$i" "$i" "$i"
                done
            } | module "Long$length"
            "$ghc" -"$opt" "${flags[@]}" -ddump-simpl -ddump-to-file -c "Long$length.hs" > "Long$length.log" 2>&1 ||
                { fail "Long$length" 'does not compile' "Long$length.log"; return; }
            terms+=("$(sed -n 's/.*{terms: \([0-9,]*\),.*/\1/p' "Long$length.dump-simpl" | head -1 | tr -d ,)")
        done
        (( terms[1] < 3 * terms[0] )) || fail Long "10 proofs give ${terms[0]} terms, 20 proofs give ${terms[1]}"
    fi
    # The name stays an ordinary value.
    accept Both 2 <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = ES EZ
result :: Int
result = half two + depth two
HASKELL

    # An inlined function carries the proof to a client, also if the constant itself has no body there.
    local export pragma kind
    for kind in Plain Withheld Opaque; do
        export='Even2, two(..), f' pragma='{-# NOINLINE two #-}'
        [[ $kind == Withheld ]] && export='Even2, two, f'
        [[ $kind == Opaque ]] && pragma='{-# OPAQUE two #-}'
        cat > "A$kind.hs" <<HASKELL
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module A$kind ($export) where
import Even
type Even2 = Even (Succ (Succ Zero))
two :: Even (Succ (Succ Zero))
two = ES EZ
$pragma
f :: Int -> Int
f i = half two + i
{-# INLINE f #-}
HASKELL
        printf 'module M%s where\nimport A%s\nm :: Int -> Int\nm i = f (i + 1)\n{-# INLINE m #-}\n' "$kind" "$kind" > "M$kind.hs"
        printf 'module C%s where\nimport M%s\nresult :: Int\nresult = m 5\n{-# NOINLINE result #-}\n' "$kind" "$kind" > "C$kind.hs"
        local ok=1 m
        for m in A M C; do
            "$ghc" -"$opt" "${flags[@]}" -c "$m$kind.hs" > "$m$kind.log" 2>&1 || { fail "$m$kind" 'does not compile' "$m$kind.log"; ok=0; break; }
        done
        [[ $ok == 1 ]] && run "C$kind" "C$kind" 7
    done

    module Undefined <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = undefined
result :: Int
result = half two
HASKELL
    reject Undefined 'The definition of ‘two’ is not a proof'
    # The error is at the definition, and it names the use.
    grep -q 'Undefined.hs:6:7: error' Undefined.log || fail Undefined 'the error is not at the definition' Undefined.log
    tr -s ' \n' ' ' < Undefined.log | grep -Fq 'This use needs the proof: Undefined.hs:8:15' || fail Undefined 'the error does not name the use' Undefined.log
    # The bad part can be in a constant that the proof uses.
    module Deep <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = ES undefined
four :: Even (Succ (Succ (Succ (Succ Zero))))
four = ES two
result :: Int
result = half four
HASKELL
    reject Deep 'The definition of ‘two’ is not a proof'
    module Field <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = ES undefined
result :: Int
result = half two
HASKELL
    reject Field 'The definition of ‘two’ is not a proof'
    module Loop <<'HASKELL'
bad :: forall (n :: Nat). Even n
bad = bad
two :: Even (Succ (Succ Zero))
two = two
result :: Int
result = half two
HASKELL
    reject Loop '‘two’ uses itself'
    module Cycle <<'HASKELL'
one, two :: Even (Succ (Succ Zero))
one = two
two = one
result :: Int
result = half two
HASKELL
    reject Cycle 'uses itself'
    module Function <<'HASKELL'
make :: Int -> Even (Succ (Succ Zero))
make _ = ES EZ
two :: Even (Succ (Succ Zero))
two = make 3
result :: Int
result = half two
HASKELL
    reject Function 'The definition of ‘two’ is not a proof'
    module Other <<'HASKELL'
four :: Even (Succ (Succ (Succ (Succ Zero))))
four = ES (ES EZ)
two :: Even (Succ (Succ Zero))
two = ES EZ
result :: forall (n :: Nat). Even n -> Int
result p = half p
HASKELL
    reject Other 'a variable bound by a logical arrow'
    # The proof of another module needs a check there.
    module Source <<'HASKELL'
two :: Even (Succ (Succ Zero))
two = ES EZ
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Source.hs > Source.log 2>&1 || fail Source 'does not compile' Source.log
    module Import 'import Source' <<'HASKELL'
result :: Int
result = half two
HASKELL
    reject Import '‘two’ comes from module ‘Source’'
    # Each step doubles the proof. GHC must stop with an error and not run out of memory.
    {
        printf 'data Tree = Leaf | Node Tree Tree\n'
        printf 'data Full (t :: Tree) where\n  FLeaf :: Full Leaf\n  FNode :: forall (s :: Tree) (t :: Tree). Full s -> Full t -> Full (Node s t)\n'
        printf 'size :: forall (t :: Tree). Full t %%L -> Int\nsize _p = 1\n'
        printf 'type T0 = Leaf\np0 :: Full Leaf\np0 = FLeaf\n'
        for i in {1..24}; do printf 'type T%d = Node T%d T%d\np%d :: Full T%d\np%d = FNode p%d p%d\n' "$i" $((i-1)) $((i-1)) "$i" "$i" "$i" $((i-1)) $((i-1)); done
        printf 'result :: Int\nresult = size p24\n'
    } | module Large
    reject Large 'too large'
}

for opt in O0 O2; do
    mkdir "$opt"
    cd "$opt" || exit 1
    level
    cd ..
done
[[ $failed == 0 ]] && echo 'named proofs'
