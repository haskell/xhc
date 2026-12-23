#!/usr/bin/env bash
# Package p has functions with a logical argument. Package r exports them again, and package q uses them inside
# ordinary functions. The client has no logical extension and imports only r, or only q. GHC must handle its
# dependent and logical code as if the client imported p itself.
# See Note [Constructs of an interface that is already loaded] in GHC.Iface.Load.
set -uo pipefail

ghc=$1
libdir=$2
pkg=$(dirname "$ghc")/ghc-pkg
failed=0
ran=0

fail() {
    echo "$opt, $1" >&2
    [[ $# == 1 ]] || head -n 12 "$2" >&2
    failed=1
}

# package NAME DEPENDS MODULE...: compile and register the modules in the directory NAME.
package() {
    local name=$1 depends=$2 module
    shift 2
    for module in "$@"; do
        (cd "$name" && "$ghc" "${flags[@]}" -package-db ../db -this-unit-id "$name-1" -c "$module.hs") > "$name.log" 2>&1 ||
            { fail "package $name, $module: does not compile" "$name.log"; return 1; }
    done
    printf '%s\n' "name: $name" 'version: 1' "id: $name-1" "key: $name-1" 'exposed: True' "exposed-modules: $*" \
        "import-dirs: \"$PWD/$name\"" "depends: $depends" > "$name.conf"
    "$pkg" --package-db=db update --force "$name.conf" > "$name.register" 2>&1 ||
        { fail "package $name: does not register" "$name.register"; return 1; }
}

# client NAME EXPECTED: compile the client with -c and with --make, and run it. Do this with and without
# warnings: a check for a warning can load an interface, and this must not change the program.
client() {
    local source=$1 expected=$2 warnings mode out name
    for warnings in '' -w; do for mode in -c --make; do
        name=$source$warnings
        mkdir "$name$mode"
        cp "$source.hs" "$name$mode/Client.hs"
        printf 'module Main (main) where\nimport Client (result)\nmain :: IO ()\nmain = print result\n' > "$name$mode/Main.hs"
        # Another module of the session has loaded p before the client.
        printf 'module Before where\nimport Wrap\nbefore :: Client\nbefore a _z i = i\n' > "$name$mode/Before.hs"
        if (cd "$name$mode" && if [[ $mode == -c ]]; then "$ghc" "${all[@]}" $warnings -c Client.hs; else "$ghc" "${all[@]}" $warnings -j1 --make Before.hs Client.hs; fi) > "$name$mode.log" 2>&1; then
            (cd "$name$mode" && "$ghc" "${all[@]}" -c Main.hs && "$ghc" "${all[@]}" Main.o Client.o ../p/*.o ../q/*.o -o run) > "$name$mode.link" 2>&1 ||
                { fail "$name, $mode: does not link" "$name$mode.link"; continue; }
            out=$(timeout 30 "$name$mode/run")
            if [[ $out == "$expected" ]]; then ran=$((ran + 1)); else fail "$name, $mode: prints '$out'"; fi
        else
            fail "$name, $mode: does not compile" "$name$mode.log"
        fi
    done; done
}

for opt in O0 O1 O2; do
    mkdir -p "$opt"/{p,q,r}
    cd "$opt" || exit 1
    flags=(-B"$libdir" -v0 -"$opt" -package-env - -no-user-package-db -fdiagnostics-color=never)
    # A package database needs no libraries here, because the client gets the objects by name.
    all=("${flags[@]}" -package-db "$PWD/db" -package p -package q -package r)
    "$pkg" init db > /dev/null
    cat > p/One.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}
module One where
import Data.Type.Equality
data One = It
reuse :: foreach (a %L :: One) -> (a :~: It) %L -> a :~: It
reuse _ eq = eq
HASKELL
    cat > p/Wrap.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, TypeOperators #-}
module Wrap where
import Data.Type.Equality
import One
only :: foreach (u :: One) -> u :~: It
only It = Refl
{-# NOINLINE only #-}
wrap :: foreach (a %L :: One) (q :: a :~: It) -> Int -> Int
wrap a q i = case q of Refl -> case reuse a Refl of Refl -> i + 1
{-# INLINE [0] wrap #-}
type Client = foreach (a %L :: One) (z :: a :~: a) -> Int -> Int
HASKELL
    printf '%s\n' 'module Re (module One, module Wrap, module Data.Type.Equality) where' 'import One' 'import Wrap' 'import Data.Type.Equality' > r/Re.hs
    # These functions have ordinary types. The client gets the logical code by inlining.
    cat > q/Plain.hs <<'HASKELL'
module Plain where
import One
import Wrap
viaUnfolding :: Int -> Int
viaUnfolding i = wrap It (only It) (i * 2)
{-# INLINE viaUnfolding #-}
class Step a where step :: a -> Int -> Int
instance Step Bool where
  step b i = if b then wrap It (only It) i else i
  {-# INLINE step #-}
HASKELL
    if package p '' One Wrap && package r p-1 Re && package q p-1 Plain; then
        cat > Reexport.hs <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs #-}
module Client (result) where
import Re
client :: Client
client a _z i = wrap a (only a) i
{-# NOINLINE client #-}
result :: Int
result = client It Refl 5
HASKELL
        client Reexport 6
        cat > Unfolding.hs <<'HASKELL'
module Client (result) where
import Plain (viaUnfolding)
twice :: Int -> Int
twice i = if i > 3 then viaUnfolding i else viaUnfolding (i + 1)
{-# NOINLINE twice #-}
result :: Int
result = twice 5
HASKELL
        client Unfolding 11
        cat > Instance.hs <<'HASKELL'
module Client (result) where
import Plain (Step (..))
steps :: Bool -> Int -> Int
steps b i = step b (step (not b) i)
{-# NOINLINE steps #-}
result :: Int
result = steps True 5
HASKELL
        client Instance 6
        # No evidence for a :~: It. This must be a source error, as with a direct import of p.
        for import in Re $'One\nimport Wrap\nimport Data.Type.Equality'; do
            printf '%s\n' '{-# LANGUAGE DataKinds, GADTs #-}' 'module False where' "import $import" 'false :: Client' \
                'false a _z i = case reuse a Refl of Refl -> i' > False.hs
            status=0
            "$ghc" "${all[@]}" -c False.hs > false.log 2>&1 || status=$?
            if [[ $status != 1 ]] || grep -q 'Core Lint\|panic' false.log; then fail "a false proof through ${import%%$'\n'*}: exit $status" false.log; fi
        done
    fi
    cd ..
done
# Three clients, with and without warnings, two modes, three levels.
[[ $failed != 0 || $ran == 36 ]] || { echo "only $ran of 36 programs ran" >&2; exit 1; }
[[ $failed == 0 ]] && echo 'logical code from another package'
