#!/usr/bin/env bash
set -euo pipefail
new=("$1" "-B$2")
flags=(-v0 -package-env - -i -i. -O0 -dcore-lint -dstg-lint -fomit-interface-pragmas
       -fno-write-if-simplified-core -outputdir .)
out=$(mktemp -d)
trap 'rm -rf -- "$out"' EXIT

# Each shape uses a #402 order, which needs DependentTypes.
cat >"$out/header" <<'SOURCE'
{-# LANGUAGE GADTs, DependentTypes #-}
module Provider where

SOURCE

cat >"$out/LEADING" <<'SOURCE'
data T where
    C :: forall a -> Eq a => forall {b} c. Show c => a -> !(b, c) -> T
SOURCE

cat >"$out/EXISTENTIAL" <<'SOURCE'
data T where
    C :: forall a. Int -> Eq a => a -> T
SOURCE

cat >"$out/FIELDLESS" <<'SOURCE'
data T a b where
    C :: forall a. Eq a => forall b. T a b
SOURCE

cat >"$out/CONTROL" <<'SOURCE'
data Tag a where
    Tag :: forall a -> Tag a

data Interior a where
    Interior :: forall a. Tag a -> (a ~ Int) => Tag a -> Interior a

data T where
    C :: Int -> forall {b} c. Show c => (b, c) -> T
SOURCE

cat >"$out/Read.hs" <<'SOURCE'
{-# LANGUAGE TemplateHaskell #-}
module Read where

import Provider
import qualified Language.Haskell.TH as TH

$(TH.reify ''T >> pure [])
SOURCE

for compression in 0 1 2; do
    for shape in LEADING EXISTENTIAL FIELDLESS CONTROL; do
        work="$out/$compression/$shape"
        mkdir -p "$work/"{new,read}
        cat "$out/header" "$out/$shape" > "$work/Provider.hs"
        (
            cd "$work/new"
            "${new[@]}" "${flags[@]}" "-fwrite-if-compression=$compression" -c "$work/Provider.hs"
            "${new[@]}" --show-iface Provider.hi > iface
        )
        cp "$work/new/Provider.hi" "$work/read/"
        (
            cd "$work/read"
            "${new[@]}" "${flags[@]}" -fexternal-interpreter -c "$out/Read.hs"
        )
    done
done
