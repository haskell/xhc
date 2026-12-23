#!/usr/bin/env bash
# A splice can call a function with a logical parameter. GHC checks the argument after it has run the
# splice. Template Haskell has no syntax for a logical arrow, so a quotation or a reification of one
# gives a source error.
set -euo pipefail

ghc=$1
libdir=$2
shift 2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint "$@")

fail() {
    printf '%s\n' "$1" >&2
    shift
    [[ $# == 0 ]] || head -n 40 "$@" >&2
    exit 1
}

cat > Provider.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Provider where
data Nat = Zero | Succ Nat
two, fails :: Nat
two = Succ (Succ Zero)
fails = case two of { Zero -> Zero }
depth :: Nat %L -> Int
depth n = case n of { Zero -> 0; Succ _ -> 1 }
HASKELL

# The splices of each row, and the result of the program or the code of the error.
rows() {
    cat <<'ROWS'
Untyped|1|main = print $([| depth two |])
Typed|1|main = print $$([|| depth (Succ Zero) ||])
Partial|GHC-89317|main = print $([| depth fails |])
Reify|GHC-75721|main = putStrLn $(do { VarI _ t _ <- reify (mkName "depth"); stringE (pprint t) })
Declaration|GHC-65904|$([d| level :: Nat %L -> Int; level n = depth n |]); main = print 1
ROWS
}

for opt in O0 O1; do
    mkdir "$opt"
    cp Provider.hs "$opt"
    while IFS='|' read -r name expected body; do
        printf '{-# LANGUAGE LogicalTypes, TemplateHaskell #-}\nmodule Main where\nimport Language.Haskell.TH\nimport Provider\n' > "$opt/$name.hs"
        printf '%s\n' "$body" >> "$opt/$name.hs"
        if (cd "$opt" && "$ghc" -"$opt" "${flags[@]}" -main-is Main -outputdir "$name" --make "$name.hs" -o "$name.run") > "$opt/$name.log" 2>&1; then
            [[ $("$opt/$name.run") == "$expected" ]] || fail "Expected $expected for $name at $opt"
        else
            grep -Fq "[$expected]" "$opt/$name.log" || fail "Expected $expected for $name at $opt" "$opt/$name.log"
        fi
    done < <(rows)
done

echo 'logical calls in splices'
