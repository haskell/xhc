#!/usr/bin/env bash
# SpecConstr must keep the logical mode of an argument that it abstracts over.
# See Note [SpecConstr and logical arguments] in GHC.Core.Opt.SpecConstr.
set -euo pipefail

ghc=$1
libdir=$2
modules=(LogicalSpecConstrData LogicalSpecConstrCurried LogicalSpecConstrClient LogicalSpecConstr)
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)

# build NAME FLAG... : compile in one-shot mode, link and run.
build() {
    local name=$1 module
    shift
    mkdir "$name"
    for module in "${modules[@]}"; do
        cp "$module.hs" "$name/"
    done
    (
        cd "$name"
        for module in "${modules[@]}"; do
            "$ghc" "${flags[@]}" "$@" -c "$module.hs"
        done
        "$ghc" "${flags[@]}" ./*.o -rtsopts -o main
        timeout 30 ./main +RTS -M1G -RTS
    )
}

build unoptimised -O0 -dcore-lint
# The default flags run Lint only at fixed points, such as after Tidy.
build default -O2
build linted -O2 -dcore-lint -dstg-lint -ddump-simpl -dsuppress-uniques -dsuppress-module-prefixes -ddump-to-file
build unspecialised -O2 -dcore-lint -fno-spec-constr

# The specialisation must still happen, with a logical arrow.
dump=linted/LogicalSpecConstrCurried.dump-simpl
if ! grep -A1 'allTrue_$sallTrue' "$dump" | grep -Fq 'Nat %L -> '; then
    cat "$dump" >&2
    echo "Expected a specialised function with a logical argument" >&2
    exit 1
fi

# The client calls the specialised function, so the rule fired across modules.
dump=linted/LogicalSpecConstrClient.dump-simpl
if ! grep -Fq 'allTrue_$sallTrue' "$dump"; then
    cat "$dump" >&2
    echo "Expected the client to use the imported rule" >&2
    exit 1
fi
