#!/usr/bin/env bash
set -euo pipefail

compiler=$(realpath "$1")
libdir=$(realpath "$2")
fixtures=$PWD
work=$(mktemp -d "$PWD/tree-induction.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
ghc=("$compiler" "-B$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
     -fdiagnostics-color=never)
lint=(-dcore-lint -dstg-lint)

for opt in 0 2; do
    dir="$work/O$opt"
    mkdir -p "$dir"/{schema,proofs,client,interfaces}
    cp InductionTree.hs "$dir/schema/"
    cp TreeMirror{Size,Twice}.hs "$dir/proofs/"
    cp TreeProofClient.hs "$dir/client/"
    (
        cd "$dir/schema"
        "${ghc[@]}" "${lint[@]}" "-O$opt" -i -outputdir ../interfaces -c InductionTree.hs
    )
    (
        cd "$dir/proofs"
        for theorem in TreeMirrorTwice TreeMirrorSize; do
            "${ghc[@]}" "${lint[@]}" "-O$opt" -i -i../interfaces -outputdir ../interfaces -c "$theorem.hs"
        done
    )
    (
        cd "$dir/client"
        "${ghc[@]}" "${lint[@]}" "-O$opt" -i -i../interfaces -hidir ../interfaces -o TreeProofClient.o -c TreeProofClient.hs
        "${ghc[@]}" TreeProofClient.o ../interfaces/*.o -o observe
        ./observe
    )
done

cd "$work/O0/proofs"
reject() {
    local module=$1 expected=$2 status=0
    "${ghc[@]}" -i -i../interfaces -outputdir ../interfaces -c "$module.hs" > refusal.log 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "$expected" refusal.log; then
        cat refusal.log >&2
        echo "Expected $module to fail with: $expected (exit $status)" >&2
        exit 1
    fi
}

sed 's/DependentTypes, LogicalTypes/DependentTypes/' "$fixtures/TreeMirrorSize.hs" > TreeMirrorSize.hs
reject TreeMirrorSize 'requires LogicalTypes'
sed 's/plusZero Z = Refl/plusZero Z = undefined/' "$fixtures/TreeMirrorSize.hs" > TreeMirrorSize.hs
reject TreeMirrorSize 'branching proof and its calls must pass the built-in totality check'

# A reflexive motive makes either recursive call typecheck. The source rule
# still requires independent hypotheses for the two lexical children.
sed -e 's/mirror (mirror t) :~: t/t :~: t/g' -e 's/case retained r/case retained l/' \
    "$fixtures/TreeMirrorTwice.hs" > TreeMirrorTwice.hs
reject TreeMirrorTwice 'expected a proof call on a distinct immediate recursive field'
