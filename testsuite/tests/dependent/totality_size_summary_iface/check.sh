#!/bin/sh
set -eu

compile() {
    compiler=$1
    shift
    "$compiler" -v0 -fforce-recomp -i -i. -Wall -Werror \
        -fomit-interface-pragmas -fignore-interface-pragmas \
        -fno-write-source-equations "$@"
}

declaration() {
    awk -v binding="$2" '
        $0 ~ "^  " binding "[[:space:]]*$" { candidate = $0; next }
        candidate != "" {
            if (/^  +::/) { found = 1; print candidate }
            candidate = ""
        }
        $0 ~ "^  " binding "[[:space:]]+::" { found = 1 }
        found && !/^  / { exit }
        found { print }
        END { if (!found) exit 1 }
    ' "$1"
}

for opt in 0 2; do
    out=O$opt
    prov=$out/prov
    cli=$out/cli
    mkdir -p "$prov" "$cli"
    compile "$@" "-O$opt" -dcore-lint -fwrite-totality -outputdir "$prov" -c SizeSummaryProvider.hs
    "$1" --show-iface "$prov/SizeSummaryProvider.hi" > "$prov/provider.iface"

    for b in minus div2 safeTail myFilter myTake myDrop split myFst mySnd absurdVoid polyNullary minusTerm minusTrust minusPart ruledMinus; do
        declaration "$prov/provider.iface" "$b" > "$prov/$b.decl"
        if grep -F 'Unfolding:' "$prov/$b.decl"; then
            echo "Unexpected unfolding for $b"
            exit 1
        fi
    done

    grep -Fxq '  SizeSummary: {arity = 2, res [<= #0]}' "$prov/minus.decl" || { cat "$prov/minus.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 1, res [<= #0]}' "$prov/div2.decl" || { cat "$prov/div2.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 1, res [<= #0]}' "$prov/safeTail.decl" || { cat "$prov/safeTail.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 2, res [<= #1], callbacks [cb0(0) < #1]}' "$prov/myFilter.decl" || { cat "$prov/myFilter.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 2, res [<= #1]}' "$prov/myTake.decl" || { cat "$prov/myTake.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 2, res [<= #1]}' "$prov/myDrop.decl" || { cat "$prov/myDrop.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 1, projs [proj0 <= #0, proj1 <= #0]}' "$prov/split.decl" || { cat "$prov/split.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 1, res [< #0]}' "$prov/myFst.decl" || { cat "$prov/myFst.decl"; exit 1; }
    grep -Fxq '  SizeSummary: {arity = 1, res [< #0]}' "$prov/mySnd.decl" || { cat "$prov/mySnd.decl"; exit 1; }

    # Non-core-total, vacuous, and ruled bindings must never publish SizeSummary.
    for b in absurdVoid polyNullary minusTerm minusTrust minusPart ruledMinus; do
        if grep -Fq '  SizeSummary:' "$prov/$b.decl"; then
            echo "Unexpected SizeSummary for $b:"
            cat "$prov/$b.decl"
            exit 1
        fi
    done

    # Cross-module client must verify with zero unfoldings.
    cp SizeSummaryClient.hs "$prov/SizeSummaryProvider.hi" "$cli/"
    (
        cd "$cli"
        compile "$@" "-O$opt" -dcore-lint -fwrite-totality -c SizeSummaryClient.hs
    )
done

# Downstream orphan RULES pragma must invalidate SizeSummary at the call site.
orph=orphan-rule
mkdir -p "$orph/prov" "$orph/cli"
"$@" -v0 -fforce-recomp -O2 -fenable-rewrite-rules -fwrite-totality \
    -i -i. -outputdir "$orph/prov" -c SizeSummaryProvider.hs
cat > "$orph/OrphanRule.hs" << 'EOF'
{-# OPTIONS_GHC -Wno-orphans #-}
module OrphanRule () where

import SizeSummaryProvider (Nat(..), minus)

{-# RULES "grow-minus" forall m n. minus m n = S m #-}
EOF
"$@" -v0 -fforce-recomp -O2 -fenable-rewrite-rules -fwrite-totality \
    -i "-i$orph/prov" -outputdir "$orph/prov" -c "$orph/OrphanRule.hs"
cat > "$orph/cli/Client.hs" << 'EOF'
{-# LANGUAGE DependentTypes #-}
module Client (divNat) where

import SizeSummaryProvider (Nat(..), minus)
import OrphanRule ()

{-# TOTAL divNat #-}
divNat :: Nat -> Nat -> Nat
divNat Z     _ = Z
divNat (S m) n = S (divNat (minus m n) n)
EOF
if (cd "$orph/cli" && "$@" -v0 -fforce-recomp -O2 -fenable-rewrite-rules -fwrite-totality \
        -i -i../prov -i. -c Client.hs) > "$orph/cli.log" 2>&1; then
    echo "Expected orphan RULES pragma to reject Client.divNat"
    exit 1
fi
grep -Fq 'a rewrite rule can replace its calls' "$orph/cli.log" || { cat "$orph/cli.log"; exit 1; }
