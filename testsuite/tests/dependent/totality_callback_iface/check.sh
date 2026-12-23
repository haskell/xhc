#!/bin/sh
set -eu

compile() {
    compiler=$1
    shift
    "$compiler" -v0 -fforce-recomp -i -i. -Wall -Werror \
        -fomit-interface-pragmas -fignore-interface-pragmas \
        -fno-write-source-equations "$@"
}

# Extract the IdInfo of just the named declaration.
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

check_client() (
    name=$1
    binding=$2
    iface=$3
    dir=$4
    expectation=$5
    shift 5
    mkdir -p "$dir"
    cp "$name.hs" "$iface" "$dir/"
    cd "$dir"
    if compile "$@" -fwrite-totality -Werror=non-total-bindings -c "$name.hs" > client.log 2>&1; then
        [ "$expectation" = total ] || {
            echo "Unexpected totality verdict for $name.$binding in $dir"
            exit 1
        }
        "$1" --show-iface "$name.hi" > client.iface
        declaration client.iface "$binding" > client.decl
        grep -Fxq '  Totality: total' client.decl || { cat client.decl; exit 1; }
    else
        if [ "$expectation" = total ] ||
            ! grep -Fq 'GHC-92842' client.log ||
            ! grep -Eq "Binding .*${binding}.* could not be verified as total" client.log; then
            cat client.log
            exit 1
        fi
    fi
)

check_provider() (
    iface=$1
    shift
    if grep -E '^  (SourceTable|type family T:|axiom D:T:)' "$iface"; then
        echo "Unexpected source equations in $iface"
        exit 1
    fi
    for binding in "$@"; do
        declaration "$iface" "$binding" > "${iface%/*}/$binding.decl"
        if grep -F 'Unfolding:' "${iface%/*}/$binding.decl"; then
            echo "Unexpected unfolding for $binding in $iface"
            exit 1
        fi
    done
)

for opt in 0 2; do
    out=O$opt
    provider=$out/provider
    no_record=$out/no-record
    mkdir -p "$provider" "$no_record"
    compile "$@" "-O$opt" -fwrite-totality -outputdir "$provider" -c CallbackProvider.hs
    compile "$@" "-O$opt" -fwrite-totality -outputdir "$provider" -c VisitProvider.hs
    compile "$@" "-O$opt" -fno-write-totality -outputdir "$no_record" -c CallbackProvider.hs
    "$1" --show-iface "$provider/CallbackProvider.hi" > "$provider/provider.iface"
    "$1" --show-iface "$provider/VisitProvider.hi" > "$provider/visit.iface"
    "$1" --show-iface "$no_record/CallbackProvider.hi" > "$no_record/provider.iface"
    check_provider "$provider/provider.iface" scanFields scanWrap scanBadWrap scanRefed
    check_provider "$provider/visit.iface" visit scan localStep
    check_provider "$no_record/provider.iface" scanFields
    if grep -E '^  (Totality|SizeSummary):' "$no_record/provider.iface"; then
        echo "Unexpected totality record in $no_record/provider.iface"
        exit 1
    fi

    for binding in scanFields scanWrap scanBadWrap scanRefed visit scan; do
        grep -Fxq '  Totality: total' "$provider/$binding.decl" || {
            cat "$provider/$binding.decl"
            exit 1
        }
    done
    grep -Fxq '  SizeSummary: {arity = 3, callbacks [cb0(0) < #2]}' "$provider/scanFields.decl" || {
        cat "$provider/scanFields.decl"
        exit 1
    }
    grep -Fxq '  SizeSummary: {arity = 3, callbacks [cb0(0) < #2]}' "$provider/scanWrap.decl" || {
        cat "$provider/scanWrap.decl"
        exit 1
    }
    if grep -Fq '  SizeSummary:' "$provider/scanBadWrap.decl"; then
        cat "$provider/scanBadWrap.decl"
        exit 1
    fi
    grep -Fxq '  SizeSummary: {arity = 2, callbacks [cb0(0) < #1]}' "$provider/visit.decl" || {
        cat "$provider/visit.decl"
        exit 1
    }
    grep -Fxq '  SizeSummary: {arity = 3, callbacks [cb0(0) < #2]}' "$provider/scan.decl" || {
        cat "$provider/scan.decl"
        exit 1
    }
    grep -Fxq '  Totality: total' "$provider/localStep.decl" || {
        cat "$provider/localStep.decl"
        exit 1
    }
    if grep -Fq '  SizeSummary:' "$provider/scanRefed.decl"; then
        cat "$provider/scanRefed.decl"
        exit 1
    fi

    check_client CurriedClient curriedStep "$provider/CallbackProvider.hi" "$out/curried" total "$@" "-O$opt"
    check_client RefedClient repeatResult "$provider/CallbackProvider.hi" "$out/refed" unknown "$@" "-O$opt"
    check_client VisitClient bad "$provider/VisitProvider.hi" "$out/visit" unknown "$@" "-O$opt"
    check_client ParametricClient importedStep "$provider/VisitProvider.hi" "$out/parametric" total "$@" "-O$opt"
    check_client CurriedClient curriedStep "$no_record/CallbackProvider.hi" "$out/without-record" unknown "$@" "-O$opt"
done

# Exposed unfoldings must not hide a visible orphan or local rewrite rule on
# an underlying callback provider; OPAQUE wrappers stay unaffected.
rule_dir=rule-reach
rule_prov=$rule_dir/providers
mkdir -p "$rule_prov"
cat > "$rule_dir/RuleHelper.hs" << 'EOF'
module RuleHelper (N (..), helper) where

data N = Z | S N

{-# NOINLINE helper #-}
helper :: (N -> Bool) -> N -> Bool
helper k (S n) = k n
helper _ Z     = False
EOF
cat > "$rule_dir/RuleWrap.hs" << 'EOF'
module RuleWrap (wrap, wrapOpaque) where

import RuleHelper (N, helper)

{-# INLINE [0] wrap #-}
wrap :: (N -> Bool) -> N -> Bool
wrap k n = helper k n

{-# OPAQUE wrapOpaque #-}
wrapOpaque :: (N -> Bool) -> N -> Bool
wrapOpaque k n = helper k n
EOF
cat > "$rule_dir/RuleFacade.hs" << 'EOF'
module RuleFacade (N (..), helper, wrap, outer, outerOpaque) where

import RuleHelper (N (..), helper)
import RuleWrap (wrap)

{-# INLINE outer #-}
outer :: (N -> Bool) -> N -> Bool
outer k n = wrap k n

{-# OPAQUE outerOpaque #-}
outerOpaque :: (N -> Bool) -> N -> Bool
outerOpaque k n = wrap k n
EOF
cat > "$rule_dir/RuleOrphan.hs" << 'EOF'
{-# OPTIONS_GHC -Wno-orphans #-}
module RuleOrphan () where

import RuleHelper (helper)

{-# RULES "no-decrease" forall k n. helper k n = k n #-}
EOF

for mod in RuleHelper RuleWrap RuleFacade RuleOrphan; do
    "$@" -v0 -fforce-recomp -O2 -fenable-rewrite-rules -fwrite-totality \
        -i "-i$rule_prov" -outputdir "$rule_prov" -c "$rule_dir/$mod.hs"
done

check_rule_client() (
    label=$1
    expectation=$2
    imports=$3
    method=$4
    shift 4
    dir="$rule_dir/$label"
    mkdir -p "$dir"
    cat > "$dir/Client.hs" << EOF
module Client (step) where
$imports

{-# NOINLINE step #-}
step :: N -> Bool
step Z       = False
step n@(S _) = $method step n
EOF
    cd "$dir"
    if "$@" -v0 -fforce-recomp -O2 -fenable-rewrite-rules -fwrite-totality \
            -Werror=non-total-bindings -i -i../providers -i. \
            -c Client.hs > client.log 2>&1; then
        [ "$expectation" = total ] || {
            echo "Unexpected totality verdict for rule-reach/$label"
            cat client.log
            exit 1
        }
        "$1" --show-iface Client.hi > client.iface
        declaration client.iface step > client.decl
        grep -Fxq '  Totality: total' client.decl || { cat client.decl; exit 1; }
    else
        if [ "$expectation" = total ] ||
            ! grep -Fq 'GHC-92842' client.log ||
            ! grep -Fq 'a rewrite rule can replace its calls' client.log; then
            cat client.log
            exit 1
        fi
    fi
)

check_rule_client inline unknown \
    "$(printf 'import RuleFacade (N (..), wrap)\nimport RuleOrphan ()')" wrap "$@"
check_rule_client forward unknown \
    "$(printf 'import RuleFacade (N (..), outer)\nimport RuleOrphan ()')" outer "$@"
check_rule_client local unknown \
    "$(printf '%s\n%s' 'import RuleFacade (N (..), helper, outer)' '{-# RULES "local-no-decrease" forall k n. helper k n = k n #-}')" outer "$@"
check_rule_client opaque total \
    "$(printf 'import RuleFacade (N (..), outerOpaque)\nimport RuleOrphan ()')" outerOpaque "$@"
check_rule_client no-rule total \
    "import RuleFacade (N (..), outer)" outer "$@"
