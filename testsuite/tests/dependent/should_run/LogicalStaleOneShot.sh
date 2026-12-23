#!/usr/bin/env bash
# One package, compiled by hand with -c. Compile Base1 again and not Prover. A client must
# then refuse the proof in Prover, because it relies on the old Base1.
# See Note [Stored proofs] in GHC.Iface.StoredProof.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -package-env - -no-user-package-db -fdiagnostics-color=never)
logical='{-# LANGUAGE Logical #-}'
plain='{-# LANGUAGE LogicalTypes #-}'
dependent='{-# LANGUAGE DependentTypes, LogicalTypes #-}'
equality='{-# LANGUAGE DependentTypes, LogicalTypes, GADTs, TypeOperators #-}'

fail() {
    echo "$opt, $label: $1" >&2
    [[ $# == 1 ]] || head -n 30 "$2" >&2
    exit 1
}

# compile MODULE [SOURCE]: compile a module by hand. It must succeed.
compile() {
    [[ $# == 1 ]] || printf '%s\n' "$2" > "$1.hs"
    "$ghc" -"$opt" "${flags[@]}" -c "$1.hs" > "$1.log" 2>&1 || fail "$1 does not compile" "$1.log"
}

# client accept|refuse|wrong STATE [MODULE]. With refuse, GHC must name the module that is
# out of date. With wrong, the client has a type error.
client() {
    local status=0 expected=$1 state=$2 module=${3:-Prover}
    printf '%s\n' "$client" > Client.hs
    "$ghc" -"$opt" "${flags[@]}" -fforce-recomp -c Client.hs > client.log 2>&1 || status=$?
    if grep -q 'Core Lint' client.log; then fail "$state: a Lint dump" client.log; fi
    case $expected:$status in
        accept:0) ;;
        wrong:1) grep -Fq '[GHC-83865]' client.log || grep -Fq '[GHC-18872]' client.log ||
                     fail "$state: expected a type error" client.log ;;
        refuse:1) tr '\n' ' ' < client.log | grep -Eq "GHC-94237.*Rebuild .$module. and its dependents" ||
                      fail "$state: expected GHC-94237 for $module" client.log ;;
        *) fail "$state: expected $expected, got exit $status" client.log ;;
    esac
}

# stale LABEL BASE CHANGED MIDDLE PROVER CLIENT FRESH AGAIN [MODULE]
# FRESH is the answer for the client before the change. AGAIN is accept, or the module that
# does not compile any more when GHC compiles it again.
stale() {
    label=$1 client=$6
    local base=$2 changed=$3 middle=$4 prover=$5 fresh=$7 again=$8 module=${9:-Prover} status
    mkdir "$label"
    cd "$label"
    compile Base1 "$base"
    compile Middle "$middle"
    compile Prover "$prover"
    client "$fresh" 'nothing changed'
    printf '%s\n' '-- a comment' >> Base1.hs
    compile Base1
    client "$fresh" 'the same definitions'
    compile Base1 "$changed"
    client refuse 'Base1 changed' "$module"
    if [[ $again == accept ]]; then
        compile Middle
        compile Prover
        client wrong 'all modules are compiled again'
    elif "$ghc" -"$opt" "${flags[@]}" -c "$again.hs" > again.log 2>&1; then
        fail "$again still compiles" again.log
    elif grep -q 'Core Lint' again.log; then
        fail "$again: a Lint dump" again.log
    fi
    cd ..
}

none='module Middle where'
prover="$logical
module Prover where
import Base1
f :: %L Bool %L -> Maybe Bool
f b = g b"
use="$dependent
module Client where
import Prover
use :: Maybe Bool %L -> Bool
use _m = True
client :: Bool %L -> Bool
client b = use (f b)"

for opt in O0 O2; do
    mkdir "$opt"
    cd "$opt"
    good="$logical
module Base1 where
g :: %L Bool %L -> Maybe Bool
g b = Just b"
    partial="$logical
module Base1 where
g :: %P Bool %L -> Maybe Bool
g b = Just (if b then undefined else b)"
    stale callee "$good" "$partial" "$none" "$prover" "$use" accept Prover
    stale terminating "$good" "$dependent
module Base1 where
{-# TERMINATING g #-}
g :: Bool %L -> Maybe Bool
g b = g b" "$none" "$prover" "$use" accept Prover
    stale rule "$good" "$plain
module Base1 where
g :: Bool %L -> Maybe Bool
g b = Just b
{-# NOINLINE g #-}
{-# RULES \"g\" g True = Nothing #-}" "$none" "$prover" "$use" accept Prover
    # Only the rule is new. Without pragmas in the interface, GHC stores just the name of the
    # function that the rule rewrites.
    total="$plain
module Base1 where
g :: Bool -> Bool
g b = b"
    for pragmas in omit keep; do
        before=("${flags[@]}")
        [[ $pragmas == keep ]] || flags+=(-fomit-interface-pragmas)
        stale "rule-$pragmas" "$total" "$total
{-# RULES \"g\" g True = False #-}" "$none" "$logical
module Prover where
import Base1
f :: %L Bool %L -> Maybe Bool
f b = case g True of { True -> Just b; False -> Nothing }" "$use" accept Prover
        flags=("${before[@]}")
    done
    # The stamp that Prover has for h does not change. The stamp that Middle has for g does.
    stale indirect "$good" "$partial" "$logical
module Middle where
import Base1
h :: %L Bool %L -> Maybe Bool
h b = g b" "$logical
module Prover where
import Middle
f :: %L Bool %L -> Maybe Bool
f b = h b" "$use" accept Middle Middle

    # The type of p calls a function of another module.
    neg="$equality
module Base1 where
neg :: Bool -> Bool
neg True = False
neg False = True"
    yes="$equality
module Base1 where
neg :: Bool -> Bool
neg True = True
neg False = True"
    equal="$equality
module Prover where
import Base1
import Data.Type.Equality
p :: neg True :~: False
p = Refl"
    lie="$equality
module Client where
import Prover
import Data.Type.Equality
client :: True :~: False
client = p"
    stale equality "$neg" "$yes" "$none" "$equal" "$lie" wrong Prover
    # The type of the value does not mention an equality. The equality is in a field of its
    # datatype, or the call is an index.
    stale field "$neg" "$yes" "$none" "$equality
module Prover where
import Base1
import Data.Type.Equality
data Box = Box (neg True :~: False)
viaField :: Box
viaField = Box Refl" "$equality
module Client where
import Prover
import Data.Type.Equality
client :: True :~: False
client = case viaField of Box q -> q" wrong Prover
    stale index "$neg" "$equality
module Base1 where
neg :: Bool -> Bool
neg True = False
neg False = False" "$none" "$equality
module Prover where
import Base1
data IsTrue (b :: Bool) where IsTrue :: IsTrue True
viaIndex :: IsTrue (neg False)
viaIndex = IsTrue" "$equality
module Client where
import Prover
import Data.Type.Equality
client :: False :~: True
client = case viaIndex of IsTrue -> Refl" wrong Prover
    # A function of the module itself calls neg.
    stale local "$neg" "$yes" "$none" "$equality
module Prover where
import Base1
import Data.Type.Equality
own :: Bool -> Bool
own b = neg b
p :: own True :~: False
p = Refl" "$lie" wrong Prover
    # GHC cannot show that count terminates, so orNone has its equations in the family
    # U:orNone and not in T:orNone.
    uninterpreted() { echo "$equality
module Base1 (N (..), count (..), orNone (..)) where
data N = Z | S N
count :: Int -> N
count k = if k <= 0 then Z else S (count (k - 1))
orNone :: Maybe Int -> N
orNone Nothing = $1
orNone (Just k) = count k"; }
    stale uninterpreted "$(uninterpreted Z)" "$(uninterpreted '(S Z)')" "$none" "$equality
module Prover where
import Base1
import Data.Type.Equality
data Box (m :: Maybe Int) = Box (orNone m :~: Z)
none :: Box Nothing
none = Box Refl" "$equality
module Client where
import Base1
import Prover
import Data.Type.Equality
client :: S Z :~: Z
client = case none of Box q -> q" wrong Prover
    stale uninterpreted-call "$(uninterpreted Z)" "$(uninterpreted '(S Z)')" "$none" "$equality
module Prover where
import Base1
import Data.Type.Equality
none :: orNone Nothing :~: Z
none = Refl" "$equality
module Client where
import Base1
import Prover
import Data.Type.Equality
client :: S Z :~: Z
client = none" wrong Prover
    # The type calls viaNeg, and only its equations call neg.
    stale reached "$neg" "$yes" "$equality
module Middle where
import Base1
viaNeg :: Bool -> Bool
viaNeg b = neg b" "$equality
module Prover where
import Middle
import Data.Type.Equality
p :: viaNeg True :~: False
p = Refl" "$lie" wrong Prover
    cd ..
done
echo "stale proofs with -c"
