#!/usr/bin/env bash
# A certificate in an installed package relies on declarations of other packages. Replace
# one of them and do not compile the package again. A client must then refuse the package.
# ghc-pkg cannot replace this check. It notices a changed package by the abi-depends field,
# but it writes this field again when it writes its cache for another package.
# See Note [Facts of a logical certificate] in GHC.Core.Termination.
set -euo pipefail

ghc=$1
libdir=$2
pkg=$(dirname "$ghc")/ghc-pkg
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -fomit-interface-pragmas)
logical='{-# LANGUAGE Logical #-}'
plain='{-# LANGUAGE LogicalTypes #-}'
dependent='{-# LANGUAGE DependentTypes, LogicalTypes #-}'

# install NAME SOURCE DEPENDS...: compile the module NAME as a package with a fixed unit id.
install() {
    local name=$1 source=$2 module abi options depends= abi_depends=
    shift 2
    module=$(tr '[:lower:]' '[:upper:]' <<< "${name:0:1}")${name:1}
    mkdir -p "lib/$name"
    printf '%s\n' "$source" > "$module.hs"
    # -O turns -fomit-interface-pragmas off, so it goes first.
    options=(-"$opt" "${flags[@]}" -package-db db -this-unit-id "$name-0.1" -odir "lib/$name" -hidir "lib/$name")
    "$ghc" "${options[@]}" -c "$module.hs"
    mv "$module.hs" "$module.done"
    abi=$("$ghc" "${options[@]}" --abi-hash "$module")
    echo "$abi" > "$name.abi"
    for depend in "$@"; do
        depends+=" $depend-0.1"
        abi_depends+=" $depend-0.1=$(cat "$depend.abi")"
    done
    {
        printf '%s\n' "name: $name" 'version: 0.1' "id: $name-0.1" "key: $name-0.1" 'exposed: True' \
            "exposed-modules: $module" "import-dirs: \"$PWD/lib/$name\"" "depends:$depends"
        [[ $registration == plain ]] || printf '%s\n' "abi: $abi" "abi-depends:$abi_depends"
    } > "$name.conf"
    # Register another package too, so that ghc-pkg writes its cache again.
    printf '%s\n' "name: other-$name" 'version: 0.1' "id: other-$name-0.1" "key: other-$name-0.1" 'exposed: False' > other.conf
    for conf in "$name.conf" other.conf; do
        "$pkg" --package-db=db update --force "$conf" > "$conf.log" 2>&1 || { cat "$conf.log" >&2; exit 1; }
    done
}

client() { # EXPECTED LABEL
    local status=0
    printf '%s\n' "$dependent" 'module Client where' "$client" > Client.hs
    "$ghc" -"$opt" "${flags[@]}" -package-db db -c Client.hs > client.log 2>&1 || status=$?
    case $1:$status in
        accept:0) ;;
        refuse:1) grep -Fq '[GHC-94237]' client.log || status=other ;;
        *) status="unexpected $status" ;;
    esac
    if [[ $status != 0 && $status != 1 ]]; then
        head -n 30 client.log >&2
        echo "$opt, $registration registration, $label, $2: expected $1, got $status" >&2
        exit 1
    fi
}

# fact LABEL BASE CHANGED PROVER CLIENT: prover.hi has the certificate. base.hi changes.
fact() {
    local registration
    label=$1 client=$5
    for registration in plain abi; do (
        mkdir "$label-$registration"
        cd "$label-$registration"
        "$pkg" init db > /dev/null
        install base1 "$2"
        install middle "${6:-module Middle where}" base1
        install prover "$4" base1 middle
        client accept 'nothing replaced'
        install base1 "$2"
        client accept 'the same source'
        install base1 "$3"
        client refuse 'replaced'
    ); done
}

nat='data Nat = Zero | Succ Nat'
use='import Prover
use :: Maybe Bool %L -> Bool
use _m = True
client :: Bool %L -> Bool
client b = use (f b)'

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        good="$logical
module Base1 where
g :: %L Bool %L -> Maybe Bool
g b = Just b"
        prover="$logical
module Prover where
import Base1
f :: %L Bool %L -> Maybe Bool
f b = g b"
        partial="$logical
module Base1 where
g :: %P Bool %L -> Maybe Bool
g b = Just (if b then undefined else b)"
        fact callee "$good" "$partial" "$prover" "$use"
        fact terminating "$good" "$dependent
module Base1 where
{-# TERMINATING g #-}
g :: Bool %L -> Maybe Bool
g b = g b" "$prover" "$use"
        fact rule "$good" "$plain
module Base1 where
g :: Bool %L -> Maybe Bool
g b = Just b
{-# NOINLINE g #-}
{-# RULES \"g\" g True = Nothing #-}" "$prover" "$use"
        fact indirect "$good" "$logical
module Base1 where
g :: %P Bool %L -> Maybe Bool
g b = Just (if b then undefined else b)" "$logical
module Prover where
import Middle
f :: %L Bool %L -> Maybe Bool
f b = h b" "$use" "$logical
module Middle where
import Base1
h :: %L Bool %L -> Maybe Bool
h b = g b"

        # The certificate of f does not mention a function of another module.
        tree='import Prover
import Middle
use :: Tree %L -> Bool
use _t = True
client :: Bool %L -> Bool
client b = use (f b)'
        fact field "$plain
module Base1 where
data Leaf = Leaf Bool" "$plain
module Base1 where
data Leaf = Leaf (Bool -> Bool) | Other Bool" "$logical
module Prover where
import Middle
f :: %L Bool %L -> Tree
f b = Single" "$tree" "$plain
module Middle where
import Base1
data Tree = Single | Tree Leaf"
        fact trusted "$plain
module Base1 where
data Leaf = Leaf Bool" "$dependent
module Base1 where
{-# TRUSTED Leaf #-}
data Leaf = Leaf Bool" "$logical
module Prover where
import Middle
f :: %L Bool %L -> Tree
f b = Single" "$tree" "$plain
module Middle where
import Base1
data Tree = Single | Tree Leaf"

        # The body of f has the type Tree only in a binder and in a type argument.
        fact argument "$plain
module Base1 where
data Leaf = Leaf Bool" "$plain
module Base1 where
data Leaf = Leaf (Bool -> Bool) | Other Bool" "$logical
module Prover where
import Middle
f :: %L Bool %L -> Maybe Bool
f b = let { unused :: Maybe Tree; unused = Nothing } in Just b" "$use" "$plain
module Middle where
import Base1
data Tree = Single | Tree Leaf"

        # The synonym states what f proves.
        fact synonym "$dependent
module Base1 where
type Next n s = s" "$dependent
module Base1 where
type Next n s = n" "{-# LANGUAGE DependentTypes, Logical #-}
module Prover where
import Base1
import Middle
f :: %L foreach (k %L :: Nat) -> Lt k (Next k (Succ k))
f Zero = LtZero
f (Succ k) = LtSucc (f k)" 'import Middle
import Prover
client = f Zero' "$dependent
module Middle where
$nat
data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (m :: Nat). Lt Zero (Succ m)
  LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)"
    )
done
echo "certificates of installed packages"
