#!/usr/bin/env bash
# A verdict depends on the rules below the module. Rule is below User, and it is on
# the list of modules with rules for other modules from the start. Then Rule gets a
# second rule, for the function that User calls. GHC must compile User again.
# See Note [Rules that count for a module] in GHC.Iface.RuleScope.
# HC and GHC_PKG are the programs, HC_OPTS are the options.
set -euo pipefail
opts="$HC_OPTS -v0 -O1 -fwrite-totality -w"

mkdir src
cat > src/Function.hs <<'S'
module Function (f, h) where
f, h :: Int -> Int
f n = n
{-# NOINLINE f #-}
h n = n
{-# NOINLINE h #-}
S
cat > src/Rule.hs <<'S'
module Rule (e) where
import Function
e, loop :: Int -> Int
e n = n
{-# NOINLINE e #-}
loop n = loop n
{-# RULES "e/h" forall n. h (e n) = loop n #-}
S
cat > src/Middle.hs <<'S'
module Middle where
import Rule ()
S
cat > src/User.hs <<'S'
module User where
import Function
import Middle ()
g :: Int -> Int
g n = f n
S

verdict() { "$HC" $HC_OPTS --show-iface "$1" | grep -A5 '^  g ::' | sed -n 's/^ *Totality: //p'; }
# The clock of a virtual machine can step back between two writes.
same_time() { local o; for o in "$1"/*.o; do touch -r "${o%.o}.hi" "$o"; done; }

# Build the package in $1, always with the same unit ID. Register it once: a new
# build replaces only the files.
package() {
  (cd "$1" && "$HC" $opts -fforce-recomp -this-unit-id rules-1 -this-package-name rules -i../src -outputdir . -c ../src/Function.hs ../src/Rule.hs ../src/Middle.hs)
  [ ! -d "$1/db" ] || return 0
  printf '%s\n' "name: rules" "version: 1" "id: rules-1" "key: rules-1" "exposed: True" "exposed-modules: Function Rule Middle" \
    "import-dirs: \"$PWD/$1\"" "depends: $("$GHC_PKG" field base id --simple-output | head -1)" > "$1/conf"
  "$GHC_PKG" init "$1/db" > /dev/null
  "$GHC_PKG" --package-db="$1/db" register --force "$1/conf" > /dev/null 2>&1
}

build() { # place, mode
  case $1-$2 in
    home-c)       for m in Function Rule Middle User; do "$HC" $opts -isrc -outputdir "$1-$2" -c "src/$m.hs"; done ;;
    home-make)    "$HC" $opts --make -no-link -isrc -outputdir "$1-$2" User ;;
    package-c)    package "$1-$2"; "$HC" $opts -package-db "$1-$2/db" -package rules -i -outputdir "$1-$2/out" -c src/User.hs ;;
    package-make) package "$1-$2"; "$HC" $opts -package-db "$1-$2/db" -package rules -i --make -no-link -outputdir "$1-$2/out" src/User.hs ;;
  esac
}
cp src/Rule.hs first.hs
for place in home package; do for mode in c make; do
  d=$place-$mode; out=$d; [ $place = home ] || out=$d/out; mkdir -p "$out"
  cp first.hs src/Rule.hs
  build $place $mode; same_time "$out"; first=$(verdict "$out/User.hi")
  echo '{-# RULES "e/f" forall n. f (e n) = loop n #-}' >> src/Rule.hs
  build $place $mode; echo "$place, $mode: $first, then $(verdict "$out/User.hi")"
done; done
