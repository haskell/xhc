#!/usr/bin/env bash
# Change one function body in a home module and check what GHC recompiles.
# Usage: run.sh CASE. HC is the compiler, HC_OPTS are its options and GHC_PKG is
# the package tool.
#
# Each case writes some modules and one edit of the module A. The script builds
# the old modules, applies the edit, builds again, and compares the result with
# a clean build of the new modules. It does this with --make and -c, at -O0 and
# -O1. For each module, the two builds must give the same verdict, the same
# interface apart from the usages and the hashes, and the same ABI hash. A
# module that GHC skips keeps the hashes that it stored, so the ABI hash shows a
# hash that is out of date. Then the script undoes the edit, and each module must
# get its old interface back.
#
#   reject  these modules must fail after the edit. A module that GHC skips by
#           mistake keeps its old interface, so it does not fail;
#   again   GHC must compile these modules again;
#   keep    GHC must not compile these modules again;
#   unit    these modules are another package, which the script builds in place.
set -euo pipefail
case_name=$1
work=$PWD/body_uses_$case_name
opts="0 1" order= unit= reject= again= keep=
rm -rf "$work"; mkdir -p "$work/src"

mod() { cat > "$work/src/$1.hs"; order="$order $1"; }
dependent='{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}'

# A recursive function and a function that the simplifier can inline, with two
# modules that only call them. The edits keep the strictness and the result
# information, so that stock GHC does not compile the callers of big again.
chain() {
  mod A <<EOF
$1
${2:-module A where}
small :: Bool -> Bool
small True = True
small False = False
big :: [Bool] -> Bool
big [] = True
big (True : _) = False
big (False : xs) = big xs
EOF
  mod B <<EOF
$1
module B where
import A
viaSmall :: Bool -> Bool
viaSmall y = small y
viaBig :: [Bool] -> Bool
viaBig ys = big ys
EOF
  mod C <<EOF
$1
module C where
import B
c1 :: Bool -> Bool
c1 z = viaSmall z
c2 :: [Bool] -> Bool
c2 z = viaBig z
EOF
}
edit_small='s/^small False = False/small False = True/'
edit_big='s/^big \(True : _\) = False/big (True : xs) = big xs/; s/^big \(False : xs\) = big xs/big (False : _) = False/'

# proof M IMPORT TYPE: a module that needs the equality TYPE.
proof() {
  mod "$1" <<EOF
$dependent
module $1 where
import $2
import Data.Type.Equality
t :: $3
t = Refl
EOF
}

# A call in a type that GHC cannot reduce to a value. The evaluation of the old
# or of the new body can fail, and then GHC keeps the call.
stuck() {
  mod Stuck <<EOF
$dependent
module Stuck where
import C
import Data.Proxy
import Data.Type.Equality
s :: forall (b :: Bool). Proxy b -> c2 '[False, b] :~: c2 '[False, b]
s _ = Refl
EOF
}

case $case_name in
  # Precision: ordinary calls.
  small)
    chain "$dependent"; edit=$edit_small keep="B C" opts=0 ;;
  big)
    chain "$dependent"; edit=$edit_big keep="B C" ;;
  small-plain)
    chain ''; edit=$edit_small keep="B C" opts=0 ;;
  big-plain)
    chain ''; edit=$edit_big keep="B C" ;;

  # Soundness: uses of the body.
  table)
    # The solver reduces by the tables of C, B and A.
    chain "$dependent"; edit=$edit_big reject="T Open"
    proof T C "c2 '[False] :~: True"
    mod Open <<EOF
$dependent
module Open where
import C
import Data.Proxy
import Data.Type.Equality
o :: forall (b :: Bool). Proxy b -> c2 '[False, b] :~: c2 '[b]
o _ = Refl
EOF
    ;;
  reexport)
    chain "$dependent"; edit=$edit_big reject=T
    mod R <<EOF
$dependent
module R (module B) where
import B
EOF
    proof T R "viaBig '[False] :~: True" ;;
  constant)
    mod A <<EOF
$dependent
module A where
flag :: Bool
flag = True
EOF
    mod B <<EOF
$dependent
module B where
import A
viaFlag :: Bool
viaFlag = flag
EOF
    edit='s/^flag = True/flag = False/' reject=T
    proof T B "viaFlag :~: True" ;;
  closed)
    # GHC runs the compiled code.
    mod A <<EOF
$dependent
module A where
import Numeric.Natural
step :: Natural -> Natural
step n = n + 1
EOF
    mod B <<EOF
$dependent
module B where
import A
import Numeric.Natural
viaStep :: Natural -> Natural
viaStep n = step n
EOF
    edit='s/n \+ 1/n + 2/' reject=T
    proof T B "viaStep 3 :~: 4" ;;
  method)
    chain "$dependent"; edit=$edit_small reject=T
    mod D <<EOF
$dependent
module D where
import B
class Flip a where flipIt :: a -> a
instance Flip Bool where flipIt x = viaSmall x
EOF
    proof T D "flipIt False :~: False" ;;
  dictionary)
    # The function in the type takes a dictionary.
    chain "$dependent"; edit=$edit_small reject=T
    mod D <<EOF
$dependent
module D where
import B
data N = X | Y
instance Eq N where
  X == X = True
  Y == Y = True
  X == Y = viaSmall False
  Y == X = viaSmall False
same :: Eq a => a -> a -> Bool
same a b = a == b
EOF
    proof T D "same X Y :~: False" ;;
  mapper)
    # GHC copies the body of fmap into the equations of B.
    mod A <<EOF
$dependent
module A where
data Two a = MkTwo a a
instance Functor Two where
  fmap f (MkTwo x y) = MkTwo (f x) (f y)
EOF
    mod B <<EOF
$dependent
module B where
import A
nots :: Two Bool -> Two Bool
nots t = fmap (\\x -> case x of { True -> False; False -> True }) t
EOF
    mod C <<EOF
$dependent
module C where
import A
import B
viaNots :: Two Bool -> Two Bool
viaNots t = nots t
EOF
    edit='s/\(f x\) \(f y\)/(f y) (f x)/' reject=T
    mod T <<EOF
$dependent
module T where
import A
import C
import Data.Type.Equality
t :: viaNots (MkTwo True False) :~: MkTwo False True
t = Refl
EOF
    ;;
  patsyn)
    # GHC copies the body of the matcher into the equations of B.
    mod A <<EOF
{-# LANGUAGE PatternSynonyms #-}
$dependent
module A where
pattern P :: Bool
pattern P = True
EOF
    mod B <<EOF
{-# LANGUAGE PatternSynonyms #-}
$dependent
module B where
import A
isP :: Bool -> Bool
isP P = True
isP _ = False
EOF
    edit='s/^pattern P = True/pattern P = False/' reject=T
    proof T B "isP True :~: True" ;;
  inferred)
    # GHC reduces the inferred type of k. The solver has no part in it.
    chain "$dependent"; edit=$edit_big reject=T
    mod M <<EOF
$dependent
module M where
import C
import Data.Proxy
g :: Proxy (c2 '[True])
g = Proxy
EOF
    mod Z <<EOF
$dependent
module Z where
import M
k = g
EOF
    mod T <<EOF
$dependent
module T where
import Data.Proxy
import Z
t :: Proxy False
t = k
EOF
    ;;
  optimised|other-unit)
    # Z only uses Box. The simplifier reduces the type of the field in Z and
    # unpacks its value. The interface of M stays the same.
    # A package that is built in place keeps its unit ID, and the interface of C
    # in it stays the same too.
    chain "$dependent"; edit=$edit_big opts=1 again=Z
    if [ $case_name = other-unit ]; then unit="A B C"; fi
    mod M <<EOF
$dependent
module M where
import C
import Data.Kind
pick :: Bool -> Type
pick True = Int
pick False = (Int, Int)
data Box = Box (pick (c2 '[True]))
EOF
    mod Z <<EOF
$dependent
module Z where
import M
use (Box x) = x \`seq\` ()
EOF
    ;;
  own-table)
    # As above, but the type of the field names a function of M itself. Only the
    # equations of that function name a function of another module. The second
    # row of own gives it equations that M can already use in the type of Box.
    chain "$dependent"; edit=$edit_big opts=1 again=Z
    mod M <<EOF
$dependent
module M where
import A
import Data.Kind
own :: [Bool] -> Bool
own [] = True
own (_ : xs) = big xs
pick :: Bool -> Type
pick True = Int
pick False = (Int, Int)
data Box = Box (pick (own '[False, True]))
EOF
    mod Z <<EOF
$dependent
module Z where
import M
use (Box x) = x \`seq\` ()
EOF
    ;;
  certificate|certificate-logical)
    # The interface of A says that wrap returns a finite result. GHC does not
    # certify a recursive function, so the new body loses that statement. Apart
    # from that, only the body changes. A module that calls wrap can depend on
    # the statement.
    if [ $case_name = certificate-logical ]; then dependent='{-# LANGUAGE LogicalTypes #-}'; fi
    mod A <<EOF
$dependent
module A where
data N = Z | S N
other :: N -> N
other Z = Z
other (S n) = S (other n)
wrap :: N -> N
wrap n = S n
EOF
    mod B <<EOF
$dependent
module B where
import A
viaWrap :: N -> N
viaWrap n = wrap n
EOF
    edit='s/^wrap n = S n/wrap n = other n/' opts=0 again=B ;;
  unpack)
    # The representation of D depends on the body of small.
    chain "$dependent"; edit=$edit_small again=E
    mod D <<EOF
$dependent
module D where
import B
import Data.Kind
pick :: Bool -> Type
pick True = Int
pick False = (Int, Int)
data D = D {-# UNPACK #-} !(pick (viaSmall False))
EOF
    mod E <<EOF
$dependent
module E where
import D
force :: D -> D
force (D x) = D x
EOF
    ;;
  argument)
    # The argument of lemma becomes an index of its type.
    chain "$dependent"; edit=$edit_small reject=T
    mod T <<EOF
$dependent
module T where
import C
import Data.Type.Equality
lemma :: foreach (b :: Bool) -> b :~: b
lemma _ = Refl
t :: False :~: False
t = lemma (c1 False)
EOF
    ;;
  synonym)
    # B uses the synonym of A only in a synonym of its own. The type that T
    # needs names neither of them after GHC expands them.
    chain "$dependent"
    printf 'type Want = True\n' >> "$work/src/A.hs"
    mod S <<EOF
$dependent
module S where
import A
type Goal = Want
EOF
    edit='s/^type Want = True/type Want = False/' reject=T
    mod T <<EOF
$dependent
module T where
import C
import S
import Data.Type.Equality
t :: c2 '[False] :~: Goal
t = Refl
EOF
    ;;
  equality-proof)
    # The proof in P reduces neg by its equations. Own calls a function of its
    # own, and GHC can run the compiled code of B and A for it. The body of
    # flipped in A decides, and neither P nor Own imports A.
    mod A <<EOF
$dependent
module A where
flipped :: Bool -> Bool
flipped True = False
flipped False = True
EOF
    mod B <<EOF
$dependent
module B where
import A
neg :: Bool -> Bool
neg b = flipped b
EOF
    edit='s/^flipped False = True/flipped False = False/' reject="P Own"
    mod P <<EOF
$dependent
module P where
import B
import Data.Type.Equality
involutive :: foreach (b :: Bool) -> neg (neg b) :~: b
involutive True = Refl
involutive False = Refl
EOF
    mod Own <<EOF
$dependent
module Own where
import B
import Data.Type.Equality
own :: Bool -> Bool
own b = neg b
first, second :: own False :~: True
first = Refl
second = Refl
EOF
    ;;
  rule)
    # GHC accepts a user rule on f after it evaluates both sides.
    mod A <<EOF
$dependent
module A where
small :: Bool -> Bool
small True = True
small False = False
{-# NOINLINE small #-}
EOF
    mod B <<EOF
$dependent
module B where
import A
f :: Bool -> Bool
f True = True
f False = False
{-# NOINLINE [1] f #-}
{-# RULES "f" [2] forall x. f x = small x #-}
EOF
    edit=$edit_small opts=1 reject=T
    proof T B "f False :~: False" ;;
  withhold)
    chain "$dependent" 'module A (small (..), big (..)) where'
    edit='s/big \(\.\.\)/big/' reject=T
    proof T C "c2 '[False] :~: True" ;;
  no-table)
    # The new body has no equations.
    chain "$dependent"; edit='s/^big \(False : xs\) = big xs/big (False : xs) = big (reverse xs)/'
    proof T C "c2 '[False] :~: True"; stuck ;;
  new-table)
    chain "$dependent"; edit='s/^big \(False : xs\) = big \(reverse xs\)/big (False : xs) = big xs/'
    sed -i 's/= big xs/= big (reverse xs)/' "$work/src/A.hs"
    proof T C "c2 '[False] :~: True"; stuck ;;
  shape)
    # B only calls leq. But GHC gives equations to the guard of B only if an
    # equation of leq matches a constructor in its second argument. The edit
    # changes nothing else in the declaration of leq.
    mod A <<EOF
$dependent
module A where
data N = Z | S N
isS :: N -> Bool
isS Z = False
isS (S _) = True
leq :: N -> N -> Bool
leq Z _ = True
leq (S n) _ = isS n
EOF
    mod B <<EOF
$dependent
module B where
import A
pick :: N -> N -> N
pick Z y = y
pick (S x) y = if leq x y then y else x
EOF
    edit='s/^leq Z _ = True/leq Z Z = True\nleq Z (S _) = True/' again=B ;;
  arity)
    mod A <<EOF
$dependent
module A where
both :: Bool -> Bool -> Bool
both True = \\y -> y
both False = \\_ -> False
EOF
    mod B <<EOF
$dependent
module B where
import A
viaBoth :: Bool -> Bool -> Bool
viaBoth x y = both x y
EOF
    edit='s/^both True = .*/both True y = y/; s/^both False = .*/both False _ = False/'
    proof T B "viaBoth True False :~: False" ;;
esac

hc() { "$HC" $HC_OPTS -O"$opt" "$@"; }
in_unit() { case " $unit " in *" $1 "*) ;; *) false;; esac; }
# The modules of the other package are in the directory unit.
at() { if in_unit "$1"; then echo "unit/$1"; else echo "$1"; fi; }
# The options of a module. Static: a dynamic GHC wants other interface files from
# a package, and this case runs no compiled code.
flags() {
  if [ -z "$unit" ]; then echo "-i."
  elif in_unit "$1"; then echo "-static -this-unit-id other-0.1 -i -iunit"
  else echo "-static -i -i. -package-db db -package-id other-0.1"; fi
}
register() {
  local libdir pkg base
  libdir=$("$HC" --print-libdir)
  pkg() { "$GHC_PKG" --global-package-db "$libdir/package.conf.d" --no-user-package-db "$@"; }
  base=$(pkg field base id --simple-output)
  pkg init db
  printf 'name: other\nversion: 0.1\nid: other-0.1\nkey: other-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/unit"\ndepends: %s\n' \
    "$unit" "$PWD" "$base" |
    pkg --package-db db register --force - > /dev/null 2>&1   # it has no interfaces yet
}
# Compile the modules in $order. Write the log of module M to M.log.
# Remove the output of a module that fails.
build() {
  local m
  rm -f ./*.log
  if [ -n "$unit" ] && ! [ -e db ]; then register; fi
  if [ "$mode" = make ]; then
    : > make.out
    local mine= theirs=
    for m in $order; do
      if in_unit "$m"; then theirs="$theirs $(at "$m").hs"; else mine="$mine $m.hs"; fi
    done
    if [ -n "$theirs" ]; then hc $(flags A) -v1 --make -no-link -fkeep-going $theirs >> make.out 2>&1 || true; fi
    hc $(flags "") -v1 --make -no-link -fkeep-going $mine >> make.out 2>&1 || true
    for m in $order; do
      { grep -E "^\[.*Compiling $m( |\$)" make.out || true
        grep -A8 "^$(at "$m")\.hs:.*error" make.out || true; } > "$m.log"
    done
  else
    for m in $order; do hc $(flags "$m") -v1 -c "$(at "$m").hs" > "$m.log" 2>&1 || true; done
  fi
  for m in $order; do
    if fails "$m"; then rm -f "$(at "$m").hi" "$(at "$m").o" "$m.iface"
    else
      # GHC compiles a module again if its object file is older than its
      # interface. The clock of a virtual machine can step back between the two
      # writes. Give both files the same time.
      touch -r "$(at "$m").hi" "$(at "$m").o"
      hc --show-iface "$(at "$m").hi" > "$m.dump"
      # The proof dependencies are interface hashes, and those cover the usages. A
      # module that GHC skips keeps its old usages. The size of the field depends
      # on the hashes.
      # Declaration evidence also contains usage hashes. Ignore its byte count,
      # but keep the field name so a missing field still differs.
      # The optional reuse cache stores local Core and loaded interfaces.
      # Its size is not part of the interface ABI.
      sed -E -e '/^Self-Recomp/,/^  orphan hash/d' -e '/ghc\.installed-proof-deps\.v1 - /d' \
        -e 's/^(  ghc\.declaration-evidence\.v1 - )[0-9]+( bytes)$/\1<size>\2/' \
        -e 's/^(  ghc\.reusable-definitions\.v1 - )[0-9]+( bytes)$/\1<size>\2/' \
        -e 's/\b[0-9a-f]{32}\b//g' "$m.dump" > "$m.iface"
    fi
  done
}
# fails M [DIR]
fails() { grep -q "error" "${2:-.}/$1.log" || ! [ -e "${2:-.}/$(at "$1").hi" ]; }
compiled() {
  if [ "$mode" = make ]; then grep -q Compiling "$1.log"
  else ! grep -q 'compilation IS NOT required' "$1.log"; fi
}
abi() { grep 'ABI hash:' "$1.dump"; }
# compare DIR WHAT: compare the verdicts and the interfaces with DIR.
compare() {
  local m now want
  for m in $order; do
    if fails "$m"; then now=fails; else now=compiles; fi
    if fails "$m" "$1"; then want=fails; else want=compiles; fi
    if [ $now != $want ]; then problem "$m $now, but $2 it $want"
    elif [ $now = compiles ] && ! diff "$m.iface" "$1/$m.iface" > "$m.diff"; then
      problem "the interface of $m is not the one $2"; head -20 "$m.diff" >&2
    elif [ $now = compiles ] && [ "$(abi "$m")" != "$(abi "$1/$m")" ]; then
      problem "the ABI hash of $m is not the one $2"
    fi
  done
}

status=0
problem() { echo "$case_name $mode -O$opt: $*" >&2; status=1; }
for opt in $opts; do for mode in make oneshot; do
  inc=$work/$mode$opt
  mkdir "$inc" "$inc.clean" "$inc.old"
  cp "$work"/src/*.hs "$inc"; cd "$inc"
  if [ -n "$unit" ]; then mkdir unit; for m in $unit; do mv "$m.hs" unit/; done; fi
  build
  for m in $order; do
    if fails "$m"; then problem "the old $m does not compile"; cat "$m.log" >&2; fi
  done
  cp -r ./* "$inc.old"
  sed -i -E "$edit" "$(at A).hs"
  if cmp -s "$(at A).hs" ../src/A.hs; then problem "the edit changes nothing"; fi
  for m in $order; do mkdir -p "$(dirname "$inc.clean/$(at "$m")")"; cp "$(at "$m").hs" "$inc.clean/$(at "$m").hs"; done
  ( cd "$inc.clean"; build )
  build
  compare "$inc.clean" "in a clean build"
  for m in $reject; do fails "$m" "$inc.clean" || problem "a clean build accepts $m"; done
  for m in $again; do compiled "$m" || problem "GHC did not compile $m again"; done
  for m in $keep; do if compiled "$m"; then problem "GHC compiled $m again"; fi; done
  # One-shot mode does not print the reason.
  if [ "$mode" = make ]; then for m in $order; do
    if compiled "$m" && ! grep -Eq 'Compiling.* changed\]' "$m.log"; then
      problem "GHC compiled $m again for another reason"; cat "$m.log" >&2
    fi
  done; fi
  cp ../src/A.hs "$(at A).hs"; build
  compare "$inc.old" "before the edit"
done; done
exit $status
