#!/usr/bin/env bash
# Replace an installed provider and check which proofs stay valid.
# Usage: run.sh CASE. See Note [Installed proof dependencies] in GHC.Iface.Make.
#
# HC is the compiler, HC_OPTS are its options and GHC_PKG is the package tool.
#
# Each case writes two versions of package `provider` (and of package `callee`
# if it needs one), a proof module and the expected verdict:
#
#   keep    the change is unrelated, so every client must accept the proof;
#   reject  the proof can depend on the change, so every client must refuse it.
set -euo pipefail
case_name=$1
pragmas='{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}'
omit="-fomit-interface-pragmas"

# Defaults that a case can override.
verdict=reject
flags=$omit            # provider flags, both versions
new_flags=             # provider flags of the new version, if they differ
callee_flags=$omit
same_abi=yes           # the two versions must have one ABI hash (O0: only at -O0)
claim_type='forall (b :: Bool). Proxy b -> observe True b :~: True'
claim_body='claim _ = Refl'
claim_import='import Provider (observe (..))'
callee= new_callee= client_deps=
new=

provider() { printf 'module Provider (%s) where\n%s\n' "$1" "$2"; }

observe='observe :: Bool -> Bool -> Bool
observe False b = b
observe True _ = True'
observe_new=${observe/True _ = True/True _ = False}

# A helper in the module of observe. The simplifier inlines it.
pick='pick :: Bool -> Bool
pick False = False
pick True = True'
pick_new=${pick/pick True = True/pick True = False}
uses_pick='observe :: Bool -> Bool -> Bool
observe True _ = pick True
observe False b = b'

# A recursive helper keeps its own binding in the simplified Core.
always='always :: [Bool] -> Bool
always [] = True
always (_ : xs) = always xs'
always_new=${always/always \[\] = True/always [] = False}
uses_always='observe :: [Bool] -> Bool
observe [] = True
observe (_ : xs) = always xs'
claim_list="Proxy b -> observe '[b, b] :~: True"
no_ww='-fno-worker-wrapper'   # keep the helper, not a worker of it

dependent='-XDependentTypes -fwrite-source-equations'

case $case_name in
  unrelated-body)
    verdict=keep
    old=$(provider 'observe, other' "$observe
other :: Bool -> Bool
other b = b")
    new=${old/other b = b/other _ = False} ;;
  unrelated-helper)
    # New private bindings can renumber the private names of the module.
    verdict=keep same_abi=no flags="$omit $no_ww" claim_type=$claim_list
    old=$(provider 'observe, always' "$uses_always
$always")
    new=$(provider 'observe, always, other' "other :: [Int] -> [[Int]]
other xs = [map (+ 1) (1 : 2 : 3 : xs), reverse (4 : 5 : 6 : xs)]
$uses_always
$always") ;;
  unrelated-added)
    verdict=keep same_abi=no
    old=$(provider observe "$observe")
    new=$(provider 'observe, other' "$observe
other :: Bool -> Bool
other b = b") ;;
  body)
    old=$(provider observe "$observe")
    new=$(provider observe "$observe_new") ;;
  private-helper)
    old=$(provider observe "$uses_pick
$pick")
    new=$(provider observe "$uses_pick
$pick_new") ;;
  helper)
    flags="$omit $no_ww" claim_type=$claim_list
    old=$(provider 'observe, always' "$uses_always
$always")
    new=$(provider 'observe, always' "$uses_always
$always_new") ;;
  callee)
    # Only the third package changes. Nobody compiles the provider again.
    callee="module Callee (always) where
$always"
    new_callee="module Callee (always) where
$always_new"
    callee_flags="$omit $no_ww" claim_type=$claim_list
    old=$(provider observe "import Callee (always)
$uses_always") ;;
  alias)
    old=$(provider 'observe, target' "observe :: Bool -> Bool -> Bool
observe = target
${observe//observe/target}")
    new=${old/target True _ = True/target True _ = False} ;;
  recursive-swap)
    old=$(provider 'observe, flipped' 'observe :: [Bool] -> Bool
observe [] = True
observe (_ : xs) = flipped xs
flipped :: [Bool] -> Bool
flipped [] = False
flipped (_ : xs) = observe xs')
    new=$(printf '%s\n' "$old" | sed 's/^observe \[\] = True/observe [] = False/; s/^flipped \[\] = False/flipped [] = True/')
    claim_type=$claim_list ;;
  rule)
    same_abi=O0 flags=
    old=$(provider observe "$observe")
    new="$old
{-# RULES \"observe\" forall b. observe True b = False #-}" ;;
  helper-rule)
    same_abi=O0 flags=$no_ww claim_type=$claim_list
    old=$(provider 'observe, always' "$uses_always
$always")
    new="$old
{-# RULES \"always\" always [] = False #-}" ;;
  orphan-rule)
    # The provider adds its first rule on a function of another module. This decides which
    # rules count for an importer, so the ABI hash changes also at -O0.
    same_abi=no flags=$no_ww callee_flags=$no_ww claim_type=$claim_list
    callee="module Callee (always) where
$always"
    old=$(provider observe "import Callee (always)
$uses_always")
    new="$old
{-# RULES \"always\" always [] = False #-}" ;;
  publish)
    same_abi=no
    old=$(provider observe "$observe")
    new=$old
    new_flags=$dependent ;;
  withhold)
    same_abi=no
    flags=$dependent
    old=$(provider 'observe (..)' "$observe")
    new=$(provider observe "$observe") ;;
  appears)
    # The first version has no Core of observe, so the lookup of its table
    # fails. The second version has the Core.
    flags="$omit -fno-write-if-simplified-core"
    new_flags="$omit -fwrite-if-simplified-core"
    old=$(provider observe "$observe")
    new=$old
    claim_import='import Provider (observe)'
    claim_type='Proxy (observe True a) -> Proxy (observe True a)'
    claim_body='claim p = p' ;;
  opaque-swap)
    # The interface of the callee has no body of either function.
    callee='module Callee (first, second) where
first, second :: Bool -> Bool
first b = b
second _ = False'
    callee_flags="$omit -fno-write-if-simplified-core"
    old=$(provider observe 'import Callee (first, second)
observe :: Bool -> Bool -> Bool
observe True _ = True
observe False b = first b')
    new=${old/= first b/= second b} ;;
  method)
    same_abi=any flags=$dependent
    old='module Provider (Observe (..)) where
class Observe a where { observe :: a -> Bool -> Bool; other :: a -> Bool }
instance Observe Bool where { observe _ _ = True; other _ = False }'
    new=${old/observe _ _ = True/observe _ _ = False}
    claim_import='import Provider (Observe (..))'
    claim_type='forall (b :: Bool). Proxy b -> observe b b :~: True' ;;
  instance-added)
    # A more specific instance changes the meaning of a method call.
    same_abi=any flags=$dependent
    old='module Provider (Observe (..)) where
class Observe a where { observe :: a -> Bool; other :: a -> Bool }
instance Observe (Maybe a) where { observe Nothing = True; observe (Just _) = True; other _ = False }'
    new="$old
instance {-# OVERLAPPING #-} Observe (Maybe Bool) where { observe _ = False; other _ = False }"
    claim_import='import Provider (Observe (..))'
    claim_type="forall (b :: Bool). Proxy b -> observe ('Just b) :~: True" ;;
  *) echo "unknown case: $case_name" >&2; exit 2 ;;
esac

libdir=$("$HC" --print-libdir)
pkg() { "$GHC_PKG" --global-package-db "$libdir/package.conf.d" --no-user-package-db "$@"; }
base=$(pkg field base id --simple-output)
fail() { echo "$case_name -$opt: $*" >&2; exit 1; }

register_unit() {
  printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\ndepends: %s\n' \
    "$1" "$1" "$1" "$2" "$PWD" "$1" "$3" | pkg --package-db db register - > /dev/null
}
hc() {
  "$HC" $HC_OPTS -v0 "-$opt" -i -hide-all-packages -package-id "$base" -package-db "$db" \
    -fdiagnostics-color=never "$@"
}
# installed UNIT DIR FLAGS: compile the module in DIR for an installed unit. The
# interface hash covers the source path of a table, so do not let DIR be a part
# of the path. See Note [Source table locations in interfaces] in GHC.Iface.Binary.
installed() {
  local unit=$1 dir=$2; shift 2
  ( cd "$dir" && hc -w -this-unit-id "$unit-0.1" -fno-write-if-self-recomp -outputdir . "$@" -c *.hs )
}
iface_line() { "$HC" --show-iface "$1" | grep "$2"; }

client() { hc -v2 -package-id "$1" --make -no-link -outputdir "$2" "$2/Client.hs" > "$2/$3" 2>&1; }
home_claim() { hc -v2 -package-id provider-0.1 $client_deps --make -no-link -outputdir home home/Claim.hs > "home/$1" 2>&1; }
# GHC compiles a module again if its object file is older than its interface. The
# clock of a virtual machine can step back between the two writes. Give both
# files of each module in DIR the same time.
same_time() { local o; for o in "$1"/*.o; do touch -r "${o%.o}.hi" "$o"; done; }

check() {
  mkdir "$opt"; cd "$opt"
  db=$PWD/db
  pkg init db
  mkdir callee_old callee_new provider_old provider_new callee provider proof forwarding home
  if [ -n "$callee" ]; then
    printf '%s\n' "$callee" > callee_old/Callee.hs
    printf '%s\n' "${new_callee:-$callee}" > callee_new/Callee.hs
    for v in old new; do
      installed callee callee_$v -fwrite-if-simplified-core $callee_flags
    done
    cp callee_old/*.hi callee/
    register_unit callee Callee "$base"
    client_deps="-package-id callee-0.1"
  fi
  printf '%s\n' "$old" > provider_old/Provider.hs
  installed provider provider_old $client_deps -fwrite-if-simplified-core -fno-write-source-equations $flags
  cp provider_old/*.hi provider/
  register_unit provider Provider "$base ${callee:+callee-0.1}"
  if [ -n "$new" ]; then
    printf '%s\n' "$new" > provider_new/Provider.hs
    installed provider provider_new $client_deps -fwrite-if-simplified-core -fno-write-source-equations ${new_flags:-$flags}
    changed=provider
  else
    changed=callee
  fi
  # The two versions must differ in the way that the case describes.
  module=$(basename ${changed}_old/*.hi)
  for v in old new; do iface_line "${changed}_$v/$module" 'ABI hash:' > abi_$v; done
  if cmp -s ${changed}_{old,new}/"$module"; then fail "the two versions are equal"; fi
  case $same_abi in
    yes) cmp -s abi_old abi_new || fail "the ABI hash changed" ;;
    O0)  [ "$opt" != O0 ] || cmp -s abi_old abi_new || fail "the ABI hash changed" ;;
    no)  if cmp -s abi_old abi_new; then fail "the ABI hash did not change"; fi ;;
  esac

  # A proof in an installed unit, a unit that only forwards it, and a home proof.
  printf '%s\nmodule Claim (claim) where\nimport Data.Proxy (Proxy (..))\nimport Data.Type.Equality ((:~:) (Refl))\n%s\nclaim :: %s\n%s\n' \
    "$pragmas" "$claim_import" "$claim_type" "$claim_body" > proof/Claim.hs
  cp proof/Claim.hs home/
  printf 'module Pass (claim) where\nimport Claim (claim)\n' > forwarding/Pass.hs
  installed proof proof -package-id provider-0.1 $client_deps
  register_unit proof Claim "$base provider-0.1"
  installed forwarding forwarding -package-id proof-0.1
  register_unit forwarding Pass "$base proof-0.1"
  for m in Claim Pass; do
    mkdir "$m"
    # The client does not mention observe, so it has no check of its own.
    printf 'module Client where\nimport %s (claim)\nok :: Bool\nok = True\n' "$m" > "$m/Client.hs"
  done

  # Positive control: every client accepts the proof and then has no work.
  each_client() { "$1" proof-0.1 Claim; "$1" forwarding-0.1 Pass; }
  accepts() {
    client "$1" "$2" first.log || { cat "$2/first.log" >&2; fail "$2: the client rejected the first version"; }
    same_time "$2"
    client "$1" "$2" second.log || fail "$2: the second build failed"
    grep -Eq 'Skipping +Client([[:space:]]|$)' "$2/second.log" || fail "$2: the client was not up to date"
  }
  each_client accepts
  home_claim first.log || { cat home/first.log >&2; fail "the home proof is wrong"; }
  same_time home
  home_claim second.log
  grep -Eq 'Skipping +Claim([[:space:]]|$)' home/second.log || fail "the home proof was not up to date"

  cp ${changed}_new/*.hi "$changed/"
  # GHC refuses these proofs today. Look only for that error, so that any other
  # result of the client is an unexpected pass.
  keeps() {
    client "$1" "$2" after.log || true
    if grep -F '[GHC-94237]' "$2/after.log" >&2; then fail "$2: refused after an unrelated change"; fi
  }
  rejects() {
    if client "$1" "$2" after.log; then fail "$2: the incremental client accepted a stale proof"; fi
    grep -Fq '[GHC-94237]' "$2/after.log" || { cat "$2/after.log" >&2; fail "$2: not the expected error"; }
    if hc -fforce-recomp -package-id "$1" -outputdir "$2" -c "$2/Client.hs" > "$2/new.log" 2>&1; then
      fail "$2: a new client accepted a stale proof"; fi
    grep -Fq '[GHC-94237]' "$2/new.log" || { cat "$2/new.log" >&2; fail "$2: not the expected error"; }
  }
  if [ "$verdict" = keep ]; then
    each_client keeps
  else
    # The home proof can still hold, but GHC must check it again.
    home_claim after.log || true
    grep -Eq 'Compiling +Claim([[:space:]]|$)' home/after.log || fail "the home proof was not checked again"
    each_client rejects
  fi
}

for opt in O0 O2; do (check); done
