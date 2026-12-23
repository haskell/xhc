#!/usr/bin/env bash
# run.sh: compile a module, edit it, and compile it again with -freuse-definitions. The result must be the same as that
# of a new build with the flag: the exit status, the messages, and the whole interface with its usages.
# Print for each edit the result and the functions that GHC reused. After a type error, GHC writes no dump. The cases B and C
# edit the module Base, and M only moves. C uses -c, and C-MOVED does not edit Base. Module P has a function with a position in its Core. Only
# the object file shows the position.
set -uo pipefail
HC=$1; OPTS=$2; here=$PWD; export HC OPTS here

# The local cache must survive an edit with unchanged ABI. An importer skips
# even a truncated cache. When the producer recompiles, it must check again.
(
  set -e
  mkdir field
  cd field
  ghc() { "$HC" $OPTS -v0 -package-env - "$@"; }
  check_field() {
    ghc --show-iface M.hi > iface
    test "$(grep -cF 'ghc.reusable-definitions.v1' iface)" = "$1"
    test ! -e M.defs
  }
  recompile() {
    echo "-- $1" >> M.hs
    ghc -c M.hs -freuse-definitions -ddump-reused-definitions -fno-force-recomp > dump 2>&1
    grep -qF "kept: $2," dump
    check_field 1
  }
  cat > M.hs <<'EOF'
{-# LANGUAGE DependentTypes #-}
module M where
kept :: Bool -> Bool
kept x = x
EOF
  # A module with no eligible function still records the mode. Switch
  # without editing either source. Both modules must rebuild on each
  # switch, even when the driver ignores optimisation changes.
  echo 'module NoRows where { data Token = Token }' > NoRows.hs
  build() {
    ghc --make -no-link -v1 -fignore-optim-changes -ddump-reused-definitions \
      -fno-force-recomp "$1" M.hs NoRows.hs > "$2.log" 2>&1
    test -s M.o
    test -s NoRows.o
    ghc --show-iface NoRows.hi > no-rows.iface
    test "$(grep -cF 'ghc.reusable-definitions.v1' no-rows.iface)" = 0
  }
  build -fno-reuse-definitions first
  check_field 0
  for mode in -freuse-definitions -fno-reuse-definitions -freuse-definitions; do
    build "$mode" switch
    grep -Eq 'Compiling M .*Flags changed' switch.log
    grep -Eq 'Compiling NoRows .*Flags changed' switch.log
    if [ "$mode" = -freuse-definitions ]; then
      grep -qF 'kept: can be stored,' switch.log
      check_field 1
    else
      check_field 0
    fi
    build "$mode" unchanged
    if grep -Fq 'Compiling ' unchanged.log; then cat unchanged.log; exit 1; fi
  done
  # With reuse still on, an edit can reuse kept. NoRows stays up to date.
  printf 'added :: Bool -> Bool\nadded x = x\n' >> M.hs
  build -freuse-definitions edit
  grep -qF 'kept: reused,' edit.log
  grep -qF 'added: can be stored,' edit.log
  if grep -Fq 'Compiling NoRows' edit.log; then cat edit.log; exit 1; fi

  # See Note [Reuse and inferred siblings] in GHC.Tc.Reuse.GroupHash.
  # Changing a fixes a different type for x. The old RHS of b is invalid.
  cat > Mono.hs <<'EOF'
{-# LANGUAGE MonomorphismRestriction #-}
module Mono where
x = 1
a :: Int
a = x
b :: Int
b = x
EOF
  mono() {
    ghc -c Mono.hs -freuse-definitions -ddump-reused-definitions -fno-force-recomp > mono.log 2>&1
  }
  change_type() {
    mono
    sed 's/^a :: Int$/a :: Integer/' Mono.hs > edited.hs
    mv edited.hs Mono.hs
    if mono; then exit 1; fi
    grep -qF 'GHC-83865' mono.log
  }
  change_type

  # A generated selector can also expose the inferred type of x.
  cat > Mono.hs <<'EOF'
{-# LANGUAGE MonomorphismRestriction, PatternSynonyms, ViewPatterns #-}
module Mono where
x = 1
a :: Int
a = x
pattern Pick {pick} <- (const x -> pick)
b :: Int
b = pick ()
EOF
  change_type

  # A signed caller reaches an inferred function through a signed helper.
  # A separate function can still use a shared signature.
  cat > Mono.hs <<'EOF'
module Mono where
inferred u = u
helper :: Bool -> Bool
helper u = inferred u
caller :: Bool -> Bool
caller u = helper u
yes, no :: Bool
yes = True
no = False
kept :: Bool -> (Bool, Bool)
kept _ = (yes, no)
branched :: Bool -> Bool
branched u = if u then yes else no
EOF
  mono
  echo '-- edit' >> Mono.hs
  mono
  grep -qF 'helper: not stored:' mono.log
  grep -qF 'caller: not stored:' mono.log
  grep -qF 'kept: reused,' mono.log
  grep -qF 'branched: not stored: its Core has a linear case or let' mono.log

  # The type checker selects first after the renamer expands x.first.
  cat > Dot.hs <<'EOF'
{-# LANGUAGE DataKinds, DependentTypes, KindSignatures, OverloadedRecordDot #-}
module GHC.Sigma where
data Sigma = S
data Out (x :: Sigma) = MkOut
first :: foreach (x :: Sigma) -> Out x
first _ = MkOut
b :: foreach (x :: Sigma) -> Out x
b x = x.first
caller :: foreach (x :: Sigma) -> Out x
caller x = b x
kept :: Bool -> Bool
kept x = x
EOF
  dot() {
    ghc -c Dot.hs -freuse-definitions -ddump-reused-definitions -fno-force-recomp > dot.log 2>&1
  }
  dot
  echo '-- edit' >> Dot.hs
  dot
  grep -qF 'b: not stored: its source has no hash' dot.log
  grep -qF 'caller: not stored: its source has no hash' dot.log
  grep -qF 'kept: reused,' dot.log
  sed -e '/^first ::/s/-> Out x$/-> Maybe (Out x)/' -e 's/^first _ = MkOut$/first _ = Nothing/' Dot.hs > edited.hs
  mv edited.hs Dot.hs
  if dot; then exit 1; fi
  grep -qF 'GHC-83865' dot.log

  # Switch back in one-shot mode before checking damaged caches.
  ghc -c M.hs -fno-reuse-definitions
  check_field 0
  recompile cold 'can be stored'
  recompile warm reused
  # The final byte is part of the checksum. Corrupt it without changing
  # the length. The previous interface and its usages still read normally.
  end=$(( $(wc -c < M.hi) - 1 ))
  printf X | dd of=M.hi bs=1 seek="$end" conv=notrunc 2>/dev/null
  check_field 1
  recompile corrupt 'can be stored'
  dd if=M.hi of=short.hi bs=1 count="$(( $(wc -c < M.hi) - 1 ))" 2>/dev/null
  mv short.hi M.hi
  echo 'module Client where { import M; client = kept True }' > Client.hs
  ghc -c Client.hs -freuse-definitions
  recompile truncated 'can be stored'
  # Disabling the recompilation record disables the cache. It must leave
  # the per-function constraint solving of -freuse-definitions in place.
  echo '-- omit the recompilation record' >> M.hs
  ghc -c M.hs -freuse-definitions -fno-write-if-self-recomp -ddump-reused-definitions -fno-force-recomp > dump 2>&1
  grep -qF 'kept: can be stored,' dump
  check_field 0

  # The renamer keeps a declaration mode in the parsed signature.
  # A change of that mode must invalidate the definition. The source
  # location of an unused proof must survive each compilation.
  cat > Modes.in <<'EOF'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash, TypeOperators #-}
module Modes where
import GHC.Exts (requires#)
data IsTrue (b :: Bool) where
  IsTrue :: IsTrue True
changed :: %MODE Bool
changed = True
kept :: Bool -> Bool
kept x = x
forgotten :: forall (b :: Bool). IsTrue b %L -> Bool
forgotten _p = True
marked :: forall (b :: Bool). IsTrue b %L -> Bool
marked p = requires# p True
EOF
  for mode in %P %L ''; do
    sed "s/%MODE/$mode/" Modes.in > Modes.hs
    ghc -c Modes.hs -v1 -freuse-definitions -ddump-reused-definitions -dcore-lint -fno-force-recomp > dump 2>&1
    grep -qF 'changed: can be stored,' dump
    test "$(grep -cF 'it protects nothing' dump)" = 1
    if [ "$mode" != %P ]; then grep -qF 'kept: reused,' dump; fi
  done

  # Only the default mode changes. The signature has no mode marker.
  echo 'module Defaults where { one :: Bool; one = True }' > Defaults.hs
  for extension in LogicalData Logical; do
    ghc -c Defaults.hs -X"$extension" -freuse-definitions -ddump-reused-definitions -fno-force-recomp > dump 2>&1
    grep -qF 'one: can be stored,' dump
  done

  # A new TOTAL pragma checks the unchanged callee for the first time.
  # COMPLETE can hide a missing constructor even when the source has
  # no constructor pattern. Check the original diagnostic in each case.
  late() {
    local mod=$1 expected=$2
    shift 2
    local flags=(-freuse-definitions -ftotality-scope=logical -fwrite-totality
                 -Wno-incomplete-patterns -ddump-reused-definitions -fno-force-recomp)
    printf 'kept :: Bool -> Bool\nkept x = x\n' >> "$mod.hs"
    ghc -c "$mod.hs" "${flags[@]}" > dump 2>&1
    printf '%s\n' '{-# TOTAL use #-}' "$@" >> "$mod.hs"
    if ghc -c "$mod.hs" "${flags[@]}" > dump 2>&1; then exit 1; fi
    grep -qF 'GHC-92844' dump
    grep -qF "$expected" dump
    grep -qF 'kept: reused,' dump
  }
  cat > Late.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Late where
pick :: %P Bool -> Bool
pick True = True
use :: %P Bool -> Bool
use x = pick x
EOF
  late Late 'missing cases: False'
  cat > Indexed.hs <<'EOF'
{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, LogicalTypes #-}
module Indexed where
data T (b :: Bool) where
  A :: T False
  B :: T True
{-# COMPLETE A #-}
pick :: %P T True -> Bool
pick x = case x of {}
use :: %P T True -> Bool
use x = pick x
EOF
  late Indexed 'missing cases: B'

  # In one-shot mode the imported COMPLETE set is in the external
  # package state. It suppresses the warning but cannot establish TOTAL.
  cat > IndexAPI.hs <<'EOF'
{-# LANGUAGE DataKinds, GADTs #-}
module IndexAPI where
data T (b :: Bool) where
  A :: T False
  B :: T True
{-# COMPLETE A #-}
EOF
  ghc -c IndexAPI.hs
  cat > IndexClient.in <<'EOF'
{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, LogicalTypes #-}
module IndexClient where
import IndexAPI
pick :: %P T True -> Bool
pick x = case x of {}
use :: %P T True -> Bool
use x = pick x
EOF
  cp IndexClient.in IndexClient.hs
  echo '{-# TOTAL use #-}' >> IndexClient.hs
  for opt in -O0 -O1; do
    if ghc -c IndexClient.hs "$opt" -fno-reuse-definitions -ftotality-scope=logical \
           -fwrite-totality -Wincomplete-patterns > dump 2>&1; then exit 1; fi
    grep -qF 'GHC-92844' dump
    grep -qF 'missing cases: B' dump
    if grep -qF 'GHC-62161' dump; then exit 1; fi
    test ! -e IndexClient.hi
  done
  # A new, unrelated incomplete match forces the private coverage pass.
  # The unchanged caller still needs the original patterns of pick.
  cp IndexClient.in IndexClient.hs
  late IndexClient 'missing cases: B' 'sibling :: %P Bool -> Bool' 'sibling True = True'

  cat > StrictField.hs <<'EOF'
{-# LANGUAGE DependentTypes, EmptyCase, LogicalTypes #-}
module StrictField where
import Data.Void (Void)
data T = A !Void | B
{-# COMPLETE A #-}
pick :: %P T -> Bool
pick x = case x of {}
use :: %P T -> Bool
use x = pick x
EOF
  late StrictField 'missing cases: B'
  cat > Selector.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Selector where
data T = A { field :: Bool } | B
{-# COMPLETE A #-}
pick :: %P T -> Bool
pick t = field t
use :: %P T -> Bool
use t = pick t
EOF
  late Selector 'uses the partial field selector'

  # With rewrite rules, the program uses build and the private check
  # needs the list constructors. Without rules the same Core serves both.
  for rules in -fenable-rewrite-rules -fno-enable-rewrite-rules; do
    cat > LateList.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module LateList where
pick :: %P Bool -> [Bool]
pick x = [x]
use :: %P Bool -> [Bool]
use x = pick x
EOF
    flags=(-c LateList.hs -O1 "$rules" -freuse-definitions -ftotality-scope=logical
           -fwrite-totality -ddump-reused-definitions -fno-force-recomp)
    ghc "${flags[@]}" > dump 2>&1
    echo '{-# TOTAL use #-}' >> LateList.hs
    ghc "${flags[@]}" -dcheck-reused-definitions -fno-force-recomp > dump 2>&1
    if [ "$rules" = -fno-enable-rewrite-rules ]; then grep -qF 'pick: reused,' dump; fi
  done

  # COMPLETE cannot prove coverage. A solved implication can still
  # report a redundant constraint. Both warnings must survive an edit.
  cat > Complete.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Complete where
data T = A | B
{-# COMPLETE A #-}
f :: %P T -> Bool
f A = True
EOF
  cat > Redundant.hs <<'EOF'
{-# LANGUAGE LogicalTypes #-}
module Redundant where
f :: %P Eq a => a -> a
f x = x
EOF
  warning() {
    local mod=$1 code=$2
    shift 2
    printf 'kept :: Bool -> Bool\nkept x = x\n' >> "$mod.hs"
    for pass in first edited; do
      echo "-- $pass" >> "$mod.hs"
      ghc -c "$mod.hs" -freuse-definitions -ddump-reused-definitions "$@" -fno-force-recomp > dump 2>&1
      grep -qF "$code" dump
    done
    grep -qF 'kept: reused,' dump
  }
  warning Complete GHC-92842 -ftotality-scope=all -fwrite-totality -ddump-totality -Wnon-total-bindings
  warning Redundant GHC-30606 -Wredundant-constraints
)
if [ "$?" != 0 ]; then echo "Interface cache check failed"; exit 1; fi

edited() { # DIR MODULE EDIT...: the sources with the edits
  mkdir -p "$1"; cp "$here/edits/Base.hs" "$1/"; local dir=$1 mod=$2; shift 2
  { sed -n 1p "$here/edits/$mod.hs"; echo "#define VERSION $*"; for e in "$@"; do echo "#define $e"; done
    [ $# != 0 ] || echo "#define UNCHANGED"
    # CPP keeps the line numbers of a block that it skips, so MOVED adds lines here.
    case " $* " in *" MOVED "*) printf '\n\n\n' ;; esac
    sed -n '2,$p' "$here/edits/$mod.hs"; } > "$dir/$mod.hs"; }

# With -c, a dump flag turns on -fforce-recomp, and then GHC reuses nothing.
compile() { # DIR MODULE LOG FLAG...: compile the module in the directory, with -c if 'oneshot' is set
  (cd "$1" && mod=$2 && log=$3 && shift 3 && {
    ghc() { "$HC" $OPTS -v0 -no-link -package-env - -outputdir out "$@"; }
    if [ -n "${oneshot:-}" ]; then ghc -c "$@" -fno-force-recomp Base.hs && ghc -c "$@" -fno-force-recomp "$mod.hs"; else ghc --make "$@" "$mod.hs"; fi > "$log" 2>&1
    echo $? > "$log.exit"; }); }

interface() { # DIR MODULE: the interface, and the positions in the object file
  (cd "$1" && [ ! -e "out/$2.hi" ] || { "$HC" --show-iface "out/$2.hi" 2>&1; grep -ao "$2\.hs:[0-9(][-0-9:,()]*|[a-z]* [a-z]*" "out/$2.o"; }); }
export -f edited compile interface

one() { # MODULE-EDIT
  local case=$1 mod=${1%%-*} edit=${1#*-} reuse="-freuse-definitions" dump="-ddump-reused-definitions -ddump-to-file"
  local base="" oneshot=""
  case $mod in B|C) [ "$mod" = B ] || oneshot=yes; [ "$edit" = MOVED ] || { base=$edit; edit=MOVED; }; mod=M ;; esac
  [ "$mod" = M ] || reuse="$reuse -O1"
  edited "$case/again" "$mod"; compile "$case/again" "$mod" first $reuse $dump; cp -r "$case/again" "$case/compared"
  rm -f "$case/again"/out/*.dump-reused-definitions
  for d in again compared new; do edited "$case/$d" "$mod" "$edit"; [ -z "$base" ] || edited "$case/$d" Base "$base"; done
  compile "$case/again" "$mod" log $reuse $dump
  compile "$case/compared" "$mod" log $reuse $dump -dcheck-reused-definitions
  compile "$case/new" "$mod" log $reuse
  local same=yes
  [ "$(cat "$case/again/first.exit")" = 0 ] || same="NO: first build"
  cmp -s "$case/again/log.exit" "$case/new/log.exit" || same="NO: exit status"
  cmp -s "$case/again/log" "$case/new/log" || same="NO: messages"
  cmp -s "$case/compared/log.exit" "$case/new/log.exit" || same="NO: comparison"
  # After an error, the interface is that of the last good build.
  if [ "$(cat "$case/new/log.exit")" = 0 ]; then cmp -s <(interface "$case/again" "$mod") <(interface "$case/new" "$mod") || same="NO: interface"; fi
  local reused="no dump" file
  for file in "$case/again/out/$mod".*dump-reused-definitions; do
    [ ! -e "$file" ] || reused=$(sed -nE 's/^ *([^ :]+): reused,.*/\1/p' "$file" | paste -sd ' ' -); done
  printf '%s: exit %s, as a new build: %s, reused:%s\n' "$case" "$(cat "$case/again/log.exit")" "$same" "${reused:+ $reused}" > "$case/result"
}
export -f one
cases="M-NOTHING M-EDIT M-ADDED M-MOVED M-METHOD M-SYNONYM M-LOOP M-EXPORTS P-EDIT P-MOVED B-FALSE B-TRUE C-FALSE C-MOVED"
printf '%s\n' $cases | xargs -P 4 -I{} bash -c 'one {}'
for c in $cases; do cat "$c/result"; done
