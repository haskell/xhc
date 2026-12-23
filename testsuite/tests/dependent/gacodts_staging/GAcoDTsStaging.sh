#!/usr/bin/env bash
set -euo pipefail

compiler=$1
libdir=$2
shift 2
flags=(-B"$libdir" -v0 -fforce-recomp -fdiagnostics-color=never "$@")

cat > Effects.hs <<'HASKELL'
{-# LANGUAGE TemplateHaskell #-}
module Effects (markType, marked) where

import Language.Haskell.TH (Q, Type)
import Language.Haskell.TH.Quote (QuasiQuoter(..))
import Language.Haskell.TH.Syntax (runIO)

markType :: Q Type
markType = runIO (appendFile "splice.effects" "type splice\n") >> [t| Bool |]

marked :: QuasiQuoter
marked = QuasiQuoter
  { quoteExp = const (fail "expected a type quasiquote")
  , quotePat = const (fail "expected a type quasiquote")
  , quoteType = const markType
  , quoteDec = const (fail "expected a type quasiquote")
  }
HASKELL

"$compiler" "${flags[@]}" -c Effects.hs

reject() {
    local module=$1 column=$2 result=$3
    cat > "$module.hs" <<HASKELL
{-# LANGUAGE GAcoDTs, TemplateHaskell, QuasiQuotes #-}
module $module where
import Effects
data C where
  obs :: C -> $result
HASKELL

    local status=0
    "$compiler" "${flags[@]}" -c "$module.hs" > "$module.log" 2>&1 || status=$?
    if [[ $status != 1 || -e splice.effects ]] ||
       ! grep -Fq "$module.hs:5:$column: error: [GHC-67213]" "$module.log" ||
       ! grep -Fq 'Type splices and quasiquotes in codata observation signatures are not supported.' "$module.log" ||
       ! grep -Fq 'Use a top-level type synonym.' "$module.log"; then
        cat "$module.log" >&2
        exit 1
    fi
}

reject Direct 15 '$(markType)'
reject Nested 22 '(Maybe $(markType))'
reject Quoted 15 '[marked| |]'

cat > ViaAlias.hs <<'HASKELL'
{-# LANGUAGE GAcoDTs, TemplateHaskell #-}
module ViaAlias where

import Effects (markType)

type Item = $(markType)
$(pure [])

data C where
  obs :: C -> Item

make :: () -> C
obs (make _) = True

value :: Bool
value = obs (make ())
HASKELL

"$compiler" "${flags[@]}" -dcore-lint -dstg-lint -c ViaAlias.hs
printf 'type splice\n' > expected.effects
diff -u expected.effects splice.effects
