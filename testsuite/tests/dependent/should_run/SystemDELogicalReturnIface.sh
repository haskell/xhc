#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD
base_flags=(-B"$libdir" -v0 -package-env - -no-user-package-db
            -fdiagnostics-color=never -dcore-lint -dstg-lint)

write_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Prov
  ( copy (..), copyCase (..), notL (..)
  , partial (..), partialBranch (..), recCopy (..)
  , opaqueCopy (..), termCopy (..), trustedCopy (..)
  ) where

import GHC.TerminationMode (L)

copy :: Bool %L -> Maybe Bool
copy b = Just b

copyCase :: Bool %L -> Maybe Bool
copyCase b = case b of
  True  -> Just True
  False -> Nothing

notL :: Bool %L -> Bool
notL b = case b of
  True  -> False
  False -> True

partial :: Bool %L -> Maybe Bool
partial b = if b then Just undefined else Nothing

partialBranch :: Bool %L -> Maybe Bool
partialBranch b = case b of
  True  -> Just True
  False -> error "partial branch"

recCopy :: Bool %L -> Maybe Bool
recCopy b = case b of
  True  -> Just True
  False -> recCopy False

{-# OPAQUE opaqueCopy #-}
opaqueCopy :: Bool %L -> Maybe Bool
opaqueCopy b = Just b

{-# TERMINATING termCopy #-}
termCopy :: Bool %L -> Maybe Bool
termCopy b = Just b

{-# TRUSTED trustedCopy #-}
trustedCopy :: Bool %L -> Maybe Bool
trustedCopy b = Just b
HASKELL
}

write_ruled_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module RuledProv (ruledCopy (..)) where

import GHC.TerminationMode (L)

{-# NOINLINE ruledCopy #-}
ruledCopy :: Bool %L -> Maybe Bool
ruledCopy b = Just b

{-# RULES "ruledCopy/bad" ruledCopy True = Just undefined #-}
HASKELL
}

write_client() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import Prov (copy (..), copyCase (..), notL (..))

takesMaybe :: Maybe Bool %L -> Bool
takesMaybe mb = case mb of
  Nothing -> False
  Just b  -> b

checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy

erasedCopy :: forall (b %L :: Bool). Proxy (copy b)
erasedCopy = checked @(copy b)

erasedNested :: forall (b %L :: Bool). Proxy (copy (notL b))
erasedNested = checked @(copy (notL b))

erasedCase :: forall (b %L :: Bool). Proxy (copyCase b)
erasedCase = checked @(copyCase b)

retainedCopy :: foreach (b %L :: Bool) -> Proxy (copy b)
retainedCopy b = checked @(copy b)

useValues :: Bool %L -> (Bool, Bool, Bool)
useValues b =
  ( takesMaybe (copy b)
  , takesMaybe (copyCase b)
  , takesMaybe (copy (notL b))
  )

main :: IO ()
main = print
  ( useValues True
  , useValues False
  , erasedCopy @'True
  , erasedNested @'True
  , erasedCase @'False
  , checked @(copy 'True)
  , retainedCopy False
  )
HASKELL
}

for opt in O0 O2; do
    here="$scratch/$opt"
    mkdir -p "$here/prov" "$here/ifaces" "$here/client" "$here/neg"
    write_provider "$here/prov/Prov.hs"
    extra=()
    if [[ $opt == O0 ]]; then
        extra+=(-fomit-interface-pragmas)
    fi
    "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" "${extra[@]}" \
        -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/Prov.hs"

    # Hide provider source completely before checking interface and client.
    rm -f "$here/prov/Prov.hs"

    "$ghc" -B"$libdir" --show-iface "$here/ifaces/Prov.hi" > "$here/prov.iface"
    for ok_fn in copy copyCase notL; do
        awk -v fn="$ok_fn" '
          $1 == fn && $2 == "::" { in_decl=1; next }
          in_decl && /^[0-9a-f]{32}$/ { in_decl=0 }
          in_decl && /LogicalResult: certified/ { found=1 }
          END { exit (found ? 0 : 1) }
        ' "$here/prov.iface" || { echo "Expected LogicalResult: certified for $ok_fn ($opt)" >&2; exit 1; }
    done
    for bad_fn in partial partialBranch recCopy opaqueCopy termCopy trustedCopy; do
        awk -v fn="$bad_fn" '
          $1 == fn && $2 == "::" { in_decl=1; next }
          in_decl && /^[0-9a-f]{32}$/ { in_decl=0 }
          in_decl && /LogicalResult: certified/ { bad=1 }
          END { exit (bad ? 1 : 0) }
        ' "$here/prov.iface" || { echo "Unexpected LogicalResult: certified for $bad_fn ($opt)" >&2; exit 1; }
    done

    write_client "$here/client/Client.hs"
    (
        cd "$here/client"
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -c Client.hs
        "$ghc" "${base_flags[@]}" Client.o "$here/ifaces/Prov.o" -o client
        ./client
    )

    reject() {
        local name=$1 code=$2 status=0
        shift 2
        cat > "$here/neg/$name.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -fno-code "$@" \
            -c "$here/neg/$name.hs" > "$here/neg/$name.log" 2>&1 || status=$?
        if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$here/neg/$name.log"; then
            cat "$here/neg/$name.log" >&2
            printf 'FAIL %s (%s): expected [%s], got exit %s\n' "$name" "$opt" "$code" "$status" >&2
            return 1
        fi
    }

    reject_any() {
        local name=$1 status=0
        shift 1
        cat > "$here/neg/$name.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -fno-code "$@" \
            -c "$here/neg/$name.hs" > "$here/neg/$name.log" 2>&1 || status=$?
        if [[ $status != 1 ]]; then
            cat "$here/neg/$name.log" >&2
            printf 'FAIL %s (%s): expected rejection (exit 1), got exit %s\n' "$name" "$opt" "$status" >&2
            return 1
        fi
    }

    for bad_fn in partial partialBranch recCopy opaqueCopy termCopy trustedCopy; do
        reject "val-$bad_fn" GHC-89317 <<HASKELL
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import Prov ($bad_fn)
takes :: Maybe Bool %L -> Bool
takes mb = case mb of { Nothing -> False; Just b -> b }
bad :: Bool %L -> Bool
bad b = takes ($bad_fn b)
HASKELL
    done

    for bad_fn in opaqueCopy termCopy trustedCopy; do
        reject "erased-$bad_fn" GHC-43987 <<HASKELL
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import Prov ($bad_fn)
checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy
bad :: forall (b %L :: Bool). Proxy ($bad_fn b)
bad = checked @($bad_fn b)
HASKELL
    done

    for bad_fn in partial partialBranch recCopy; do
        reject_any "erased-$bad_fn" <<HASKELL
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import Prov ($bad_fn)
checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy
bad :: forall (b %L :: Bool). Proxy ($bad_fn b)
bad = checked @($bad_fn b)
HASKELL
    done

    if [[ $opt == O0 ]]; then
        write_ruled_provider "$here/prov/RuledProv.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -O0 -fomit-interface-pragmas \
            -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/RuledProv.hs"
        rm -f "$here/prov/RuledProv.hs"
        "$ghc" -B"$libdir" --show-iface "$here/ifaces/RuledProv.hi" > "$here/ruled.iface"
        awk '
          $1 == "ruledCopy" && $2 == "::" { in_decl=1; next }
          in_decl && /^[0-9a-f]{32}$/ { in_decl=0 }
          in_decl && /LogicalResult: certified/ { bad=1 }
          END { exit (bad ? 1 : 0) }
        ' "$here/ruled.iface" || { echo "Unexpected LogicalResult: certified for ruledCopy (O0)" >&2; exit 1; }
        reject "val-ruledCopy-O0" GHC-89317 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import RuledProv (ruledCopy)
takes :: Maybe Bool %L -> Bool
takes mb = case mb of { Nothing -> False; Just b -> b }
bad :: Bool %L -> Bool
bad b = takes (ruledCopy b)
HASKELL
        reject "erased-ruledCopy-O0" GHC-70565 <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import RuledProv (ruledCopy)
checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy
bad :: forall (b %L :: Bool). Proxy (ruledCopy b)
bad = checked @(ruledCopy b)
HASKELL
    fi

    if [[ $opt == O2 ]]; then
        write_ruled_provider "$here/prov/RuledProv.hs"
        ruled_o2_status=0
        "$ghc" "${base_flags[@]}" -fforce-recomp -O2 -hidir "$here/neg" -odir "$here/neg" \
            -c "$here/prov/RuledProv.hs" > "$here/neg/ruled-prov-O2.log" 2>&1 || ruled_o2_status=$?
        if [[ $ruled_o2_status != 1 ]] || ! grep -Fq '[GHC-51063]' "$here/neg/ruled-prov-O2.log"; then
            cat "$here/neg/ruled-prov-O2.log" >&2
            echo "FAIL ruled-prov-O2: expected [GHC-51063], got exit $ruled_o2_status" >&2
            exit 1
        fi
        reject "client-rule-val" GHC-83605 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import Prov (copy)
{-# RULES "client/bad-val" copy True = Just undefined #-}
takes :: Maybe Bool %L -> Bool
takes mb = case mb of { Nothing -> False; Just b -> b }
bad :: Bool %L -> Bool
bad b = takes (copy b)
HASKELL
        reject "client-rule-erased" GHC-83605 <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import Prov (copy)
{-# RULES "client/bad-erased" copy True = Just undefined #-}
checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy
bad :: forall (b %L :: Bool). Proxy (copy b)
bad = checked @(copy b)
HASKELL
    fi
    echo "PASS source-hidden logical return values ($opt)"
done

# Body-only recompilation invalidation (WITHOUT -fforce-recomp) at -O0 and -O2.
for opt in O0 O2; do
    recomp="$scratch/recomp-$opt"
    mkdir -p "$recomp"
    cat > "$recomp/RecompProv.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module RecompProv (copy (..)) where
import GHC.TerminationMode (L)

copy :: Bool %L -> Maybe Bool
copy b = Just b
HASKELL
    cat > "$recomp/RecompValClient.hs" <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module RecompValClient (useCopy) where
import GHC.TerminationMode (L)
import RecompProv (copy (..))

takes :: Maybe Bool %L -> Bool
takes mb = case mb of
  Nothing -> False
  Just b  -> b

useCopy :: Bool %L -> Bool
useCopy b = takes (copy b)
HASKELL
    cat > "$recomp/RecompErasedClient.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module RecompErasedClient (useErased) where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
import RecompProv (copy (..))

checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy

useErased :: forall (b %L :: Bool). Proxy (copy b)
useErased = checked @(copy b)
HASKELL

    (
        cd "$recomp"
        extra=()
        if [[ $opt == O0 ]]; then
            extra+=(-fomit-interface-pragmas)
        fi
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompValClient.hs RecompErasedClient.hs
        "$ghc" -B"$libdir" --show-iface RecompProv.hi | grep -B1 -E '^  (copy|T:copy) ::' > abi-before.txt

        # Body-only edit keeping the exact same type signature.
        cat > RecompProv.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module RecompProv (copy (..)) where
import GHC.TerminationMode (L)

copy :: Bool %L -> Maybe Bool
copy b = if b then Just undefined else Nothing
HASKELL
        touch -d '+5 seconds' RecompProv.hs

        # Recompile WITHOUT -fforce-recomp: provider ABI must change and clients must fail!
        status_val=0
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompValClient.hs > val-recomp.log 2>&1 || status_val=$?
        if [[ $status_val != 1 ]] || ! grep -Fq '[GHC-89317]' val-recomp.log; then
            cat val-recomp.log >&2
            echo "FAIL body-only invalidation for value client ($opt), exit $status_val" >&2
            exit 1
        fi

        "$ghc" -B"$libdir" --show-iface RecompProv.hi | grep -B1 -E '^  (copy|T:copy) ::' > abi-after.txt
        if cmp -s abi-before.txt abi-after.txt; then
            echo "FAIL expected RecompProv.hi ABI hash change after body-only edit ($opt)" >&2
            exit 1
        fi

        status_erased=0
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompErasedClient.hs > erased-recomp.log 2>&1 || status_erased=$?
        if [[ $status_erased != 1 ]]; then
            cat erased-recomp.log >&2
            echo "FAIL body-only invalidation for erased client ($opt), exit $status_erased" >&2
            exit 1
        fi
    )
    echo "PASS body-only recompilation invalidation ($opt)"
done

# An unrelated retained proof can leave an ordinary pattern failure in Core.
# Only an exhaustive match can retain its legacy result certificate.
for opt in O0 O2; do
    for form in exhaustive partial function-bottom; do
        dir="$scratch/retained-match-$opt-$form"
        mkdir -p "$dir/provider" "$dir/client"
        {
            cat <<'HASKELL'
{-# LANGUAGE DependentTypes #-}
module RetainedMatch (Small(..), choose (..)) where

import Data.Type.Equality ((:~:)(Refl))

data Small = One | Two

choose :: Small -> Maybe Small -> Small
choose _ (Just x) = x
choose One Nothing = One
HASKELL
            case $form in
                exhaustive) printf '%s\n' 'choose Two Nothing = Two' ;;
                partial) ;;
                function-bottom) printf '%s\n' 'choose Two Nothing = seq (error "function WHNF" :: Small -> Small) Two' ;;
            esac
            cat <<'HASKELL'

retainedEquality :: foreach (a :: Bool) -> a :~: a
retainedEquality _a = Refl
HASKELL
        } > "$dir/provider/RetainedMatch.hs"
        cat > "$dir/client/RetainedMatchClient.hs" <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module RetainedMatchClient where

import RetainedMatch (Small(..), choose)

uses :: Small %L -> Bool
uses _x = True

closed :: Bool
closed = uses (choose Two Nothing)

fromLogical :: Small %L -> Bool
fromLogical x = uses (choose x Nothing)
HASKELL
        "$ghc" "${base_flags[@]}" -"$opt" -c -fforce-recomp -fwrite-totality -fomit-interface-pragmas \
            -hidir "$dir/client" -odir "$dir/client" "$dir/provider/RetainedMatch.hs"
        mv "$dir/provider/RetainedMatch.hs" "$dir/provider/RetainedMatch.source"
        (
            cd "$dir/client"
            status=0
            "$ghc" "${base_flags[@]}" -"$opt" -c -i -i. RetainedMatchClient.hs > result.log 2>&1 || status=$?
            case $form in
                exhaustive) test "$status" = 0 && test ! -s result.log ;;
                *) test "$status" = 1 && test "$(grep -F -c '[GHC-89317]' result.log)" = 2 ;;
            esac || { cat result.log >&2; exit 1; }
        )
    done
    echo "PASS retained proof with exhaustive and partial matches ($opt)"
done
