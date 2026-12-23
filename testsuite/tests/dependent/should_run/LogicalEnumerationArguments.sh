#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)
lint_flags=(-dcore-lint -dstg-lint)
scratch=$PWD
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client" "$here/interfaces"
    cp LogicalEnumerationProvider.hs "$here/provider/"
    cp LogicalEnumerationArguments.hs "$here/client/"
    (
        cd "$here/provider"
        "$ghc" "${flags[@]}" "${lint_flags[@]}" -"$opt" -fno-write-source-equations -fomit-interface-pragmas \
            -hidir "$here/interfaces" -odir "$here/interfaces" -c LogicalEnumerationProvider.hs
    )
    (
        cd "$here/client"
        # Provider is compiled with -fno-write-source-equations, so local
        # helper source tables calling its withheld functions warn otherwise.
        "$ghc" "${flags[@]}" "${lint_flags[@]}" -"$opt" -Wno-exported-body-uses-withheld \
            -i"$here/interfaces" -c LogicalEnumerationArguments.hs
        "$ghc" "${flags[@]}" "${lint_flags[@]}" "$here/interfaces/LogicalEnumerationProvider.o" LogicalEnumerationArguments.o -o control
        ./control
    )
done

mkdir diagnostics
cd diagnostics
bool_operand_message='A logical argument of type Bool needs evidence that its value is finite.'
reject() {
    local name=$1 message=$2 status=0
    shift 2
    {
        printf '{-# LANGUAGE DependentTypes, LogicalTypes, PatternSynonyms #-}\nmodule Reject where\n'
        printf 'import GHC.TerminationMode (L)\nimport qualified LogicalEnumerationProvider as Paint\n'
        cat
    } > Reject.hs
    "$ghc" "${flags[@]}" "$@" -i"$scratch/O0/interfaces" -fno-code -c Reject.hs > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$name.log" || ! grep -Fq "$message" "$name.log"; then
        cat "$name.log" >&2
        printf 'Unexpected result for %s (exit %s)\n' "$name" "$status" >&2
        return 1
    fi
}

reject ordinary-binder 'A logical argument must be a nullary constructor' <<'HASKELL'
bad :: Paint.Colour -> Bool
bad colour = Paint.isRed colour
HASKELL
reject other-constructor 'A logical argument must be a nullary constructor' <<'HASKELL'
data Other = Red
bad :: Bool
bad = Paint.isRed Red
HASKELL
reject pattern-synonym 'A logical argument must be a nullary constructor' <<'HASKELL'
pattern Crimson = Paint.Red
bad :: Bool
bad = Paint.isRed Crimson
HASKELL
# The two-argument spine of id leaves the underlying static check in use.
reject computed-operand "$bool_operand_message" <<'HASKELL'
bad :: Bool
bad = (id Paint.acceptsBool) (Paint.isRed Paint.Red)
HASKELL
reject opaque-parameter-field 'A logical arrow requires a closed structural argument type' <<'HASKELL'
bad :: Maybe (Bool -> Bool) %L -> Bool
bad _ = True
HASKELL
reject nonuniform-recursion 'A logical arrow requires a closed structural argument type' <<'HASKELL'
data Swap a b = Stop | Next (Swap b a)
bad :: Swap Bool [Bool] %L -> Bool
bad _ = True
HASKELL
reject computed-enumeration-operand 'A logical argument must be a nullary constructor' <<'HASKELL'
bad :: Bool
bad = Paint.isRed (Paint.paint True)
HASKELL
reject ordinary-guard 'A logical argument must be a nullary constructor' <<'HASKELL'
bad :: Bool -> Bool
bad b = Paint.isRed (if b then Paint.Red else Paint.Green)
HASKELL
reject partial-alternative 'A logical argument must be a nullary constructor' <<'HASKELL'
bad :: Bool
bad = Paint.isRed (if True then Paint.Red else error "partial branch")
HASKELL
reject rebound-conditional 'A logical argument must be a nullary constructor' -XRebindableSyntax <<'HASKELL'
import Prelude
ifThenElse :: Bool -> a -> a -> a
ifThenElse _ _ _ = error "custom conditional"
bad :: Bool
bad = Paint.isRed (if True then Paint.Red else Paint.Green)
HASKELL
reject computed-parameterized-result 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.maybeFlag (Paint.partialOptional False)
HASKELL
reject polymorphic-result 'a result type with no quantifier or constraint' -XRankNTypes <<'HASKELL'
bad :: Paint.Colour %L -> (forall a. a -> a)
bad _ = id
HASKELL
reject programmatic-structural-result 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.acceptsPacket (Paint.partialPacket True)
HASKELL
reject nested-retained-argument "$bool_operand_message" <<'HASKELL'
import Data.Proxy (Proxy(..))

witness :: foreach (b :: Bool) -> Proxy b
witness _ = Proxy

bad :: (Bool -> Bool %L -> Bool) -> Bool -> ()
bad f x = case witness (f True x) of Proxy -> ()
HASKELL
reject bottom-in-field 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.acceptsPacket (Paint.Packet (Paint.Flags True (error "unused field")) True)
HASKELL
reject programmatic-field 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool -> Bool
bad x = Paint.acceptsPacket (Paint.Packet (Paint.Flags True x) True)
HASKELL
reject bottom-in-parameter-field 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.maybeFlag (Just (error "unused payload"))
HASKELL
reject programmatic-parameter-field 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool -> Bool
bad b = Paint.maybeFlag (Just b)
HASKELL
reject bottom-in-list-tail 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.listFlag ((:) True (error "unused tail"))
HASKELL
reject case-programmatic-list "$bool_operand_message" <<'HASKELL'
bad :: [Bool] -> Bool
bad xs = (id Paint.acceptsBool) (case xs of [] -> False; x : _ -> x)
HASKELL
reject case-missing-maybe "$bool_operand_message" <<'HASKELL'
bad :: Maybe Bool %L -> Bool
bad x = (id Paint.acceptsBool) (case x of Just b -> b)
HASKELL
reject case-partial-arm "$bool_operand_message" <<'HASKELL'
bad :: Bool -> Maybe Bool %L -> Bool
bad p x = (id Paint.acceptsBool) (case x of Nothing -> p; Just b -> b)
HASKELL
reject bottom-in-list-literal 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool
bad = Paint.listFlag [True, error "unused element"]
HASKELL
reject programmatic-list-element 'A logical argument must be a finite constructor tree' <<'HASKELL'
bad :: Bool -> Bool
bad b = Paint.listFlag [b, False]
HASKELL
reject overloaded-list-literal 'A logical argument must be a finite constructor tree' -XOverloadedLists <<'HASKELL'
bad :: Bool
bad = Paint.listFlag [True, False]
HASKELL
reject rebound-list-literal 'A logical argument must be a finite constructor tree' -XOverloadedLists -XRebindableSyntax <<'HASKELL'
import Prelude

fromListN :: Int -> [Bool] -> [Bool]
fromListN _ _ = error "custom fromListN"

bad :: Bool
bad = Paint.listFlag [True, False]
HASKELL
reject retained-partial-parameter-field 'A logical argument must be a finite constructor tree' <<'HASKELL'
import Data.Proxy (Proxy(..))

data Wrapped = Wrapped (Maybe Bool)

tag :: foreach (w %L :: Wrapped) -> Proxy w
tag _ = Proxy

bad :: ()
bad = case tag (Wrapped (Just (error "partial field"))) of Proxy -> ()
HASKELL
