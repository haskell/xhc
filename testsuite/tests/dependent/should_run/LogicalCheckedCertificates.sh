#!/usr/bin/env bash
# GHC certifies the Core that it has checked, directly after the desugarer. So a certificate does
# not depend on the optimisation level. See Note [Certificates of the checked Core] in GHC.Core.Termination.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)

fail() {
    printf '%s\n' "$1" >&2
    shift
    [[ $# == 0 ]] || head -n 40 "$@" >&2
    exit 1
}

cat > Provider.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Provider where

data Nat = Zero | Succ Nat
data Bits = End | Bit Bool Bits
data Box = Empty | Box Bits

two :: Nat
two = Succ (Succ Zero)
{-# NOINLINE two #-}

-- The desugarer shares the last equation of a nested match as a local function.
nested :: Box %L -> Bool
nested value = case value of
  Box (Bit True (Bit False End)) -> True
  _ -> False
{-# NOINLINE nested #-}

-- GHC does not follow the call of observe in viaCall, so viaCall has no certificate. The optimiser
-- inlines the call.
observe :: Maybe Nat -> Nat
observe (Just n) = n
observe Nothing = Zero
{-# INLINE observe #-}

viaCall :: Nat %L -> Nat
viaCall n = observe (Just n)

partial :: Nat %L -> Nat
partial n = case n of Zero -> Zero
HASKELL
cat > Client.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Main (main) where
import Provider
depth :: Nat %L -> Int
depth n = case n of { Zero -> 0; Succ _ -> 1 }
{-# NOINLINE depth #-}
main :: IO ()
main = print (depth two, nested (Box (Bit True (Bit False End))), nested (Box (Bit True End)))
HASKELL

certified() { # FILE: the functions with a certificate
    "$ghc" -B"$libdir" --show-iface "$1" |
        awk '/^  [a-z][A-Za-z0-9_]* ::/ { name = $1 } /^  LogicalResult: certified/ { print name }' | sort | tr '\n' ' '
}

for opt in O0 O1 O2; do
    mkdir "$opt"
    "$ghc" -"$opt" "${flags[@]}" -dcore-lint -outputdir "$opt" --make Client.hs -o "$opt/run" > "$opt/log" 2>&1 ||
        fail "The client does not compile at $opt" "$opt/log"
    [[ $("$opt/run") == '(1,True,False)' ]] || fail "The client gives a wrong result at $opt"
    [[ $(certified "$opt/Provider.hi") == 'nested observe two ' ]] ||
        fail "Wrong certificates at $opt: $(certified "$opt/Provider.hi")"
done

# GHC simplifies a body with a pattern failure alone, before it certifies the module. The method (-)
# misses a case, and take uses the instance of this module. So take can have no certificate.
for extension in Haskell2010 DependentTypes LogicalTypes; do for opt in O0 O1; do
    mkdir "$opt-$extension"
    cat > "$opt-$extension/Instance.hs" <<HASKELL
{-# LANGUAGE $extension #-}
module Instance where
data Nat = Zero | Succ Nat deriving (Eq, Show)
instance Num Nat where
  Zero + n = n
  Succ m + n = Succ (m + n)
  m - Zero = m
  Succ m - Succ n = m - n
  m * _ = m
  abs = id
  signum = id
  fromInteger 0 = Zero
  fromInteger n = Succ (fromInteger (n - 1))
take :: Nat -> Maybe Nat -> Nat
take _ (Just m) = m - 1
take Zero Nothing = 0
take (Succ n) Nothing = if n == 1 then n else n - 2
HASKELL
    printf 'module Main where\nimport Prelude hiding (take)\nimport Instance\nmain :: IO ()\nmain = print (take 0 (Just 2), take 2 Nothing, take 4 Nothing)\n' > "$opt-$extension/Main.hs"
    (cd "$opt-$extension" && "$ghc" -"$opt" "${flags[@]}" -w -dcore-lint --make Main.hs -o run) > "$opt-$extension/log" 2>&1 ||
        fail "The module with an instance does not compile at $opt with $extension" "$opt-$extension/log"
    [[ $("$opt-$extension/run") == '(Succ Zero,Succ Zero,Succ Zero)' ]] || fail "The module with an instance gives a wrong result at $opt with $extension"
    [[ $(certified "$opt-$extension/Instance.hi") != *'take '* ]] ||
        fail "A function that can fail has a certificate at $opt with $extension"
done; done

# The derived instances call functions that the module does not define. With the same definitions, the
# interface pragmas do not change the certificates.
for extension in Haskell2010 DependentTypes LogicalTypes; do for opt in O0 O1; do
    cat > Derived.hs <<HASKELL
{-# LANGUAGE $extension #-}
module Derived where
data Nat = Zero | Succ Nat deriving (Eq, Ord, Show, Read)
before, partial :: Nat -> Nat
before n = case n of { Zero -> Zero; Succ m -> m }
partial n = case n of Zero -> Zero
HASKELL
    for pragmas in '' -fomit-interface-pragmas; do
        "$ghc" -"$opt" "${flags[@]}" -w -dcore-lint $pragmas -c Derived.hs > derived.log 2>&1 ||
            fail "The module with derived instances does not compile at $opt with $extension $pragmas" derived.log
        names=" $(certified Derived.hi)"
        [[ $names != *' partial '* && ( $extension == Haskell2010 || $names == *' before '* ) ]] ||
            fail "Wrong certificates with derived instances at $opt with $extension $pragmas:$names"
    done
done; done

# The check reads the pragmas of a callee from its definition: caller uses an OPAQUE function.
cat > Opaque.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Opaque where
data Nat = Zero | Succ Nat
opaque, plain, caller, control :: Nat -> Nat
opaque n = n
{-# OPAQUE opaque #-}
plain n = n
{-# NOINLINE plain #-}
caller n = Succ (opaque n)
{-# NOINLINE caller #-}
{-# TOTAL caller #-}
control n = Succ (plain n)
{-# NOINLINE control #-}
{-# TOTAL control #-}
HASKELL
"$ghc" -O0 "${flags[@]}" -c Opaque.hs > opaque.log 2>&1 || fail 'The module with an OPAQUE function does not compile' opaque.log
[[ $(certified Opaque.hi) == 'control plain ' ]] || fail "Wrong certificates with an OPAQUE function: $(certified Opaque.hi)"

# GHCi declares the function and uses its result as a logical argument. The interpreter does not
# keep the definition of two, so the argument is a constructor tree.
printf '%s\n' ':set -XLogicalTypes' ':load Provider' 'depth :: Nat %L -> Int; depth n = case n of { Zero -> 0; Succ _ -> 1 }' \
    'depth (Succ (Succ Zero))' > script
"$ghc" "${flags[@]}" -ignore-dot-ghci --interactive < script > ghci.log 2>&1 || true
grep -q '1$' ghci.log || fail 'GHCi refuses a certified value' ghci.log
