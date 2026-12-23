#!/usr/bin/env bash
# Logical arrows are independent of DependentTypes. The provider and the client use
# Haskell2010 with the extensions of an ordinary GADT.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -Wno-unused-logical-proofs -package-env - -no-user-package-db
       -fdiagnostics-color=never -XHaskell2010)

cat > Connection.hs <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs, KindSignatures, LogicalTypes, RankNTypes #-}
module Connection where

import Control.Monad.ST (ST)

data State = Opened | Closed

data IsOpen (s :: State) where
  IsOpen :: IsOpen 'Opened

data Conn (s :: State) = Conn

open :: Conn 'Opened
open = Conn

-- The optimizer moves the cast of IO around the whole function.
send :: IsOpen s %L -> Conn s -> String -> IO ()
send _proof Conn text = putStrLn text

newtype Reader r a = Reader (r -> a)

run :: Reader r a -> r -> a
run (Reader f) = f

inST :: IsOpen s %L -> Conn s -> a -> ST t [a]
inST _proof Conn x = pure [x]

ask :: IsOpen s %L -> Conn s -> Reader r r
ask _proof Conn = Reader (\r -> r)

both :: IsOpen s %L -> IsOpen t %L -> Conn s -> Conn t -> String -> IO ()
both _first _second Conn Conn text = putStrLn text

data Nat = Zero | Succ Nat

data Lt (k :: Nat) (n :: Nat) where
  LtZero :: Lt 'Zero ('Succ m)
  LtSucc :: Lt k m -> Lt ('Succ k) ('Succ m)

pick :: Lt k n %L -> Int
pick _proof = 7
HASKELL

# This client needs no extension.
cat > Main.hs <<'HASKELL'
module Main (main) where
import Connection
import Control.Monad.ST (runST)

main :: IO ()
main = do
  send IsOpen open "sent"
  print (runST (inST IsOpen open 'x'), run (ask IsOpen open) True)
  both IsOpen IsOpen open open "both"
  print (pick (LtSucc LtZero))
HASKELL

reject() {
    local name=$1 status=0
    printf 'module %s where\nimport Connection\n%s\n' "$name" "$2" > "$name.hs"
    "$ghc" "${flags[@]}" -"$opt" -c "$name.hs" > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$name.log"; then
        cat "$name.log" >&2
        echo "Expected a source error for $name at $opt, got exit $status" >&2
        exit 1
    fi
}

for opt in O0 O1 O2; do
    for exposed in -fexpose-all-unfoldings -fomit-interface-pragmas; do
        mkdir "$opt$exposed"
        cp Connection.hs Main.hs "$opt$exposed/"
        (
            cd "$opt$exposed"
            "$ghc" "${flags[@]}" -"$opt" -dstg-lint "$exposed" -c Connection.hs
            rm Connection.hs
            "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint -c Main.hs
            "$ghc" "${flags[@]}" ./*.o -o main
            timeout 30 ./main
            reject Unopened 'bad :: IO ()
bad = send undefined open "sent"'
            reject Unproved 'bad :: Int
bad = pick (LtSucc undefined)'
        )
    done
done
