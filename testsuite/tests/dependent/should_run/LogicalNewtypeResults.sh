#!/usr/bin/env bash
# The optimizer can move the cast of a newtype result to the outside of a logical
# function. Another module must still be able to read the function.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)

cat > Provider.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Provider where

import Control.Monad.ST (ST)

data Config = Config Bool Bool
newtype Parser a = Parser (String -> Maybe (a, String))

runParser :: Parser a -> String -> Maybe (a, String)
runParser (Parser p) = p

inIO :: Config %L -> String -> IO ()
inIO c text = case c of Config b _ -> putStrLn (if b then text else reverse text)

inST :: Config %L -> a -> ST s [a]
inST c x = case c of Config b _ -> pure (if b then [x] else [])

parse :: Config %L -> Char -> Parser Char
parse c x = case c of Config b _ -> Parser (\s -> if b then Just (x, s) else Nothing)

two :: Config %L -> Bool %L -> String -> IO ()
two c b text = case c of Config d _ -> case b of { True -> putStrLn text; False -> print d }

data Flag (b :: Bool) = Flag

indexed :: foreach (b %L :: Bool) -> Flag b -> String -> IO ()
indexed b Flag text = case b of { True -> putStrLn text; False -> putStrLn "" }
HASKELL

cat > Main.hs <<'HASKELL'
{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Control.Monad.ST (runST)
import Provider

main :: IO ()
main = do
  inIO (Config True False) "io"
  print (runST (inST (Config True True) 'x'))
  print (runParser (parse (Config True True) 'y') "rest")
  two (Config True True) True "two"
  indexed True Flag "indexed"
HASKELL

for opt in O0 O1 O2; do
    for exposed in -fexpose-all-unfoldings -fomit-interface-pragmas; do
        mkdir "$opt$exposed"
        cp Provider.hs Main.hs "$opt$exposed/"
        (
            cd "$opt$exposed"
            "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint "$exposed" -c Provider.hs
            rm Provider.hs
            "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint -c Main.hs
            "$ghc" "${flags[@]}" ./*.o -o main
            timeout 30 ./main > output
        )
        cmp "$opt$exposed/output" <(printf '%s\n' io '"x"' "Just ('y',\"rest\")" two indexed)
    done
done
echo "newtype results"
