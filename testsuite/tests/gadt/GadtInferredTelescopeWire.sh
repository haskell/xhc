#!/usr/bin/env bash
set -euo pipefail
ghc=("$1" "-B$2" -v0 -package-env - -i -i. -O0 -dcore-lint -dstg-lint)
out=$(mktemp -d)
trap 'rm -rf -- "$out"' EXIT
cd "$out"

# A forall after a field needs DependentTypes (#402 orders). The modes that
# declare such a constructor pass -XDependentTypes.
cat >Provider.hs <<'EOF'
{-# LANGUAGE CPP, GADTs, RankNTypes #-}
module Provider where

data Early where
    Early :: forall {a} b. a -> b -> Early

#ifdef SPECIFIED
data Specified where
    Specified :: forall {a}. a -> forall b. b -> Specified
#endif

#ifdef INFERRED
data Inferred where
    Inferred :: Int -> forall {a} b. (a, b) -> Inferred
#endif

#ifdef CONTEXT
data Context where
    Context :: Int -> forall {a} b. Show b => (a, b) -> Context
#endif
EOF

cat >Client.hs <<'EOF'
{-# LANGUAGE GADTs, NoDependentTypes, TypeAbstractions, TypeApplications #-}
module Main where
import Provider (Inferred(..))

main :: IO ()
main = case Inferred 73 @Bool ('x', True) of
    Inferred n @_ _ -> print n
EOF

for compression in 0 1 2; do
    for mode in ordinary specified inferred combined; do
        work="$out/$compression/$mode"
        mkdir -p "$work"/{provider,client}
        flags=()
        case "$mode" in
            specified) flags=(-XDependentTypes -DSPECIFIED) ;;
            inferred) flags=(-XDependentTypes -DINFERRED) ;;
            combined) flags=(-XDependentTypes -DINFERRED -DCONTEXT) ;;
        esac

        (
            cd "$work/provider"
            "${ghc[@]}" "${flags[@]}" "-fwrite-if-compression=$compression" \
                -fomit-interface-pragmas -fno-write-if-simplified-core \
                -outputdir . -c "$out/Provider.hs"
            "${ghc[@]}" --show-iface Provider.hi > iface
        )

        case "$mode" in
            inferred|combined)
                cp "$work/provider/Provider.hi" "$work/client/"
                (
                    cd "$work/client"
                    "${ghc[@]}" -outputdir . -c "$out/Client.hs"
                    "${ghc[@]}" Main.o ../provider/Provider.o -o probe
                    [[ $(./probe) == 73 ]]
                )
                ;;
        esac
    done
done
