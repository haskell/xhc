#!/usr/bin/env bash
# Run the two package-database tests with explicit source roots.
set -euo pipefail

selection=(--test-root-dirs=testsuite/tests/dependent/should_run
           '--only=DepPluginsPackageDb DepObsEqPackageDb')
if [[ ${1:-} == --whole ]]; then
    selection=()
    shift
fi
if (( $# != 2 )); then
    echo "Usage: $0 [--whole] DEPENDENT_BASE_DIR DEPENDENT_OBS_EQ_DIR" >&2
    exit 2
fi

for source in "$1/src/Data/Nat/Dependent.hs" "$1/src/Data/Nat/Dependent/Properties.hs" \
              "$2/src/Dependent/ObsEq.hs" "$2/src/Dependent/Plugin/ObsEq.hs"; do
    if [[ ! -f $source ]]; then
        echo "Missing package source: $source" >&2
        exit 1
    fi
done

# The tests run make in a temporary directory. Resolve both paths first.
DEPENDENT_BASE_DIR=$(cd -- "$1" && pwd -P)
DEPENDENT_OBS_EQ_DIR=$(cd -- "$2" && pwd -P)
export DEPENDENT_BASE_DIR DEPENDENT_OBS_EQ_DIR

cd -- "$(dirname -- "$0")/../.."
exec hadrian/build -j6 --flavour=quick --docs=none 'stage1.ghc.ghc.hs.opts += -O1' \
    test --test-compiler=stage2 --test-way=normal "${selection[@]}"
