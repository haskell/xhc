#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 4 ]]; then
    echo 'usage: run-example.sh GHC GHC_PKG LIBDIR NAT_TRANSPORT' >&2
    exit 2
fi
compiler=$(realpath "$1")
pkg_tool=$(realpath "$2")
libdir=$(realpath "$3")
transport=$(realpath "$4")
example=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d "${TMPDIR:-/tmp}/nat-source.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
export GHC_ENVIRONMENT=-
ghc=("$compiler" "-B$libdir" -v0 -package-env - -no-user-package-db)
pkg=("$pkg_tool" "--global-package-db=$libdir/package.conf.d" --no-user-package-db)
db="$work/packages"
"${pkg[@]}" init "$db"
base_id=$("${pkg[@]}" field base id --simple-output)
mkdir -p "$work/rows/Sample" "$work/elsewhere" "$work/client"

register() {
    local package=$1 module=$2 library=$3 dependencies=$4
    local conf="$work/$package.conf"
    cat > "$conf" <<DATA
name: $package
version: 1
id: $package-1
key: $package-1
exposed: True
exposed-modules: $module
import-dirs: "$library"
library-dirs: "$library"
hs-libraries: HS$package-1
depends: $dependencies
DATA
    "${pkg[@]}" --package-db "$db" register "$conf" > /dev/null
}

"${ghc[@]}" -this-unit-id sample-rows-1 -c "$example/Rows.hs" \
    -o "$work/rows/Sample/Rows.o" -ohi "$work/rows/Sample/Rows.hi"
ar rcs "$work/rows/libHSsample-rows-1.a" "$work/rows/Sample/Rows.o"
register sample-rows Sample.Rows "$work/rows" "$base_id"

cd "$work/elsewhere"
compile_proof() {
    "$transport" "$libdir" "$example/retag-declaration.hs-boot" "$2" \
        --proof "$example/RetainedProof.hs" "$1" \
        -package-env - -no-user-package-db -package-db "$db" -package-id sample-rows-1 \
        -this-unit-id sample-transport-1 -O2
}
compile_proof rightIdentity "$work/transport" > paths.txt
printf '%s\n' "$work/transport/Sample/Transport.hi" "$work/transport/Sample/Transport.o" > expected.txt
diff -u expected.txt paths.txt
"${ghc[@]}" --show-iface "$work/transport/Sample/Transport.hi" \
    | grep -F 'addDependentFile' | grep -Fq "$example/RetainedProof.hs"
printf 'PASS retained source proof produced a normal transport\n'
ar rcs "$work/transport/libHSsample-transport-1.a" "$work/transport/Sample/Transport.o"
register sample-transport Sample.Transport "$work/transport" "$base_id sample-rows-1"

reject_proof() {
    if compile_proof "$1" "$work/$1" > refused.log 2>&1; then
        echo "unexpected proof success: $1" >&2
        exit 1
    fi
    grep -Fq "$2" refused.log || { cat refused.log >&2; exit 1; }
    test ! -e "$work/$1"
    printf 'REJECT %s | %s\n' "$1" "$2"
}
reject_proof bottomProof 'base must return Refl'
reject_proof unrelatedProof 'recursive call does not name this declaration'
reject_proof wrongPredecessor 'recursive argument is not the lexical predecessor'
reject_proof reversedProof "proof equality must match the transport's ordered indices"
reject_proof otherFamily "proof equality must match the transport's ordered indices"
reject_proof programmaticProof 'proof must bind a retained logical variable of the declared Nat kind'

cp "$example/RowClient.hs" "$work/client"
cd "$work/client"
for opt in 0 2; do
    "${ghc[@]}" --make -i "-O$opt" -dcore-lint -dstg-lint \
        -package-db "$db" -package-id sample-rows-1 -package-id sample-transport-1 \
        -outputdir "build-$opt" RowClient.hs -o "client-$opt"
    nm -u "build-$opt/Main.o" | grep -Eq 'SampleziTransport_retag_(info|closure)$'
    result=$("./client-$opt")
    test "$result" = '(17,27,True,True)'
    printf 'PASS source-hidden client -O%s %s\n' "$opt" "$result"
done

cd "$work/elsewhere"
whole="$example/WholeTransport.hs"
sed -e 's/Sample\.WholeTransport/Sample.ReverseTransport/' \
    -e "s/Row (Join n 'Start) a -> Row n a/Row n a -> Row (Join n 'Start) a/" \
    -e 's/rightIdentity n) xs/rightIdentity (type n)) xs/' "$whole" > ReverseTransport.hs

compile_definition() {
    "$transport" "$libdir" "$1" "$2" --definition \
        -package-env - -no-user-package-db -package-db "$db" -package-id sample-rows-1 \
        -this-unit-id "$3-1" -O2
}
for direction in Whole Reverse Fiber; do
    source="$whole"
    if [[ $direction == Reverse ]]; then source="$PWD/ReverseTransport.hs"; fi
    if [[ $direction == Fiber ]]; then source="$example/FiberTransport.hs"; fi
    unit="sample-${direction,,}"
    library="$work/$unit"
    name="${direction}Transport"
    compile_definition "$source" "$library" "$unit" > paths.txt
    printf '%s\n' "$library/Sample/$name.hi" "$library/Sample/$name.o" > expected.txt
    diff -u expected.txt paths.txt
    "${ghc[@]}" --show-iface "$library/Sample/$name.hi" > iface.txt
    grep -Fq 'module dependencies:' iface.txt
    grep -Fq 'Sample.Rows' iface.txt
    if grep -Fq 'rightIdentity' iface.txt; then exit 1; fi
    ar rcs "$library/libHS$unit-1.a" "$library/Sample/$name.o"
    register "$unit" "Sample.$name" "$library" "$base_id sample-rows-1"
    printf 'PASS whole source %s transport\n' "${direction,,}"
done

reject_definition() {
    if compile_definition "$PWD/$1.hs" "$work/$1" sample-rejected > refused.log 2>&1; then
        echo "unexpected definition success: $1" >&2
        exit 1
    fi
    grep -Fq "$2" refused.log || { cat refused.log >&2; exit 1; }
    test ! -e "$work/$1"
    printf 'REJECT %s | %s\n' "$1" "$2"
}
sed 's/rightIdentity Start = Refl/rightIdentity Start = error "bottom"/' "$whole" > BottomProof.hs
reject_definition BottomProof 'base must return Refl'
sed 's/transport xs = reflectEq (rightIdentity n) xs/transport n = reflectEq (rightIdentity n) n/' \
    "$whole" > ShadowedIndex.hs
reject_definition ShadowedIndex 'proof argument must name the lexical erased index'
sed 's/rightIdentity n) xs/rightIdentity n) (id xs)/' "$whole" > OtherPayload.hs
reject_definition OtherPayload 'expected a whole reflectEq binding'
sed 's/(transport) where/(transport, rightIdentity) where/' "$whole" > ExtraExport.hs
reject_definition ExtraExport 'the transport must be the sole export'
sed '/^rightIdentity ::/i transport extra = extra' "$whole" > DuplicateBinder.hs
reject_definition DuplicateBinder 'Multiple declarations of'

sed -e 's/reflectEq (rightIdentity n) xs/rightIdentity (type n)/' \
    -e "s/Row (Join n 'Start) a -> Row n a/Join n 'Start :~: n/" \
    -e 's/transport xs =/transport =/' "$whole" > RuntimeIndex.hs
if "${ghc[@]}" -fno-code -i -package-db "$db" -package-id sample-rows-1 RuntimeIndex.hs > refused.log 2>&1; then
    echo 'ordinary GHC accepted a runtime use of an erased index' >&2
    exit 1
fi
grep -Fq '[GHC-89317]' refused.log || { cat refused.log >&2; exit 1; }
printf 'REJECT RuntimeIndex | GHC-89317\n'

sed -e 's/import Sample.Transport (retag)/import Sample.WholeTransport (transport)\nimport qualified Sample.ReverseTransport as Reverse/' \
    -e 's/relay = retag @n @a/relay xs = transport @n @a (Reverse.transport @n @a (transport @n @a xs))/' \
    "$example/RowClient.hs" > "$work/client/WholeClient.hs"
cd "$work/client"
for opt in 0 2; do
    "${ghc[@]}" --make -i "-O$opt" -dcore-lint -dstg-lint \
        -package-db "$db" -package-id sample-rows-1 -package-id sample-whole-1 -package-id sample-reverse-1 \
        -outputdir "whole-build-$opt" WholeClient.hs -o "whole-client-$opt"
    nm -u "whole-build-$opt/Main.o" > symbols.txt
    grep -Eq 'SampleziWholeTransport_transport_(info|closure)$' symbols.txt
    grep -Eq 'SampleziReverseTransport_transport_(info|closure)$' symbols.txt
    result=$("./whole-client-$opt")
    test "$result" = '(17,27,True,True)'
    printf 'PASS source-hidden whole derivation -O%s %s\n' "$opt" "$result"
done

cp "$example/FiberClient.hs" "$work/client/FiberClient.hs"
cd "$work/client"
for opt in 0 2; do
    mkdir "fiber-$opt"
    "${ghc[@]}" --make "-O$opt" -dcore-lint -dstg-lint -i -package-db "$db" \
        -package-id sample-rows-1 -package-id sample-fiber-1 -outputdir "fiber-$opt" \
        FiberClient.hs -o "fiber-$opt/client"
    nm -u "fiber-$opt/Main.o" | grep -Eq 'FiberTransport_transport_(info|closure)$'
    test "$("fiber-$opt/client")" = 42
    printf 'PASS source-hidden boxed equality and row transport at an open index -O%s\n' "$opt"
done
if "${ghc[@]}" -c -fforce-recomp -fno-code -i -package-db "$db" -package-id sample-rows-1 \
    -package-id sample-fiber-1 -DUNJUSTIFIED FiberClient.hs > direct.log 2>&1; then
    echo 'neutral right identity accepted without its evidence' >&2
    exit 1
fi
grep -Fq 'Join' direct.log
grep -Fq "match type" direct.log
printf 'REJECT direct Refl at the open family index\n'
