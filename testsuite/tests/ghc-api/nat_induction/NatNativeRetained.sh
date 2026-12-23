#!/usr/bin/env bash
set -euo pipefail
compiler=$(realpath "$1")
pkg_tool=$(realpath "$2")
libdir=$(realpath "$3")
fixtures=$PWD
work=$(mktemp -d "$PWD/nat-retained-native.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
export GHC_ENVIRONMENT=-
ghc=("$compiler" "-B$libdir" -v0 -package-env - -no-user-package-db)
pkg=("$pkg_tool" "--global-package-db=$libdir/package.conf.d" --no-user-package-db)
base_id=$("${pkg[@]}" field base id --simple-output)
mkdir -p "$work/provider/Sample" "$work/client"
cp "$fixtures/Rows.hs" "$work/provider/Sample"
sed -e '1i{-# OPTIONS_GHC -fchecked-native-nat-transport #-}' \
    -e 's/(transport) where/(transport, rightIdentity) where/' \
    "$fixtures/WholeTransport.hs" > "$work/provider/Sample/WholeTransport.hs"
sed -e 's/(transport) where/(rightIdentity) where/' -e '/^transport ::/,$d' \
    "$fixtures/WholeTransport.hs" > "$work/RetainedOnly.hs"
cp "$fixtures/NatNativeRetainedClient.hs" "$work/client"

proof_interface() {
    awk '/^  rightIdentity ::/ { print previous; declaration = 1 }
         declaration && $0 !~ /^  / { exit }
         declaration { print }
         { previous = $0 }' "$1"
}

for opt in 0 2; do
    unit="nat-retained-native-$opt"
    dir="$work/artifacts-$opt"
    db="$work/packages-$opt"
    mkdir "$dir"
    (cd "$work/provider" && "${ghc[@]}" --make -no-link -i. -this-unit-id "$unit" \
        -outputdir "$dir" "-O$opt" -dcore-lint -dstg-lint -ddump-stg-final \
        Sample/WholeTransport.hs) > "$work/stg-$opt.txt"
    provider="$dir/Sample/WholeTransport"
    grep -Eq 'rightIdentity' "$work/stg-$opt.txt"
    grep -Eq 'case .* of' "$work/stg-$opt.txt"
    grep -Eq 'Start ->|Next .* ->' "$work/stg-$opt.txt"
    nm -a "$provider.o" > "$work/provider-symbols.txt"
    grep -Eq 'SampleziWholeTransport_rightIdentity_closure$' "$work/provider-symbols.txt"
    grep -Eq 'SampleziWholeTransport_transport_closure$' "$work/provider-symbols.txt"
    "${ghc[@]}" --show-iface "$provider.hi" > "$work/interface.txt"
    sed -n '/^  transport ::/,/^Warnings:/p' "$work/interface.txt" > "$work/transport.txt"
    grep -Fxq '  WithheldBody' "$work/transport.txt"
    grep -Fxq '  []' "$work/transport.txt"
    "${ghc[@]}" -c -i"$dir" -this-unit-id "$unit" "-O$opt" -dcore-lint -dstg-lint \
        "$work/RetainedOnly.hs" -o "$work/ordinary.o" -ohi "$work/ordinary.hi"
    "${ghc[@]}" --show-iface "$work/ordinary.hi" > "$work/ordinary.txt"
    proof_interface "$work/interface.txt" > "$work/native-proof.txt"
    proof_interface "$work/ordinary.txt" > "$work/ordinary-proof.txt"
    test -s "$work/native-proof.txt"
    diff -u "$work/ordinary-proof.txt" "$work/native-proof.txt"
    ar rcs "$dir/libHS$unit.a" "$provider.o" "$dir/Sample/Rows.o"
    cat > "$dir/provider.conf" <<DATA
name: nat-retained-native
version: 1
id: $unit
key: $unit
exposed: True
exposed-modules: Sample.Rows Sample.WholeTransport
import-dirs: "$dir"
library-dirs: "$dir"
hs-libraries: HS$unit
depends: $base_id
DATA
    "${pkg[@]}" init "$db"
    "${pkg[@]}" --package-db "$db" register "$dir/provider.conf" > /dev/null
    (
        cd "$work/client"
        flags=(-i -package-db "$db" -package-id "$unit")
        "${ghc[@]}" --make "${flags[@]}" "-O$opt" -dcore-lint -dstg-lint \
            -outputdir "build-$opt" NatNativeRetainedClient.hs -o "client-$opt"
        nm -u "build-$opt/Main.o" > "$work/client-symbols.txt"
        grep -Eq 'SampleziWholeTransport_rightIdentity_(info|closure)$' "$work/client-symbols.txt"
        grep -Eq 'SampleziWholeTransport_transport_(info|closure)$' "$work/client-symbols.txt"
        result=$("./client-$opt")
        test "$result" = '(True,17,27,True,True)'
        printf 'PASS source-hidden retained and erased clients -O%s %s\n' "$opt" "$result"
        if "${ghc[@]}" -c -fno-code -fforce-recomp -DPARTIAL_INDEX "${flags[@]}" \
                NatNativeRetainedClient.hs > rejected.log 2>&1; then
            echo 'unexpected partial retained argument success' >&2
            exit 1
        fi
        grep -Fq '[GHC-89317]' rejected.log || { cat rejected.log >&2; exit 1; }
        printf 'REJECT partial retained index -O%s | GHC-89317\n' "$opt"
    )
done
