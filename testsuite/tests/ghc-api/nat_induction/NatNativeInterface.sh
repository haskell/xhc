#!/usr/bin/env bash
set -euo pipefail

compiler=$1
pkg_tool=$2
libdir=$3
producer=$(realpath "$4")
fixtures=$PWD
work=$(mktemp -d "$PWD/nat-native.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
export GHC_ENVIRONMENT=-
ghc=("$compiler" "-B$libdir" -v0 -package-env - -no-user-package-db)
pkg=("$pkg_tool" "--global-package-db=$libdir/package.conf.d" --no-user-package-db)
db="$work/packages"
"${pkg[@]}" init "$db"
base_id=$("${pkg[@]}" field base id --simple-output)
experimental_id=$("${pkg[@]}" field ghc-experimental id --simple-output)
mkdir "$work/schema" "$work/decl" "$work/client"
cp NativeNatProvider.hs-boot "$work/decl"
cp NatNativeDemand.hs NatNativeRebind.hs NatNativeModeClient.hs "$work/client"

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
    "${pkg[@]}" --package-db "$db" register "$conf" > "$work/register-$package.log"
}

build_schema() {
    local input=$1
    "${ghc[@]}" -this-unit-id nat-schema-1 -O0 -c "$input" \
        -o "$work/schema/NativeNatSchema.o" -ohi "$work/schema/NativeNatSchema.hi"
    ar rcs "$work/schema/libHSnat-schema-1.a" "$work/schema/NativeNatSchema.o"
}

compile_provider() {
    "$producer" "$libdir" "$db" "$work/decl/NativeNatProvider.hs-boot" "$1" "$2"
}

reject_provider() {
    if compile_provider "${3:-0}" "$1" > "$work/refused.log" 2>&1; then
        echo "unexpected provider success" >&2
        exit 1
    fi
    grep -Fq "$2" "$work/refused.log" || { cat "$work/refused.log" >&2; exit 1; }
    test ! -e "$1.lock"
    if compgen -G "$work/.ghc-nat-module.*" > /dev/null; then
        echo "unexpected staged module after refusal" >&2
        exit 1
    fi
}

run_client() {
    local name=$1 opt=$2 expected=$3
    local dir="$work/client/$name-$opt"
    mkdir -p "$dir"
    (
        cd "$work/client"
        "${ghc[@]}" --make "-O$opt" -dcore-lint -dstg-lint -ddump-hi-diffs \
            -i -package-db "$db" -package-id nat-schema-1 -package-id nat-native-1 \
            -outputdir "$dir" "$name.hs" -o "$dir/client" > "$dir/compile.log" 2>&1 \
            || { cat "$dir/compile.log" >&2; exit 1; }
    )
    nm -u "$dir/Main.o" | grep -Eq 'NativeNatProvider_transport_(info|closure)$'
    test "$("$dir/client")" = "$expected"
    printf 'PASS source-hidden %s -O%s %s\n' "$name" "$opt" "$expected"
}

build_schema "$fixtures/NativeNatSchema.hs"
register nat-schema NativeNatSchema "$work/schema" "$base_id $experimental_id"
compile_provider 0 "$work/artifacts" > "$work/original.log"
test "$(ls -1 "$work/artifacts")" = $'NativeNatProvider.hi\nNativeNatProvider.o'
nm "$work/artifacts/NativeNatProvider.o" | grep -Eq 'NativeNatProvider_transport_info$'
printf 'PASS normal opaque interface and matching native object\n'
reject_provider "$work/assembly-failed" 'Assembler' fail-assembler
test ! -e "$work/assembly-failed"
printf 'REJECT assembler failure without publishing output\n'
ar rcs "$work/artifacts/libHSnat-native-1.a" "$work/artifacts/NativeNatProvider.o"
register nat-native NativeNatProvider "$work/artifacts" "$base_id nat-schema-1"

(
    cd "$work/client"
    check=("${ghc[@]}" -c -fno-code -fforce-recomp -i -package-db "$db"
           -package-id nat-schema-1 -package-id nat-native-1 NatNativeModeClient.hs)
    "${check[@]}"
    for mode in PROGRAMMATIC OPEN_FAMILY WILDCARD OMITTED; do
        if "${check[@]}" -D"$mode" > "$mode.log" 2>&1; then
            echo "unexpected logical argument accepted: $mode" >&2
            exit 1
        fi
        reason='A logical type argument must be a finite tree'
        if [[ $mode == OMITTED ]]; then reason='A logical forall argument must be supplied'; fi
        grep -Fq '[GHC-43987]' "$mode.log" && grep -Fq "$reason" "$mode.log" \
            || { cat "$mode.log" >&2; exit 1; }
    done
)
printf 'PASS imported logical forall checks closed, programmatic, open, wildcard and omitted arguments\n'

for opt in 0 2; do
    run_client NatNativeDemand "$opt" '(17,42,True,True)'
    run_client NatNativeRebind "$opt" '(6,7,8)'
done

# Change a real equation outside the Empty-parameter slice. The supported
# proof remains valid, but the schema's module fingerprint must change.
sed "s/  Append 'Empty m = m/  Append 'Empty m = 'Empty/" NativeNatSchema.hs \
    > "$work/NativeNatSchema.hs"
build_schema "$work/NativeNatSchema.hs"
sha256sum "$work/artifacts/NativeNatProvider.hi" "$work/artifacts/NativeNatProvider.o" > "$work/old.sha"
reject_provider "$work/artifacts" 'destination must be unused'
sha256sum -c "$work/old.sha" --quiet
printf 'PASS existing artifact directory preserved\n'
compile_provider 2 "$work/rebuilt" > "$work/rebuilt.log"
old_usage=$(awk '{print $(NF-1)}' "$work/original.log")
new_usage=$(awk '{print $(NF-1)}' "$work/rebuilt.log")
old_abi=$(awk '{print $NF}' "$work/original.log")
new_abi=$(awk '{print $NF}' "$work/rebuilt.log")
test "$old_usage" != "$new_usage"
test "$old_abi" != "$new_abi"
printf 'PASS fresh provider rechecked changed family and recorded new usage and ABI\n'
# The API publishes only fresh directories. This test owns the registered
# directory and can replace its files before asking GHC to rebuild the client.
cp "$work/rebuilt/NativeNatProvider.hi" "$work/rebuilt/NativeNatProvider.o" "$work/artifacts"
ar rcs "$work/artifacts/libHSnat-native-1.a" "$work/artifacts/NativeNatProvider.o"
run_client NatNativeDemand 2 '(17,42,True,True)'
grep -F -A1 'Checking interface for module NativeNatProvider nat-native-1' \
    "$work/client/NatNativeDemand-2/compile.log" \
    | grep -Fq "Module fingerprint has changed $old_abi -> $new_abi"
printf 'PASS ordinary client recompiled after family and provider ABI change\n'

# An actual incompatible successor equation must be refused before writing.
sed "s/= 'More (Append n m)/= 'More ('More (Append n m))/" NativeNatSchema.hs \
    > "$work/NativeNatSchema.hs"
build_schema "$work/NativeNatSchema.hs"
reject_provider "$work/rejected" 'invalid nominal Nat induction premise'
test ! -e "$work/rejected"
printf 'REJECT changed successor equation without publishing output\n'
