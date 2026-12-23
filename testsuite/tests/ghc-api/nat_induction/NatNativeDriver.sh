#!/usr/bin/env bash
set -euo pipefail

compiler=$(realpath "$1")
libdir=$(realpath "$2")
fixtures=$PWD
work=$(mktemp -d "$PWD/nat-driver.XXXXXXXX")
trap 'rm -rf -- "$work"' EXIT
export GHC_ENVIRONMENT=-
ghc=("$compiler" "-B$libdir" -v0 -package-env - -no-user-package-db)
flag=-fchecked-native-nat-transport
mkdir -p "$work/src/Sample" "$work/interfaces" "$work/objects"
source="$work/src/Sample/WholeTransport.hs"
cp "$fixtures/Rows.hs" "$work/src/Sample/Rows.hs"
cp "$fixtures/WholeTransport.hs" "$source"
dirs=(-i"$work/src" -i"$work/interfaces" -hidir "$work/interfaces" -odir "$work/objects")
iface="$work/interfaces/Sample/WholeTransport.hi"
obj="$work/objects/Sample/WholeTransport.o"
cd "$work"

"${ghc[@]}" -c "${dirs[@]}" "$work/src/Sample/Rows.hs"
compile() {
    "${ghc[@]}" -c "${dirs[@]}" "$@" "$source"
}
refuse() {
    local reason=$1
    shift
    if compile "$@" > refused.log 2>&1; then
        echo "unexpected native driver success: $*" >&2
        exit 1
    fi
    grep -Fq "$reason" refused.log || { cat refused.log >&2; exit 1; }
}

refuse '[GHC-93017]'
compile "$flag"
test -f "$iface"
test -f "$obj"
"${ghc[@]}" --show-iface "$iface" > interface.txt
grep -Fq 'interface Sample.WholeTransport [self-recomp]' interface.txt
grep -Fq 'Sample.Rows' interface.txt
if grep -Fq 'rightIdentity' interface.txt; then exit 1; fi
nm -a "$obj" > symbols.txt
grep -Fq 'SampleziWholeTransport_transport_closure' symbols.txt
if grep -Fq 'rightIdentity' symbols.txt; then exit 1; fi
printf 'PASS one-shot checked transport with separate interface and object directories\n'

sha256sum "$iface" "$obj" > old.sha
touch -t 200001010000 "$iface" "$obj"
stat -c '%y' "$iface" "$obj" > old-times.txt
compile "$flag"
stat -c '%y' "$iface" "$obj" > new-times.txt
diff -u old-times.txt new-times.txt
refuse '[GHC-93017]' -fno-checked-native-nat-transport
sha256sum --quiet -c old.sha
printf 'PASS unchanged producer is reused, changing the opt-in flag forces a recheck\n'

refuse 'Assembler' "$flag" -fforce-recomp -pgma /bin/false
sha256sum --quiet -c old.sha
sed 's/rightIdentity Start = Refl/rightIdentity Start = error "bottom"/' "$source" > bottom.hs
cp bottom.hs "$source"
refuse 'base must return Refl' "$flag"
sha256sum --quiet -c old.sha
cp "$fixtures/WholeTransport.hs" "$source"
printf 'PASS assembler and proof failure preserve the existing pair\n'

rm "$iface"
compile "$flag"
test -f "$iface"
test -f "$obj"
printf 'PASS missing interface forces recovery with an existing object\n'

refuse 'expected distinct source, interface and object paths' \
    "$flag" -fforce-recomp -o "$work/collision" -ohi "$work/collision"
test ! -e "$work/collision"
refuse 'checked native transport does not support -fno-code with -fwrite-interface' \
    "$flag" -fno-code -fwrite-interface
refuse 'unsupported checked native transport compilation mode' "$flag" -fwrite-ide-info
refuse 'unsupported checked native transport compilation mode' "$flag" -fbyte-code-and-object-code
refuse 'unsupported checked native transport compilation mode' "$flag" -fwrite-byte-code
printf 'PASS unsupported modes and artifact collisions are refused\n'

sha256sum "$iface" "$obj" > before-check-only.sha
compile "$flag" -fno-code -fforce-recomp
sha256sum --quiet -c before-check-only.sha
cp bottom.hs "$source"
refuse 'base must return Refl' "$flag" -fno-code
sha256sum --quiet -c before-check-only.sha
cp "$fixtures/WholeTransport.hs" "$source"
printf 'PASS one-shot check-only revalidates a stale proof and preserves the native pair\n'

check_hi="$work/check-only.hi"
check_obj="$work/check-only.o"
printf 'existing output\n' > "$check_obj"
sha256sum "$check_obj" > check-output.sha
compile "$flag" -fno-code -o "$check_obj" -ohi "$check_hi"
test ! -e "$check_hi"
sha256sum --quiet -c check-output.sha
sed '1i{-# OPTIONS_GHC -fno-code #-}' "$fixtures/WholeTransport.hs" > "$source"
compile "$flag"
compile "$flag" -o "$check_obj" -ohi "$check_hi"
test ! -e "$check_hi"
sha256sum --quiet -c check-output.sha
sha256sum --quiet -c before-check-only.sha
cp "$fixtures/WholeTransport.hs" "$source"
printf 'PASS command-line and module-local check-only preserve explicit output paths\n'

sha256sum "$iface" "$obj" > before-preprocessing.sha
touch empty.h
refuse 'checked native transport requires an unpreprocessed source file' \
    "$flag" -XCPP -optP-include "-optP$work/empty.h"
sed '1i{-# LANGUAGE CPP #-}' "$fixtures/WholeTransport.hs" > "$source"
refuse 'checked native transport requires an unpreprocessed source file' "$flag"
cp "$fixtures/WholeTransport.hs" "$source"
printf '#!/bin/sh\ncp "$2" "$3"\n' > pass-through
chmod +x pass-through
refuse 'checked native transport requires an unpreprocessed source file' \
    "$flag" -F -pgmF "$work/pass-through"
sha256sum --quiet -c before-preprocessing.sha
printf 'PASS rejected preprocessing preserves the existing native pair\n'

sed "1i{-# OPTIONS_GHC $flag #-}" "$fixtures/WholeTransport.hs" > "$source"
sed -e 's/import Sample.Transport (retag)/import Sample.WholeTransport (transport)/' \
    -e 's/relay = retag /relay = transport /' "$fixtures/RowClient.hs" > "$work/src/Client.hs"
check_dir="$work/check-only"
"${ghc[@]}" --make -fno-code -i"$work/src" -hidir "$check_dir/hi" -odir "$check_dir/obj" \
    "$work/src/Client.hs"
test ! -e "$check_dir/hi/Sample/WholeTransport.hi"
test ! -e "$check_dir/hi/Main.hi"
test ! -e "$check_dir/obj/Sample/WholeTransport.o"
test ! -e "$check_dir/obj/Main.o"
mkdir -p "$check_dir"
"${ghc[@]}" --make -i"$work/src" -hidir "$check_dir/hi" -odir "$check_dir/obj" \
    "$work/src/Client.hs" -o "$check_dir/client"
test "$("$check_dir/client")" = '(17,27,True,True)'
printf 'PASS mixed check-only graph writes no interface or object and then builds native code\n'

for opt in 0 2; do
    "${ghc[@]}" --make -i"$work/src" -outputdir "$work/make-$opt" \
        "-O$opt" -dcore-lint -dstg-lint "$work/src/Client.hs" -o "$work/client-$opt"
    test ! -e "$work/make-$opt/Sample/WholeTransport.gbc"
    nm -u "$work/make-$opt/Main.o" > symbols.txt
    grep -Eq 'SampleziWholeTransport_transport_(info|closure)$' symbols.txt
    result=$("$work/client-$opt")
    test "$result" = '(17,27,True,True)'
    printf 'PASS mixed --make graph -O%s %s\n' "$opt" "$result"
done

sed "1i{-# OPTIONS_GHC $flag #-}" "$fixtures/FiberTransport.hs" > "$work/src/Sample/FiberTransport.hs"
cp "$fixtures/FiberClient.hs" "$work/src/FiberClient.hs"
for opt in 0 2; do
    out="$work/fiber-$opt"
    "${ghc[@]}" --make -i"$work/src" -outputdir "$out" "-O$opt" \
        -dcore-lint -dstg-lint "$work/src/FiberClient.hs" -o "$out-client"
    nm -u "$out/Main.o" > symbols.txt
    grep -Eq 'SampleziFiberTransport_transport_(info|closure)$' symbols.txt
    test "$("$out-client")" = 42
    printf 'PASS mixed --make open-index equality -O%s\n' "$opt"

    # The client sees only the ordinary callback provider's interface and objects.
    callback="$work/callback-$opt"
    imports=(-i -i"$out" -i"$callback/interfaces")
    lints=("-O$opt" -dcore-lint -dstg-lint -dcmm-lint)
    mkdir -p "$callback"/{provider,client,interfaces/Sample}
    (
        cd "$callback/provider"
        cp "$fixtures/NatNativeCallbackProvider.hs" .
        "${ghc[@]}" "${lints[@]}" "${imports[@]}" -c \
            -fomit-interface-pragmas -fno-write-source-equations \
            -ohi ../interfaces/Sample/CallbackProof.hi -o ../interfaces/Sample/CallbackProof.o \
            NatNativeCallbackProvider.hs
        "${ghc[@]}" --show-iface ../interfaces/Sample/CallbackProof.hi > callback.iface
        grep -FA8 '  withProof ::' callback.iface | grep -Fq 'forall (m %L ::'
        grep -FA8 '  withProof ::' callback.iface | grep -Fq 'WithheldBody'
    )
    (
        cd "$callback/client"
        cp "$fixtures/NatNativeCallbackClient.hs" .
        "${ghc[@]}" "${lints[@]}" "${imports[@]}" -c NatNativeCallbackClient.hs
        "${ghc[@]}" "${lints[@]}" NatNativeCallbackClient.o \
            ../interfaces/Sample/CallbackProof.o "$out"/Sample/{Rows,FiberTransport}.o -o callback-client
        test "$(./callback-client)" = '(42,True)'
        status=0
        "${ghc[@]}" "${imports[@]}" -fno-code -fforce-recomp -DPROGRAMMATIC_CALLBACK \
            -c NatNativeCallbackClient.hs > programmatic.log 2>&1 || status=$?
        if [[ $status != 1 ]] || ! grep -Fq '[GHC-43987]' programmatic.log ||
           ! grep -Fq 'This context cannot apply an erased logical forall.' programmatic.log; then
            cat programmatic.log >&2
            printf 'Expected refusal of a programmatic callback, got exit %s\n' "$status" >&2
            exit 1
        fi
    )
    printf 'PASS source-hidden logical callback proof and lazy row demand -O%s\n' "$opt"
done

if "${ghc[@]}" -c -i"$work/fiber-0" -DUNJUSTIFIED -fforce-recomp -fno-code \
    "$work/src/FiberClient.hs" > direct.log 2>&1; then
    echo 'neutral right identity accepted without its evidence' >&2
    exit 1
fi
grep -Fq 'Join' direct.log
grep -Fq 'match type' direct.log
printf 'REJECT direct Refl at the open family index\n'

sha256sum "$work/make-0/Sample/WholeTransport.hi" \
          "$work/make-0/Sample/WholeTransport.o" > make-old.sha
sed '1i{-# OPTIONS_GHC -no-keep-hi-files -no-keep-o-files #-}' "$source" > no-keep.hs
cp no-keep.hs "$source"
if "${ghc[@]}" --make -i"$work/src" -outputdir "$work/make-0" -O0 -dcore-lint -dstg-lint \
    "$work/src/Client.hs" -o "$work/client-0" > refused.log 2>&1; then
    echo 'unexpected checked native driver success with temporary outputs' >&2
    exit 1
fi
grep -Fq 'unsupported checked native transport compilation mode' refused.log \
    || { cat refused.log >&2; exit 1; }
sha256sum --quiet -c make-old.sha
printf 'PASS rejected temporary outputs preserve the existing --make pair\n'

check_example() {
    local case_name=$1 label=$2 expected=$3 provider="NatNative${1}Transport" client="NatNative${1}Client"
    local opt here result variant status
    for opt in 0 2; do
        here="$work/$case_name-$opt"
        mkdir -p "$here"/{provider,client,interfaces}
        cp "$fixtures/NativeNatSchema.hs" "$fixtures/$provider.hs" "$here/provider/"
        cp "$fixtures/$client.hs" "$here/client/"
        (
            cd "$here/provider"
            flags=("-O$opt" -dcore-lint -dstg-lint -odir ../interfaces -hidir ../interfaces)
            "${ghc[@]}" "${flags[@]}" -c NativeNatSchema.hs
            "${ghc[@]}" "${flags[@]}" -i../interfaces "$flag" -c "$provider.hs"
            if [[ "$case_name" == Assoc && "$opt" == 0 ]]; then
                mkdir wrong-parameters
                sed 's/reflectEq (associate @m @k n)/reflectEq (associate @k @m n)/' \
                    "$provider.hs" > "wrong-parameters/$provider.hs"
                status=0
                "${ghc[@]}" -fforce-recomp -i../interfaces "$flag" \
                    -c "wrong-parameters/$provider.hs" > rejected.log 2>&1 || status=$?
                [[ "$status" == 1 ]] && grep -Fq 'proof must forward the lexical erased parameters in order' rejected.log || {
                    cat rejected.log >&2
                    exit 1
                }
                test ! -e "wrong-parameters/$provider.o"
                printf 'REJECT reordered logical association parameters\n'
            fi
        )
        (
            cd "$here/client"
            "${ghc[@]}" "-O$opt" -dcore-lint -dstg-lint -i -i../interfaces -c "$client.hs"
            nm -u "$client.o" | grep -Eq "${provider}_transport_(info|closure)$"
            "${ghc[@]}" "$client.o" ../interfaces/NativeNatSchema.o "../interfaces/$provider.o" -o run
            result=$(./run)
            test "$result" = "$expected"
            printf 'PASS source-hidden %s transport -O%s %s\n' "$label" "$opt" "$result"
            if [[ "$case_name" == List && "$opt" == 0 ]]; then
                for variant in PROGRAMMATIC_TAIL PUNNED_NIL PARTIAL_BIT; do
                    status=0
                    "${ghc[@]}" -fforce-recomp -fno-code -i -i../interfaces -D"$variant" \
                        -c "$client.hs" > rejected.log 2>&1 || status=$?
                    [[ "$status" == 1 ]] && grep -Fq '[GHC-43987]' rejected.log || {
                        cat rejected.log >&2
                        exit 1
                    }
                done
                printf 'REJECT programmatic tail, punned type constructor and partial list field\n'
                "${ghc[@]}" -fforce-recomp -dcore-lint -dstg-lint -i -i../interfaces -DNO_PUNS -c "$client.hs"
                "${ghc[@]}" "$client.o" ../interfaces/NativeNatSchema.o "../interfaces/$provider.o" -o run-no-puns
                test "$(./run-no-puns)" = "$expected"
                printf 'PASS source-hidden list transport NoListTuplePuns %s\n' "$expected"
            fi
        )
    done
}
check_example Double doubling '(17,19)'
check_example List list '([False,True],[False])'
check_example Assoc associativity '[7,8]'

boxed="$work/boxed"
mkdir -p "$boxed/provider/Sample" "$boxed/client" "$boxed/build"
cp "$fixtures/Rows.hs" "$boxed/provider/Sample"
cp "$fixtures/NatNativeBoxedTheorem.hs" "$boxed/provider/Sample/BoxedTheorem.hs"
cp "$fixtures/NatNativeBoxedClient.hs" "$boxed/client/Client.hs"
(
    cd "$boxed/provider"
    outputs=(-odir ../build -hidir ../build)
    "${ghc[@]}" "${outputs[@]}" -c Sample/Rows.hs
    "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -fno-code -c Sample/BoxedTheorem.hs
    test ! -e ../build/Sample/BoxedTheorem.hi
    test ! -e ../build/Sample/BoxedTheorem.o
    "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -O2 -dcore-lint -dstg-lint -c Sample/BoxedTheorem.hs
    "${ghc[@]}" --show-iface ../build/Sample/BoxedTheorem.hi > theorem.iface
    grep -Fq 'interface Sample.BoxedTheorem [self-recomp]' theorem.iface
    grep -Fq 'n %L' theorem.iface
    grep -Fq 'WithheldBody' theorem.iface
    nm -a ../build/Sample/BoxedTheorem.o > theorem.symbols
    grep -Fq 'SampleziBoxedTheorem_rightIdentity_closure' theorem.symbols
    grep -Fq 'Equality_Refl_con_info' theorem.symbols
    if grep -Fq 'retainedRightIdentity' theorem.symbols; then exit 1; fi

    sed 's/retainedRightIdentity Start = Refl/retainedRightIdentity Start = error "bottom"/' \
        Sample/BoxedTheorem.hs > Bottom.hs
    if "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -c Bottom.hs > refused.log 2>&1; then
        exit 1
    fi
    grep -Fq 'base must return Refl' refused.log
    printf 'REJECT same-typed bottom witness for boxed reflection\n'
)
(
    cd "$boxed/client"
    for opt in 0 2; do
        "${ghc[@]}" "-O$opt" -fforce-recomp -dcore-lint -dstg-lint -i -i../build -c Client.hs
        nm -u Client.o | grep -Fq 'SampleziBoxedTheorem_rightIdentity_closure'
        "${ghc[@]}" Client.o ../build/Sample/Rows.o ../build/Sample/BoxedTheorem.o -o run
        test "$(./run cold)" = cold
        test "$(./run)" = Refl
        printf 'PASS source-hidden boxed equality -O%s cold and seq/case Refl\n' "$opt"
    done
)

boxed_list="$work/boxed-list"
mkdir -p "$boxed_list"/{provider,client,build}
cp "$fixtures/NativeNatSchema.hs" "$fixtures/NatNativeBoxedList.hs" "$boxed_list/provider"
cp "$fixtures/NatNativeBoxedListClient.hs" "$boxed_list/client/Client.hs"
(
    cd "$boxed_list/provider"
    outputs=(-odir ../build -hidir ../build)
    "${ghc[@]}" "${outputs[@]}" -c NativeNatSchema.hs
    "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -O2 -dcore-lint -dstg-lint -c NatNativeBoxedList.hs
    sed -e 's/(AppendBits)/(DiscardBit, DropBits)/' \
        -e "s/AppendBits xs '\[\] :~: xs/DiscardBit xs :~: DropBits xs/" \
        NatNativeBoxedList.hs > Drop.hs
    if "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -c Drop.hs > refused.log 2>&1; then
        exit 1
    fi
    grep -Fq 'list induction step must preserve the data fields and recurse on the tail' refused.log
    if "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -fno-code -c Drop.hs > refused.log 2>&1; then
        exit 1
    fi
    grep -Fq 'list induction step must preserve the data fields and recurse on the tail' refused.log
    printf 'REJECT boxed list theorem whose step drops the head\n'
)
(
    cd "$boxed_list/client"
    for opt in 0 2; do
        "${ghc[@]}" "-O$opt" -fforce-recomp -dcore-lint -dstg-lint -i -i../build -c Client.hs
        nm -u Client.o | grep -Fq 'NatNativeBoxedList_appendRight_closure'
        "${ghc[@]}" Client.o ../build/NativeNatSchema.o ../build/NatNativeBoxedList.o -o run
        test "$(./run)" = Refl
        printf 'PASS source-hidden boxed list equality -O%s\n' "$opt"
    done
)

boxed_assoc="$work/boxed-assoc"
mkdir -p "$boxed_assoc"/{provider,client,build}
cp "$fixtures/NativeNatSchema.hs" "$fixtures/NatNativeBoxedAssoc.hs" \
    "$fixtures/NatNativeSuccRight.hs" "$boxed_assoc/provider"
cp "$fixtures/NatNativeBoxedAssocClient.hs" "$boxed_assoc/client/Client.hs"
(
    cd "$boxed_assoc/provider"
    outputs=(-odir ../build -hidir ../build)
    "${ghc[@]}" "${outputs[@]}" -c NativeNatSchema.hs
    "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -O2 -dcore-lint -dstg-lint -c NatNativeBoxedAssoc.hs
    "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -O2 -dcore-lint -dstg-lint -c NatNativeSuccRight.hs
    nm -a ../build/NatNativeBoxedAssoc.o > assoc.symbols
    grep -Fq 'NatNativeBoxedAssoc_assoc_closure' assoc.symbols
    grep -Fq 'Equality_Refl_con_info' assoc.symbols
    if grep -Fq 'NatNativeBoxedAssoc_associate' assoc.symbols; then exit 1; fi

    sed 's/reflectEq (associate @m @k n)/reflectEq (associate @k @m n)/'         NatNativeBoxedAssoc.hs > Reordered.hs
    if "${ghc[@]}" "${outputs[@]}" -i../build "$flag" -c Reordered.hs > refused.log 2>&1; then
        exit 1
    fi
    grep -Fq 'proof must forward the lexical erased parameters in order' refused.log
    printf 'REJECT reordered logical parameters for boxed associativity\n'
)
(
    cd "$boxed_assoc/client"
    for opt in 0 2; do
        "${ghc[@]}" "-O$opt" -fforce-recomp -dcore-lint -dstg-lint -i -i../build -c Client.hs
        nm -u Client.o | grep -Fq 'NatNativeBoxedAssoc_assoc_closure'
        nm -u Client.o | grep -Fq 'NatNativeSuccRight_succRight_closure'
        "${ghc[@]}" Client.o ../build/NativeNatSchema.o ../build/NatNativeBoxedAssoc.o \
            ../build/NatNativeSuccRight.o -o run
        test "$(./run)" = Refl
        printf 'PASS source-hidden boxed associativity and successor -O%s case Refl\n' "$opt"
    done
)

helper_case="$work/ordinary-helper"
mkdir -p "$helper_case/provider/Sample" "$helper_case/client"
cp "$fixtures/Rows.hs" "$helper_case/provider/Sample"
cp "$fixtures/NatNativeOrdinaryHelper.hs" "$helper_case/provider/Sample/OrdinaryHelper.hs"
cp "$fixtures/NatNativeOrdinaryHelperClient.hs" "$helper_case/client/Client.hs"
for opt in 0 2; do
    out="$helper_case/out-$opt"
    (
        cd "$helper_case/provider"
        flags=("-O$opt" -dcore-lint -dstg-lint -hidir "$out" -odir "$out")
        "${ghc[@]}" "${flags[@]}" -c Sample/Rows.hs
        "${ghc[@]}" "${flags[@]}" -i"$out" "$flag" -c Sample/OrdinaryHelper.hs
        nm -a "$out/Sample/OrdinaryHelper.o" > provider.symbols
        grep -Fq 'SampleziOrdinaryHelper_helper_closure' provider.symbols
        grep -Fq 'SampleziOrdinaryHelper_transport_closure' provider.symbols
        if [[ $opt == 0 ]]; then
            sha256sum "$out"/Sample/OrdinaryHelper.{hi,o} > provider.sha
            sed 's/^helper force = .*/helper force = helper force/' Sample/OrdinaryHelper.hs > Rejected.hs
            if "${ghc[@]}" "${flags[@]}" -i"$out" "$flag" -c Rejected.hs > refused.log 2>&1; then
                exit 1
            fi
            grep -Fq 'expected at most one independent nonrecursive ordinary helper' refused.log
            sed 's/reflectEq (rightIdentity n)/reflectEq (id n)/' Sample/OrdinaryHelper.hs > Rejected.hs
            if "${ghc[@]}" "${flags[@]}" -i"$out" "$flag" -c Rejected.hs > refused.log 2>&1; then
                exit 1
            fi
            grep -Fq 'expected the exact local proof binding' refused.log
            sha256sum --quiet -c provider.sha
            printf 'REJECT recursive helper and nonlocal witness and preserve checked native pair\n'
        fi
    )
    (
        cd "$helper_case/client"
        "${ghc[@]}" "-O$opt" -fforce-recomp -dcore-lint -dstg-lint -i -i"$out" -c Client.hs
        nm -u Client.o | grep -Eq 'SampleziOrdinaryHelper_transport_(info|closure)$'
        "${ghc[@]}" Client.o "$out"/Sample/{Rows,OrdinaryHelper}.o -o run
        test "$(./run)" = '(9,23,True,True)'
        printf 'PASS source-hidden ordinary helper with checked transport -O%s\n' "$opt"
    )
done
