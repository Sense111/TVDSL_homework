#!/bin/sh
# Демонстрация второго бэкенда: одна и та же функция на JVM и в машинном коде через LLVM IR.
# Нужен clang: переменная FUNNY_CLANG (можно с аргументами) или clang в PATH.
set -eu
cd "$(dirname "$0")"
file=examples/llvm/subset.funny
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
./funnyc llvm "$file" -o "$out" > /dev/null
${FUNNY_CLANG:-clang} "$out/module.ll" -O1 -o "$out/module"
status=0
for call in "calc 1 4" "quot -7 2" "wrap 2147483647" "gcd 1071 462" "collatz 27" "fib 20" "both true false"; do
    # shellcheck disable=SC2086  # аргументы разделяются по пробелам намеренно
    jvm=$(./funnyc run "$file" $call -o "$out/jvm")
    # shellcheck disable=SC2086
    native=$("$out/module" $call)
    if [ "$jvm" = "$native" ]; then echo "ok   $call: $native"; else echo "FAIL $call: JVM '$jvm', LLVM '$native'"; status=1; fi
done
exit $status
