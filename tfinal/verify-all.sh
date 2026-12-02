#!/bin/sh
# Массовая проверка контрактов: все examples/vc/good должны доказываться (unsat),
# для каждого examples/vc/bad должен найтись контрпример (sat с моделью).
# Нужен Z3: переменная окружения Z3 или z3 в PATH.
cd "$(dirname "$0")" || exit 2
status=0
for file in examples/vc/good/*.funny examples/vc/bad/*.funny; do
    out=$(./funnyc verify "$file" "$@")
    code=$?
    case "$file" in
        */good/*) [ $code -eq 0 ] && verdict=ok || verdict=FAIL ;;
        *) { [ $code -eq 4 ] && printf '%s\n' "$out" | grep -q 'КОНТРПРИМЕР'; } && verdict=ok || verdict=FAIL ;;
    esac
    echo "== $verdict (код $code) $file"
    printf '%s\n' "$out"
    [ $verdict = ok ] || status=1
done
[ $status -eq 0 ] && echo "Все результаты соответствуют ожиданиям." || echo "ЕСТЬ РАСХОЖДЕНИЯ"
exit $status
