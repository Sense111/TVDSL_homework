#!/bin/sh
# Проверяет три модели стека в NuSMV, пишет logs/* и сверяет результаты с ожидаемыми.
# Путь к NuSMV: переменная NUSMV или NuSMV в PATH.
set -eu
cd "$(dirname "$0")"
nusmv=${NUSMV:-NuSMV}
mkdir -p logs
status=0

# expect <модель> <ожидаемые вердикты P1..P4 и двух проверок достижимости>
expect() {
    log="logs/$1.log"
    "$nusmv" "$1.smv" > "$log" 2>&1
    # NuSMV печатает сначала CTL, затем LTL, поэтому вердикты сопоставляются по тексту формулы
    got=""
    for formula in 'depth <= MaxDepth' '!outOfBounds' 'watch != returnedWrong' 'watch = waiting ->' \
                   '!(depth = MaxDepth)' 'pc = mainDone)'; do
        verdict=$(grep -F -- '-- specification' "$log" | grep -F -- "$formula" | sed 's/.* is //')
        got="$got $verdict"
    done
    if [ "${got# }" = "$2" ]; then echo "ok   $1:$got"; else echo "FAIL $1: получено$got, ожидалось $2"; status=1; fi
}

expect stack_ok           "true true true true false false"
expect stack_no_guard     "false false false false false false"
expect stack_wrong_return "true true false false false false"
exit $status
