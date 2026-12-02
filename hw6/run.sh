#!/bin/sh
# Компилирует hw6.funny компилятором проекта и проверяет спецификации на ограниченных областях.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../tfinal"
exec lein run -m clojure.main "$here/check.clj" "$here/hw6.funny"
