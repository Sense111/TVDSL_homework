# Финал проекта: компилятор Funny для JVM

CLI принимает `.funny`, выдаёт `.class` и запускает функции. Фронтенд, IR, оптимизации и кодогенерация переиспользуются из предыдущих этапов; здесь добавлены CLI, исполнитель, приёмочные тесты и бонусы проекта. Устройство компилятора и принятые решения описаны в [REPORT.md](REPORT.md).

## Требования

Для компиляции и запуска нужны JDK 21 и Leiningen. Бонусам и полному прогону тестов нужны ещё внешние инструменты:

| Инструмент | Для чего | Как указать |
|---|---|---|
| Z3 (проверялось на 5.4.1) | `verify`, `validate`, их тесты | переменная `Z3` или `z3` в `PATH` |
| clang | сборка LLVM IR, тесты бэкенда, `llvm-demo.sh` | переменная `FUNNY_CLANG` (можно с аргументами) или `clang` в `PATH` |
| NuSMV 2.6.0 | `stack-model/run.sh` | переменная `NUSMV` или `NuSMV` в `PATH` |

Без прав администратора Z3 и clang (в составе Zig) можно поставить в виртуальное окружение; проверялось с Zig 0.17.1:

```sh
python3 -m venv ~/.local/tvdsl-tools/venv
~/.local/tvdsl-tools/venv/bin/pip install z3-solver ziglang
export Z3=~/.local/tvdsl-tools/venv/bin/z3
export FUNNY_CLANG="$HOME/.local/tvdsl-tools/venv/bin/python -m ziglang cc"
```

NuSMV скачивается архивом с <https://nusmv.fbk.eu>.

## Запуск

Из каталога `tfinal`:

```sh
./funnyc compile examples/ok/arithmetic.funny -o out
./funnyc run examples/ok/multi_return.funny withMax '[2,9,4]'
```

Второй вызов печатает:

```
b = [9,9,4]
mx = 9
```

`funnyc` при первом запуске и после изменения исходников собирает `target/funnyc.jar` (`lein uberjar`). Без обёртки: `lein run -- run <файл> <функция> [аргументы...]`.

```
funnyc compile <файл.funny> [опции]
funnyc run <файл.funny> <функция> [аргументы...] [опции]
funnyc llvm <файл.funny> [опции]
funnyc verify <файл.funny> [--overflow] [--timeout <сек>] [--smt-dir <каталог>]
funnyc validate <файл.funny | пара.edn> [--timeout <сек>] [--smt-dir <каталог>]
```

| Опция | Значение |
|---|---|
| `-o <каталог>` | куда писать `.class`, по умолчанию `out` |
| `--class <имя>` | имя класса через точку, по умолчанию `funny.Module` |
| `--no-optimize` | выключить оптимизации IR |
| `--cse` | включить устранение общих подвыражений |
| `--runtime-asserts` | проверять `assert`/`assume` при выполнении |
| `--tuple record` | несколько возвратов — объект класса `<Модуль>$<функция>Result` вместо массива |
| `--arrays raw` | массивы — `int[]` и `t1.RawArrays` вместо `ImmutableIntArray` |

Аргументы `run`: `int` задаётся числом (`-5`), `bool` — `true` или `false`, `int[]` — списком (`'[1,2,3]'`, `'[]'`).

| Код возврата | Когда |
|---|---|
| 0 | успех |
| 1 | ошибки компиляции, в stderr `файл:строка:столбец: фаза error: сообщение`; `.class` не пишется |
| 2 | неверная команда, опция, имя функции или аргумент; файл не найден |
| 3 | исключение при выполнении (деление на 0, выход за границы, переполнение стека, нарушенная проверка) |
| 4 | `verify` доказал не все цели; `validate` нашёл различие или не смог проверить блок |

В каталоге вывода лежат все нужные классы (модуль, классы результата и `t1/ImmutableIntArray.class` или `t1/RawArrays.class`), поэтому его достаточно указать как classpath для кода на Java.

## Демонстрации бонусов

```sh
./funnyc run examples/ok/contracts.funny ignored 5 --runtime-asserts   # AssertionError
./funnyc verify examples/vc/bad/wrong_postcondition.funny              # контрпример
./verify-all.sh                       # массовая проверка контрактов: examples/vc/good и bad
./funnyc validate examples/tv/broken/div_self.edn --smt-dir out/smt    # SMT-LIB и модель
./llvm-demo.sh                        # одинаковые результаты JVM и LLVM
./stack-model/run.sh                  # модели стека в NuSMV
```

## Тесты

```sh
lein test
```

Нужны Z3 и clang (см. «Требования»).

| Файл | Что проверяет |
|---|---|
| `test/tfinal/programs_test.clj` | `examples/ok` против эталонных результатов (с оптимизациями, без них и с CSE); `examples/errors` — фаза, строка и текст ошибки; `examples/runtime` — исключения JVM |
| `test/tfinal/upstream_test.clj` | 42 примера курса из `examples/upstream` |
| `test/tfinal/cli_test.clj` | команды, формат вывода, коды возврата, запуск `.class` изолированным загрузчиком |
| `test/tfinal/differential_test.clj` | 300 случайных программ: байт-код (в том числе с бонусными ABI) против интерпретатора неоптимизированного IR |
| `test/tfinal/runtime_asserts_test.clj` | проверки во время выполнения |
| `test/tfinal/abi_test.clj` | record-возвраты и `int[]` во всех сочетаниях |
| `test/tfinal/vc_test.clj` | условия корректности: примеры и случаи, где нельзя доказать ложное |
| `test/tfinal/tv_test.clj` | translation validation, в том числе испорченный проход |
| `test/tfinal/llvm_test.clj` | нативные бинарники против JVM, включая 60 случайных функций |

Тесты отдельных этапов запускаются `lein test` в каталогах `hw1`–`hw4`, `t0`, `t1`.

`examples/upstream` — копия `project/examples` из [репозитория курса](https://github.com/nsu-fit/TVDSL).
