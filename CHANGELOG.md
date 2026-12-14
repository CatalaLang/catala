## Changes since 1.3.2

One line per change, be concise and explicit. Document only external changes
in behavior visible for the end-users of the tooling.

* [#1230](https://github.com/CatalaLang/catala/pull/1230) `catala proof`
  handles internal and context variables: it checks conditions that use
  them, reports context variables and functions that can be empty or have
  no definition, and no longer raises false alarms on context arguments of
  scope calls.
* [#1230](https://github.com/CatalaLang/catala/pull/1230) `catala proof -O` handles
  conditional definitions: it no longer warns that they might be empty when
  they cannot be, and reports their overlaps.
* [#1230](https://github.com/CatalaLang/catala/pull/1230) `catala proof` no
  longer prints a counterexample in which a decimal is irrational: it says
  the counterexample could not be printed.
* [#1230](https://github.com/CatalaLang/catala/pull/1230) `catala proof` encodes
  number literals exactly: decimals with more than 12 significant digits
  no longer cause missed or spurious overlaps, and large integers no
  longer crash it.
* [#1179](https://github.com/CatalaLang/catala/pull/1179) **Breaking:** `List.sequence of begin, end` now includes `end`, as
  documented: `sequence of 3, 6 = [ 3; 4; 5; 6 ]`.
* [#1177](https://github.com/CatalaLang/catala/pull/1177) Fixes a
  "code too large" error in Java that occurs when trying to compile a
  file that has too many tests.

* [#1174](https://github.com/CatalaLang/catala/pull/1174) Adds the C functions 
`catala_deep_copy` and `catala_deep_free` in the runtime.
* [#1175](https://github.com/CatalaLang/catala/pull/1175) Lints can be toggled
  with `--enable-lint`/`--disable-lint` (`catala` and `clerk`) or
  `enable_lints`/`disable_lints` in `clerk.toml`.
* [#1194](https://github.com/CatalaLang/catala/pull/1194) Python
  backend: identifiers clashing with names used by the generated code or
  the runtime (e.g. a struct field `name`, a structure `Array`) are now
  renamed instead of producing broken Python code.
* [#1194](https://github.com/CatalaLang/catala/pull/1194) Python
  runtime: `from catala_runtime import *` no longer re-exports modules and
  helpers the runtime imports for itself (`json`, `math`, `copy`, `List`,
  `Callable`...); external Python modules must import them explicitly.
* [#1176](https://github.com/CatalaLang/catala/pull/1176) Or-patterns
