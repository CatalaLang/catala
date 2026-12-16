## Changes since 1.3.2

One line per change, be concise and explicit. Document only external changes
in behavior visible for the end-users of the tooling.

* [#1179](https://github.com/CatalaLang/catala/pull/1179) **Breaking:**
  `List.sequence of begin, end` now includes `end`, as it was documented:
  `sequence of 3, 6 = [ 3; 4; 5; 6 ]`.
* [#1177](https://github.com/CatalaLang/catala/pull/1177) Fixes a
  "code too large" error in Java that occurs when trying to compile a
  file that has too many tests.
* [#1174](https://github.com/CatalaLang/catala/pull/1174) Adds the C functions
  `catala_deep_copy` and `catala_deep_free` in the runtime.
* [#1194](https://github.com/CatalaLang/catala/pull/1194) Python
  runtime: `from catala_runtime import *` no longer re-exports modules and
  helpers the runtime imports for itself (`json`, `math`, `copy`, `List`,
  `Callable`...); external Python modules must import them explicitly.
* [#1176](https://github.com/CatalaLang/catala/pull/1176) In 'with pattern'
  constructs, it is now possible to match several cases to the same outcome.
* [#1175](https://github.com/CatalaLang/catala/pull/1175),
  [#1236](https://github.com/CatalaLang/catala/pull/1236) Warnings can now be
  selectively enabled or disabled using either the command-line or the
  `clerk.toml` file.
