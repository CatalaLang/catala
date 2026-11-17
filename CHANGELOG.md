## Changes since 1.3.2

One line per change, be concise and explicit. Document only external changes
in behavior visible for the end-users of the tooling.

* [#1179](https://github.com/CatalaLang/catala/pull/1179) **Breaking:** `List.sequence of begin, end` now includes `end`, as
  documented: `sequence of 3, 6 = [ 3; 4; 5; 6 ]`.
* [#1177](https://github.com/CatalaLang/catala/pull/1177) Fixes a
  "code too large" error in Java that occurs when trying to compile a
  file that has too many tests.

* [#1174](https://github.com/CatalaLang/catala/pull/1174) Adds the C functions 
`catala_deep_copy` and `catala_deep_free` in the runtime.
* [#1176](https://github.com/CatalaLang/catala/pull/1176) Or-patterns
