## Changes since 1.3.2

One line per change, be concise and explicit. Document only external changes
in behavior visible for the end-users of the tooling.

* [#1193](https://github.com/CatalaLang/catala/pull/1193) `catala proof` encodes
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
