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
* [#1152](https://github.com/CatalaLang/catala/pull/1152) Fixes:
  - `clerk build` ignoring the `--trace` option;
  - Makes trace mechanism reentrant in the java backend.

* [#1142](https://github.com/CatalaLang/catala/pull/1142) Traces now report
  the declaration position of local variables and tuples
* [#1145](https://github.com/CatalaLang/catala/pull/1145) Traces now tell
  which variable an assignment of a scope call input defines

* [#1137](https://github.com/CatalaLang/catala/pull/1137) Fix a bug in
  the java backend that was missing a duration division operator

* [#1132](https://github.com/CatalaLang/catala/pull/1132) Fix issues
  in the Java generation: generated class names could clash in some
  situations, maven groupId was based on verbatim clerk project's name
  which could be syntactically invalid.

* [#1129](https://github.com/CatalaLang/catala/pull/1129) Auto-completion is now
  [available](https://book.catala-lang.org/en/1-1-1-linux-mac-wsl.html?highlight=complet#setting-up-shell-completion)
  in the CLI.

* [#1118](https://github.com/CatalaLang/catala/pull/1118) Clerk variable
  overrides can now refer to the original value of the variable.

* [#1113](https://github.com/CatalaLang/catala/pull/1113) Add the
  `use_libraries` field to `clerk.toml`, allowing external modules to rely on
  external backend-specific libraries.
* [#1082](https://github.com/CatalaLang/catala/pull/1082) New lint warning
  for local variables (`let ... in`) that are never used.

* [#1058](https://github.com/CatalaLang/catala/pull/1058) Fixes a bug
  in the JSON output format of enumerations yielding errors such as:
  `Invalid_argument("Json_encoding.construct: consequence of non
  exhaustive Json_encoding.string_enum` and
  `Invalid_argument("Json_encoding.construct: consequence of bad
  union")`

* [#1069](https://github.com/CatalaLang/catala/pull/1069) Revamp of
  the `--trace` mechanism:
  - Added support in the `Java` backend;
  - Added `clerk run --trace ...` options.

* [#1075](https://github.com/CatalaLang/catala/pull/1075) Fixes a bug
  where, for large Catala programs, the java generated code is too
  large and would yield "code too large" error. We now split large
  methods into smaller methods whenever necessary.
  Also, removed law headings from positions in Java (same as C).

* [#1072](https://github.com/CatalaLang/catala/pull/1072) Handling of
  dependencies between Clerk targets:
  - Changes in `clerk.toml`:
    * added a `target.dependencies` field
    * removed the `target.include_sources` and `target.include_objects` fields.
      The new `--obj` CLI flag can now be used to install compiled objects to
      the targets directory
    * added a global `include_sources` field (on by default)
    * added a global project `name` field
  - Multiple targets and/or backends can now be specified to `clerk` commands
    `build`, `test` and `run`
  - `clerk` now also allows `--backend all` to compile/test/run all compatible
    backends
  - When building targets defined in `clerk.toml`, `clerk build` now generates
    library definition files in OCaml and Python (Java (#1093) and C (#1099)
    have been added in subsequent PRs)
  - In general, better handling of caching and faster builds (made sure in
    particular that the underlying `ninja` build process is run only once)

* [#1087](https://github.com/CatalaLang/catala/pull/1087/) Escape
  non-ascii characters in Java backend strings as unicode. All Java
  strings are now agnostic of encodings.

* [#1092](https://github.com/CatalaLang/catala/pull/1092) Fixes a bug
  in the `--gen-external` template generator where the generated OCaml
  code did not match the `ExternalType` functor signature: `equal` and
  `compare` were missing the `_pos` parameter, and `from_json` had
  incorrect signature `_pos t` instead of `_pos _s`.

* [#1093](https://github.com/CatalaLang/catala/pull/1093) Improvements
  over java target generation:
  - Added in the generated java target files the proper package and
    import declaration relative to, resp., their own package and
    (transitive) dependencies.
  - Following [#1072](https://github.com/CatalaLang/catala/pull/1072),
    building java targets now also generates a `maven` file
    (`pom.xml`) which can be used to easily compile and generate `jar`
    files.

* [#1110](https://github.com/CatalaLang/catala/pull/1110) Changes in
  `clerk.toml`:
  - `include_dirs` is now recursive and defaults to the project root
  - `exclude_dirs` is now available
  - they no longer control visibility, but the directories that will
    be scanned for sources by `clerk`.
* [#1101](https://github.com/CatalaLang/catala/pull/1101) Check trace
  assertion feature
  - Added a new line token in lexer_common to recognize the asserted trace
    variables declared by `#[testcase.variable]`
  - Added a new module "trace_assertion" in clerk to look those variables up
    in the trace and check their values
  - Linking that in catala so that test or interpret command fails when an
    asserted trace variable does not match the trace