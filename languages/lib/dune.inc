(rule
 (mode promote)
 (action
  (with-stdout-to english.ml
    (run %{exe:../gen/ocaml.exe} %{dep:../english.json}))))

(rule
 (mode promote)
 (action
  (with-stdout-to french.ml
    (run %{exe:../gen/ocaml.exe} %{dep:../french.json}))))

(rule
 (mode promote)
 (action
  (with-stdout-to polish.ml
    (run %{exe:../gen/ocaml.exe} %{dep:../polish.json}))))

(library
 (name languages)
 (public_name catala.languages)
 (libraries catala.runtime_ocaml re locale)
 (flags (:standard -linkall))
 (wrapped false)
 (modules languages english french polish))