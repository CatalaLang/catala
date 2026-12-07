# `catala-doc`

Multi-target documentation generator for Catala projects. It parses Catala source files (via `catala.surface`) and plain Markdown files into a shared intermediate representation (`Doc_ir.document`) and emits documentation for several Markdown dialects or standalone HTML5, running in parallel through Ninja by default.

## Usage

Install alongside `catala` (e.g. `opam install .`), then run `catala-doc --help` for CLI flags.

```bash
# Default target (html) from '.' into '_build/doc'
catala-doc

# Other targets: html, gitlab-wiki, mkdocs, zensical, mdbook, markdown, gfm, pure-markdown
catala-doc --target mdbook --src . --out _build/doc --strict --clean
```

Configuration is auto-discovered from `docgen.toml` (CLI flags take precedence). Supported sections include `target`, `src_dir`, `out_dir`, `lang`, `strict`, `clean`, `glossary`, `css`, `export_metadata`, `[repo]`, `[ignore]`, `[icons]`, `[admonition_icons]`, `[i18n]`, `[status]`, and `[hooks]` (`post`). See [src/config.mli](src/config.mli) for the full schema and [examples/README.md](examples/README.md) for sample site configs (`mkdocs.yml`, `zensical.toml`, `book.toml`) and post-build hook examples.

## Adding New Targets

To add a Markdown dialect, implement `Markdown_backend.DIALECT` in `src/targets/` and register it in `src/targets/targets.ml`. For a non-Markdown backend, implement `Target.BACKEND` directly.

## Building & Testing

```bash
dune build
dune runtest
```

## License

`catala-doc` is licensed under the [Apache License, Version 2.0](LICENSE.txt).

## Disclaimer

The Gemini Neon model has (unfortunately) been used for html generation for the `html` backend. This is not seen as a permanent solution.