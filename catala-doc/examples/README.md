# `catala-doc` Examples

## Static Site Generator Configs

Copy the relevant config file to your project root and adjust `docs_dir` / `src` to match your `catala-doc` `out_dir` (default: `_build/doc`):

- **MkDocs** (`mkdocs.yml`): enables the Python-Markdown extensions used by `--target mkdocs` (`admonition`, `pymdownx.details`, `pymdownx.superfences`, `tables`, `toc`).
  ```bash
  catala-doc --target mkdocs --out _build/doc
  mkdocs serve
  ```
- **Zensical** (`zensical.toml`): equivalent configuration for `--target zensical`.
  ```bash
  catala-doc --target zensical --out _build/doc
  zensical serve
  ```
- **mdBook** (`book.toml`): minimal config pointing mdBook at the generated `SUMMARY.md` and Markdown pages from `--target mdbook`.
  ```bash
  catala-doc --target mdbook --out _build/doc
  mdbook serve
  ```

## Post-Build Hooks

Post-build hooks are shell commands configured under `[hooks].post` in `docgen.toml`. A non-zero exit code aborts the build. Each hook receives:

- `CATALA_DOC_SRC_DIR` — source directory
- `CATALA_DOC_OUT_DIR` — output directory
- `CATALA_DOC_TARGET` — selected target name
- `CATALA_DOC_METADATA` — path to `catala-doc-metadata.json` (auto-exported whenever `[hooks].post` is non-empty)

### Inline Shell Hook

For simple tasks (such as creating a marker file or chaining a downstream site builder), no script is needed:

```toml
[hooks]
post = ["touch \"$CATALA_DOC_OUT_DIR/.nojekyll\""]
```

### Fail on Draft Pages (`check_drafts_hook.py`)

Reads `catala-doc-metadata.json` and aborts the build if any page has a `draft` status (works across languages and custom `[status]` aliases):

```toml
[hooks]
post = ["python3 examples/check_drafts_hook.py"]
```
