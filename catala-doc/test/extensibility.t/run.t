  $ catala-doc --strict --color=never | sed -E 's|([^ ]*/)?test/extensibility.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) in site_out (target: html)
  └─
  $ grep 'Origin:' site_out/rules.html
  <p><strong>Origin:</strong> <code>rules.catala_en</code></p>
  $ grep -E '"target":|"module_name":|"alias":|"target_slug":' site_out/catala-doc-metadata.json
    "target": "html",
        "module_name": "Rules",
          { "module_name": "Types", "alias": "T", "target_slug": "types" }
        "module_name": "Types",

  $ printf 'target = "html"\nsrc_dir = "src"\nout_dir = "hook_out"\n\n[hooks]\npost = ["python3 ../../examples/check_drafts_hook.py"]\n' > hook.toml
  $ catala-doc --config hook.toml --strict --color=never | sed -E 's|([^ ]*/)?test/extensibility.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) in hook_out (target: html)
  └─

  $ mkdir -p draft_src
  $ printf -- '---\nstatus: draft\n---\n\n# WIP\n' > draft_src/wip.md
  $ printf 'target = "html"\nsrc_dir = "draft_src"\nout_dir = "draft_out"\n\n[hooks]\npost = ["python3 ../../examples/check_drafts_hook.py"]\n' > draft_hook.toml
  $ catala-doc --config draft_hook.toml --strict --color=never > draft.log 2>&1
  [123]
  $ grep -oE 'Draft pages found:|  - wip\.md|Post-hook failed \(exit 1\)' draft.log
  Draft pages found:
    - wip.md
  Post-hook failed (exit 1)
