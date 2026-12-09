  $ catala-doc --target gitlab-wiki --src clean_src --out clean_out --color=never | sed -E 's|([^ ]*/)?test/diagnostics.t/||'
  ┌─[RESULT]─
  │ Generated 3 doc(s) and 0 asset(s) in clean_out (target: gitlab-wiki)
  └─
  $ head -n 3 clean_out/index.md
  | Link | Escaped |
  | --- | --- |
  | [Page A](/a/page) | [Page B](/b/page) |

  $ printf 'keep me\n' > clean_out/handwritten.txt
  $ rm clean_src/b/page.md
  $ catala-doc --target gitlab-wiki --src clean_src --out clean_out --clean --strict --color=never | sed -E 's|([^ ]*/)?test/diagnostics.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) (cleaned 1 stale file(s)) in clean_out (target: gitlab-wiki)
  └─
  $ test ! -e clean_out/b/page.md && cat clean_out/handwritten.txt
  keep me

  $ catala-doc --src broken_src --out broken_out --strict --color=never > broken.log 2>&1; rc=$?; sed -E 's|([^ ]*/)?test/diagnostics.t/||' broken.log; (exit $rc)
  ┌─[ERROR]─
  │
  │  2 broken link(s) detected:
  │    - bad.md:1: unresolved target 'missing_page'
  │    - bad.md:1: unresolved target '/missing.png'
  │  
  │  Documentation generation aborted (--strict).
  │
  └─
  [123]
  $ test ! -e broken_out/bad.html
