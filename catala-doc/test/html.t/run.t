  $ catala-doc --target html --css custom.css --src src --out site --include-tests --strict --color=never | sed -E 's|([^ ]*/)?test/html.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) in site (target: html)
  └─
  $ ls site | sort
  guides
  index.html
  rules.html
  search-index.js
  $ cat site/search-index.js
  window.CATALA_DOC_SEARCH_INDEX = [{"title":"page","path":"guides/intro/page.html","headings":["Nested Guide"],"excerpt":"See rules."},{"title":"Rules","path":"rules.html","headings":[],"excerpt":"- **Housing benefit (APL)**"}];

  $ catala-doc --target html --css custom.css --src src --out site --include-tests --clean --strict --color=never | sed -E 's|([^ ]*/)?test/html.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) in site (target: html)
  └─
