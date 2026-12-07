  $ catala-doc --target gitlab-wiki --src src --out out_gl --strict --color=never | sed -E 's|([^ ]*/)?test/targets.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 1 asset(s) in out_gl (target: gitlab-wiki)
  └─
  $ grep -E 'img\.shields|Types reference|T\.Person|:bulb:' out_gl/rules.md
  ![Status](https://img.shields.io/badge/Status-Validated-brightgreen)
  See [Types reference](/types) and [![Logo](/logo.png "Site")](/types).
  > :bulb: **Tip**
    data applicant content T.Person

  $ catala-doc --target mkdocs --src src --out out_mk --strict --color=never | sed -E 's|([^ ]*/)?test/targets.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 1 asset(s) in out_mk (target: mkdocs)
  └─
  $ grep -E 'Types reference|!!! tip|T\.Person' out_mk/rules.md
  See [Types reference](types.md) and [![Logo](logo.png "Site")](types.md).
  !!! tip "Tip"
        data applicant content T.Person

  $ catala-doc --target mdbook --src src --out out_book --strict --color=never | sed -E 's|([^ ]*/)?test/targets.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 1 asset(s) in out_book (target: mdbook)
  └─
  $ cat out_book/SUMMARY.md
  # Summary
  
  - [Rules](rules.md)
  - [Types](types.md)

  $ catala-doc --target pure-markdown --src src --out out_pure --strict --color=never | sed -E 's|([^ ]*/)?test/targets.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 1 asset(s) in out_pure (target: pure-markdown)
  └─
  $ grep -cE '<details|<abbr' out_pure/rules.md
  0
  [1]
