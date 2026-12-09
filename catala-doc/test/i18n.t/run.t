  $ catala-doc --target gitlab-wiki --src src --out out --strict --color=never | sed -E 's|([^ ]*/)?test/i18n.t/||'
  ┌─[RESULT]─
  │ Generated 2 doc(s) and 0 asset(s) in out (target: gitlab-wiki)
  └─
  $ grep -E 'img\.shields|:bulb:|Fichier source' out/catégorisation.md
  ![Statut](https://img.shields.io/badge/Statut-À_tester-blue)
  > :bulb: **Astuce**
  > :page_with_curl: **Fichier source :** `catégorisation.catala_fr`
  $ grep -E 'img\.shields|:bulb:|Plik źródłowy' out/obliczenia.md
  ![Status](https://img.shields.io/badge/Status-Do_przetestowania-blue)
  > :bulb: **Wskazówka**
  > :page_with_curl: **Plik źródłowy:** `obliczenia.catala_pl`

  $ catala-doc --config custom.toml --strict --color=never | sed -E 's|([^ ]*/)?test/i18n.t/||'
  ┌─[RESULT]─
  │ Generated 1 doc(s) and 0 asset(s) in custom_out (target: html)
  └─
  $ grep -E 'class="badge badge-in-progress"|Statutory text|Origin:' custom_out/custom.html | sed -E 's|<svg[^>]*>.*</svg>|<svg/>|'
  <div class="badge badge-in-progress"><span class="badge-key">State</span><span class="badge-val">Under review</span></div>
  <p class="admonition-title"><span class="admonition-icon"><svg/></span> Statutory text</p>
  <p><strong>Origin:</strong> <code>custom.md</code></p>
