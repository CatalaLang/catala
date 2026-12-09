(function () {
  var sidebar = document.getElementById('catala-doc-sidebar');
  var toggle = document.getElementById('catala-doc-nav-toggle');
  if (toggle && sidebar) {
    toggle.addEventListener('click', function () {
      sidebar.classList.toggle('open');
    });
  }
  var input = document.getElementById('catala-doc-search');
  var list = document.getElementById('catala-doc-search-results');
  var treeEl = document.getElementById('catala-doc-nav-tree');
  if (!window.CATALA_DOC_SEARCH_INDEX) return;
  var root = (sidebar && sidebar.getAttribute('data-root')) || '';
  var cur = (sidebar && sidebar.getAttribute('data-current')) || '';
  var noResults = {{no_results}};
  function norm(s) {
    return (s || '').normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase();
  }
  function esc(s) {
    return s.replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }
  if (treeEl) {
    var rootNode = { dirs: {}, files: [] };
    window.CATALA_DOC_SEARCH_INDEX.forEach(function (p) {
      var parts = p.path.split('/').filter(Boolean);
      var node = rootNode;
      for (var i = 0; i < parts.length - 1; i++) {
        var d = parts[i];
        if (!node.dirs[d]) node.dirs[d] = { dirs: {}, files: [] };
        node = node.dirs[d];
      }
      node.files.push(p);
    });
    function hasCur(node, prefix) {
      if (prefix && cur === prefix + '/index.html') return true;
      if (node.files.some(function (f) { return f.path === cur; })) return true;
      return Object.keys(node.dirs).some(function (d) {
        var childPrefix = prefix ? prefix + '/' + d : d;
        return hasCur(node.dirs[d], childPrefix);
      });
    }
    function renderNode(node, prefix) {
      var html = '<ul>';
      Object.keys(node.dirs).sort().forEach(function (d) {
        var child = node.dirs[d];
        var childPrefix = prefix ? prefix + '/' + d : d;
        var open = hasCur(child, childPrefix) ? ' open' : '';
        html += '<li><details' + open + '><summary>' + esc(d) + '</summary>' + renderNode(child, childPrefix) + '</details></li>';
      });
      node.files.forEach(function (f) {
        var cls = f.path === cur ? ' class="nav-active"' : '';
        html += '<li><a href="' + esc(root + f.path) + '"' + cls + '>' + esc(f.title) + '</a></li>';
      });
      return html + '</ul>';
    }
    treeEl.innerHTML = renderNode(rootNode, '');
  }
  if (input && list) {
    input.addEventListener('input', function () {
      var q = norm(input.value.trim());
      if (!q) {
        list.innerHTML = '';
        list.classList.remove('open');
        return;
      }
      var hits = window.CATALA_DOC_SEARCH_INDEX.filter(function (p) {
        return norm(p.title + ' ' + p.path + ' ' + (p.headings || []).join(' ') + ' ' + p.excerpt).indexOf(q) !== -1;
      }).slice(0, 15);
      list.innerHTML = hits.length
        ? hits.map(function (p) {
            return '<li><a href="' + esc(root + p.path) + '"><strong>' + esc(p.title) + '</strong></a><small>' + esc(p.path) + '</small>' + (p.excerpt ? '<small>' + esc(p.excerpt) + '</small>' : '') + '</li>';
          }).join('')
        : '<li><small>' + esc(noResults) + '</small></li>';
      list.classList.add('open');
    });
  }
})();
