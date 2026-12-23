// Embedded in every report (app/logic/report.R), after plotly.js
(function () {
  var FONT = getComputedStyle(document.body).fontFamily;
  var plots = Array.prototype.slice.call(document.querySelectorAll('.kplot'));

  function is3d(el) { return el._fig.data.some(function (t) { return t.type === 'scatter3d' || t.type === 'surface'; }); }

  function draw(el) {
    if (el._drawn) return el._drawn;
    if (!el._fig) {
      el._fig = JSON.parse(el.nextElementSibling.textContent);
      el._fig.layout.font = Object.assign({}, el._fig.layout.font, { family: FONT });
      el._fig.layout.autosize = true;
    }
    el._drawn = Plotly.newPlot(el, el._fig.data, el._fig.layout, {
      responsive: true,
      displaylogo: false,
      modeBarButtonsToRemove: ['select2d', 'lasso2d', 'hoverClosest3d', 'tableRotation']
    });
    return el._drawn;
  }

  // Figures are drawn when they come near the window. 3D figures are given up
  // again when they leave it, as a browser holds 16 WebGL canvases at most.
  var printing = false;
  var near = new IntersectionObserver(function (entries) {
    if (printing) return;
    entries.forEach(function (e) {
      if (e.isIntersecting) draw(e.target);
      else if (e.target._drawn && is3d(e.target)) {
        var fig = e.target._fig;
        if (e.target._fullLayout && e.target._fullLayout.scene && e.target.layout.scene) {
          fig.layout.scene.camera = e.target._fullLayout.scene._scene.getCamera();
        }
        Plotly.purge(e.target);
        e.target._drawn = null;
      }
    });
  }, { rootMargin: '600px 0px' });
  plots.forEach(function (el) { near.observe(el); });

  // Current section in the contents
  var links = {};
  document.querySelectorAll('nav a').forEach(function (a) { links[a.hash.slice(1)] = a; });
  var here = new IntersectionObserver(function (entries) {
    entries.forEach(function (e) {
      if (!e.isIntersecting) return;
      Object.keys(links).forEach(function (id) { links[id].classList.toggle('here', id === e.target.id); });
    });
  }, { rootMargin: '-10% 0px -80% 0px' });
  document.querySelectorAll('section').forEach(function (s) { here.observe(s); });
  // The cover is above the first section, which the band of the observer
  // above does not reach: mark the first entry until one is scrolled to
  var firstSection = document.querySelector('section');
  if (firstSection && links[firstSection.id]) links[firstSection.id].classList.add('here');

  // Tables sort by a click on a column header
  document.querySelectorAll('.sortable thead').forEach(function (head) {
    head.addEventListener('click', function (ev) {
      var th = ev.target.closest('th');
      if (!th) return;
      var up = th.getAttribute('aria-sort') !== 'ascending';
      var body = head.parentNode.tBodies[0];
      var numeric = th.classList.contains('n');
      var rows = Array.prototype.map.call(body.rows, function (r) {
        var v = r.cells[th.cellIndex].textContent;
        return { row: r, v: numeric ? parseFloat(v) : v };
      });
      rows.sort(function (a, b) {
        // Missing values stay at the end either way
        if (numeric) return (isNaN(a.v) - isNaN(b.v)) || (isNaN(a.v) ? 0 : up ? a.v - b.v : b.v - a.v);
        return (up ? 1 : -1) * a.v.localeCompare(b.v, undefined, { numeric: true });
      });
      head.querySelectorAll('th').forEach(function (h) { h.removeAttribute('aria-sort'); });
      th.setAttribute('aria-sort', up ? 'ascending' : 'descending');
      rows.forEach(function (r) { body.appendChild(r.row); });
    });
  });

  // Printing: every figure drawn at the width of the page, 3D ones as images
  // because their canvases are limited and do not follow the page
  var button = document.getElementById('print');
  var PAGE = 700, HALF = 340;
  function printWidth(el) { return el.closest('.grid2') ? HALF : PAGE; }
  async function prepare() {
    for (var i = 0; i < plots.length; i++) {
      var el = plots[i];
      if (i % 10 === 0) {
        button.textContent = 'Preparing figure ' + (i + 1) + ' of ' + plots.length + ' ...';
        await new Promise(function (r) { setTimeout(r); });
      }
      await draw(el);
      var size = { width: printWidth(el), height: el.offsetHeight };
      if (is3d(el)) {
        var url = await Plotly.toImage(el, { format: 'png', width: size.width, height: size.height, scale: 2 });
        Plotly.purge(el);
        el.innerHTML = '<img alt="" src="' + url + '">';
      } else {
        await Plotly.relayout(el, size);
      }
    }
  }
  function restore() {
    printing = false;
    button.disabled = false;
    button.textContent = 'Print / Save as PDF';
    plots.forEach(function (el) {
      if (el.querySelector('img')) {
        el.innerHTML = '';
        el._drawn = null;
      } else if (el._drawn) {
        Plotly.relayout(el, { width: null, height: null, autosize: true });
      }
      near.unobserve(el);
      near.observe(el);
    });
  }
  async function print() {
    if (printing) return;
    printing = true;
    button.disabled = true;
    try {
      await prepare();
      window.print();
    } finally {
      restore();
    }
  }
  // Nothing in the report calls these: they let a headless browser lay the
  // figures out for a page and put them back without a print dialog
  window.kiwiReport = { prepare: function () { printing = true; return prepare(); }, restore: restore };
  button.addEventListener('click', print);
  document.addEventListener('keydown', function (e) {
    if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === 'p') { e.preventDefault(); print(); }
  });
  // Printed from the browser's menu: there is no time to wait here, but
  // plotly draws a 2D figure before it returns
  window.addEventListener('beforeprint', function () {
    if (!printing) plots.forEach(draw);
  });
})();
