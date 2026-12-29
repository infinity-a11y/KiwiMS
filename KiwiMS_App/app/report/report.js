// Embedded in every report (app/logic/report.R), after plotly.js, which is only
// there if the report has a figure
(function () {
  var FONT = getComputedStyle(document.body).fontFamily;
  var plots = Array.prototype.slice.call(document.querySelectorAll('.kplot'));
  plots.forEach(function (el) { el._height = el.style.height; });

  function is3d(el) { return el._fig.data.some(function (t) { return t.type === 'scatter3d' || t.type === 'surface'; }); }

  // `size` is given for print; on the screen a figure takes the width it has
  function draw(el, size) {
    if (el._drawn) return el._drawn;
    if (!el._fig) {
      // A hair space keeps a subscript off the letter before it, as the margin
      // does in the text around the figures
      el._fig = JSON.parse(el.nextElementSibling.textContent.replace(/<sub>\s*/g, '<sub>\u200a'));
      el._fig.layout.font = Object.assign({}, el._fig.layout.font, { family: FONT });
      fit(el._fig, size ? size.width : el.offsetWidth, size ? size.height : el.offsetHeight);
      if (size) Object.assign(el._fig.layout, size);
      else el._fig.layout.autosize = true;
    }
    // One figure that cannot be drawn must not take the others, or the print,
    // with it
    try {
      el._drawn = Plotly.newPlot(el, el._fig.data, el._fig.layout, {
        responsive: !size,
        displaylogo: false,
        modeBarButtonsToRemove: ['zoom2d', 'zoom3d', 'select2d', 'lasso2d', 'hoverClosest3d', 'tableRotation']
      });
      grow(el, size);
      settle(el);
      el.on('plotly_afterplot', function () { settle(el); });
    } catch (e) {
      console.warn(e);
      failed(el);
    }
    return el._drawn;
  }
  function failed(el) {
    el.textContent = 'This figure could not be drawn.';
    el._drawn = Promise.resolve();
  }
  // plotly scrolls a legend higher than the figure, which paper cannot do
  function grow(el, size) {
    for (var i = 0; i < 3; i++) {
      var legend = (el._fullLayout || {}).legend;
      var more = legend ? Math.ceil(legend._height - legend._effHeight) : 0;
      if (!(more > 0) || el._fullLayout.height + more > 1600) return;
      el.style.height = el._fullLayout.height + more + 'px';
      if (size) Plotly.relayout(el, { height: el._fullLayout.height + more });
      else Plotly.relayout(el, { autosize: true });
    }
  }
  function discard(el) {
    if (el._drawn) Plotly.purge(el);
    el.innerHTML = '';
    el._drawn = el._fig = null;
  }

  // Names of any length ------------------------------------------------------
  // plotly gives a legend and tick labels all the room they ask for, down to
  // no plot at all. Names are cut to a share of the figure's width; the hover
  // has them in full.
  function between(lo, x, hi) { return Math.max(lo, Math.min(hi, Math.floor(x))); }
  // Cut in the middle. Names this makes alike lose what they begin with in
  // common first, and get a number should that not tell them apart
  function shorten(names, max) {
    // Markup, e.g. a subscript, does not survive a cut
    function cut(n) {
      return n.length <= max || /<\/?(b|i|br|sub|sup|span)\b/i.test(n) ? n : n.slice(0, Math.ceil(max * 0.6) - 1) + '\u2026' + n.slice(-Math.floor(max * 0.4));
    }
    function count(list) { return new Set(list).size; }
    names = names.map(function (n) { return String(n); });
    var first = names.map(cut);
    if (count(first) === count(names)) return first;
    var out = names.map(function (n, i) {
      var alike = names.filter(function (m, j) { return first[j] === first[i]; });
      if (count(alike) < 2) return first[i];
      var p = 0;
      while (alike.every(function (m) { return p < m.length - 1 && m[p] === alike[0][p]; })) p++;
      return cut('\u2026' + n.slice(p));
    });
    if (count(out) === count(names)) return out;
    var distinct = names.filter(function (n, i) { return names.indexOf(n) === i; });
    return out.map(function (o, i) {
      return out.some(function (q, j) { return q === o && names[j] !== names[i]; }) ? o + ' #' + (distinct.indexOf(names[i]) + 1) : o;
    });
  }

  function fit(fig, width, height) {
    var layout = fig.layout, data = fig.data;
    if (layout.showlegend !== false) {
      var names = [];
      data.forEach(function (t) {
        if (t.name && t.showlegend !== false && names.indexOf(t.name) < 0) names.push(t.name);
      });
      // One above the plot has the whole width
      var share = (layout.legend || {}).orientation === 'h' ? 0.8 : 0.36;
      var short = shorten(names, between(10, (share * width - 45) / 6.2, 40));
      var beside = share < 0.5 ? 45 + 6.2 * Math.max.apply(null, short.map(function (n) { return n.length; }).concat(0)) : 0;
      data.forEach(function (t) {
        var i = names.indexOf(t.name);
        if (i < 0 || short[i] === t.name) return;
        if (typeof t.hovertemplate === 'string') {
          t.hovertemplate = t.hovertemplate.split('%{fullData.name}').join(t.name);
        }
        t.name = short[i];
      });
    }
    Object.keys(layout).forEach(function (key) {
      var side = (/^([xy])axis\d*$/.exec(key) || [])[1];
      if (!side) return;
      var axis = layout[key];
      var max = side === 'x' ? 22 : between(10, 0.25 * width / 6.2, 40);
      if (Array.isArray(axis.ticktext)) {
        axis.ticktext = shorten(axis.ticktext, max);
      } else {
        var values = [];
        data.forEach(function (t) {
          if ((t[side + 'axis'] || side) !== key.replace('axis', '')) return;
          [].concat(t[side] === undefined ? [] : t[side]).forEach(function (v) {
            if (typeof v === 'string' && (axis.type === 'category' || isNaN(v)) && values.indexOf(v) < 0) values.push(v);
          });
        });
        if (values.some(function (v) { return v.length > max; })) {
          axis.tickmode = 'array';
          axis.tickvals = values;
          axis.ticktext = shorten(values, max);
        }
      }
      // Where two axes meet, their first labels would touch
      if (!axis.ticks && axis.side !== 'top') Object.assign(axis, { ticks: 'outside', ticklen: 4, tickcolor: 'rgba(0,0,0,0)' });
      // Clear of the tick labels, whatever the height of the figure
      var title = typeof axis.title === 'string' ? { text: axis.title } : axis.title;
      if (title && title.text && axis.visible !== false) {
        axis.title = Object.assign({ standoff: 12 }, title);
        axis.automargin = true;
      }
    });
    // A 3D view is as large as it is high: from further away where the legend
    // leaves it less than that in width, or its labels, of a fixed size, need
    // more of a small one
    var camera = (layout.scene || {}).camera;
    if (camera && camera.eye) {
      var free = width - (beside || 0);
      var away = Math.max(1, 1.15 * height / free, 490 / Math.min(height, free));
      ['x', 'y', 'z'].forEach(function (k) { camera.eye[k] *= away; });
      // The ticks keep their size and would meet at the corners
      if (away > 1) layout.scene.xaxis.nticks = 4;
    }
    // The mass above the tallest peak, and the same without one, so that
    // spectra side by side line up and the topmost tick label is not cut
    var masses = (layout.annotations || []).some(isMass);
    if (masses || (!camera && (layout.margin || {}).t < 28 && (layout.xaxis || {}).side !== 'top')) {
      layout.margin = Object.assign({}, layout.margin);
      layout.margin.t = Math.max(layout.margin.t || 0, 28);
    }
  }

  // Labels that would lie over each other ------------------------------------
  // The mass of a peak starts at it; a mass difference is centred on its bracket
  function isMass(a) { return / Da$/.test(a.text) && !a.showarrow && a.xanchor === 'left'; }
  function isShift(a) { return / Da$/.test(a.text) && !a.showarrow && a.xanchor !== 'left'; }
  function overlap(a, b) {
    return Math.min(a.right, b.right) - Math.max(a.left, b.left) > 1 &&
      Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 1;
  }
  function moved(r, dx) { return { left: r.left + dx, right: r.right + dx, top: r.top, bottom: r.bottom }; }

  // A marker over the text of a bar: the text goes above it, or, inside the
  // bar, below it where the bar ends too soon
  function clearText(el) {
    var points = Array.prototype.map.call(el.querySelectorAll('.scatterlayer .point'), function (p) { return p.getBoundingClientRect(); });
    el.querySelectorAll('.textpoint text, .bartext').forEach(function (t) {
      t.style.translate = t.style.visibility = '';
      var r = t.getBoundingClientRect();
      if (!r.width) return;
      var hit = points.filter(function (p) { return overlap(r, p); })[0];
      if (!hit) return;
      var up = hit.top - 1 - r.bottom, down = hit.bottom + 1 - r.top;
      if (t.classList.contains('bartext')) {
        var bar = t.parentNode.querySelector('path').getBoundingClientRect();
        if (r.top + up < bar.top) up = down;
        // No room on either side: it is in the hover
        if (r.bottom + up > bar.bottom) {
          t.style.visibility = 'hidden';
          return;
        }
      }
      t.style.translate = '0 ' + up + 'px';
    });
  }

  // The masses of a spectrum go to the right of their peak, or to the left
  // where another label or peak is in the way, the tallest first. One without
  // room on either side is left out (it is in the hover, and there once the
  // spectrum is zoomed in). Other labels are only left out.
  function settle(el) {
    clearText(el);
    var full = el._fullLayout;
    var labels = Array.prototype.map.call(el.querySelectorAll('.annotation'), function (g) {
      return { g: g, a: full.annotations[+g.getAttribute('data-index')] };
    }).filter(function (l) { return l.a && l.a.text; });
    if (labels.length < 2 && !labels.some(function (l) { return isMass(l.a); })) return;
    labels.forEach(function (l) { l.g.style.display = l.g.style.transform = ''; });
    labels.forEach(function (l) { l.r = l.g.getBoundingClientRect(); l.mass = isMass(l.a); });
    labels.sort(function (p, q) {
      if (p.mass && q.mass) return q.a.y - p.a.y;
      if (isShift(p.a) !== isShift(q.a)) return isShift(p.a) ? -1 : 1;
      return /<b>/.test(q.a.text) - /<b>/.test(p.a.text);
    });
    var box = el.getBoundingClientRect(), kept = [], peaks = [];
    if (labels.some(function (l) { return l.mass; })) {
      el.querySelectorAll('.scatterlayer .point').forEach(function (p) {
        var r = p.getBoundingClientRect();
        if (r.width) peaks.push(r);
      });
    }
    var foot = box.top + full._size.t + full._size.h;
    // The brackets of the mass differences: never through their top line
    var brackets = (labels.some(function (l) { return isShift(l.a); }) ? full.shapes : []).filter(function (s) {
      return s.type === 'line' && s.y0 === s.y1;
    }).map(function (s) {
      var x = [s.x0, s.x1].map(function (v) { return box.left + full.xaxis._offset + full.xaxis.d2p(v); });
      var y = box.top + full.yaxis._offset + full.yaxis.d2p(s.y0);
      return { left: Math.min(x[0], x[1]), right: Math.max(x[0], x[1]), top: y - 1, bottom: y + 1 };
    });
    labels.forEach(function (l) {
      var shifts = [0], own = null, others = [];
      if (l.mass) {
        var at = box.left + full.xaxis._offset + full.xaxis.d2p(l.a.x);
        var up = box.top + full.yaxis._offset + full.yaxis.d2p(l.a.y);
        var gap = function (p) { return Math.hypot((p.left + p.right) / 2 - at, (p.top + p.bottom) / 2 - up); };
        peaks.forEach(function (p) {
          if (Math.abs((p.left + p.right) / 2 - at) < 12 && p.bottom > l.r.top && p.top < l.r.bottom + 14 &&
              (!own || gap(p) < gap(own))) own = p;
        });
        others = peaks.filter(function (p) { return p !== own; });
        var from = own ? (own.left + own.right) / 2 : at;
        shifts.push(2 * from - l.r.left - l.r.right);
      }
      function free(dx, lines) {
        var r = moved(l.r, dx);
        // The figure, which on paper is drawn wider than its place
        return r.left > box.left + full._size.l && r.right < box.left + full.width &&
          !kept.some(function (k) { return overlap(r, k); }) &&
          !brackets.some(function (k) { return overlap(r, k); }) &&
          !others.some(function (p) {
            var mid = (p.left + p.right) / 2;
            return overlap(r, p) || (lines && overlap(r, { left: mid - 1, right: mid + 1, top: p.top, bottom: foot }));
          });
      }
      var dx = shifts.filter(function (s) { return free(s, true); })
        .concat(shifts.filter(function (s) { return free(s, false); }))[0];
      if (dx === undefined) {
        l.g.style.display = 'none';
        return;
      }
      if (dx) l.g.style.transform = 'translateX(' + dx + 'px)';
      if (l.mass || isShift(l.a)) {
        // Readable where it has to cross the line of the spectrum or a bracket
        l.g.querySelectorAll('text').forEach(function (t) {
          t.style.paintOrder = 'stroke';
          t.style.stroke = '#fff';
          t.style.strokeWidth = '3px';
        });
      }
      kept.push(moved(l.r, dx));
    });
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
  // because their canvases are limited and do not follow the page. Half a page
  // is too narrow for the labels, so those are drawn wider and scaled down.
  var button = document.getElementById('print');
  // Two of the others fit a page, unless the legend needs more.
  var PAGE = 700, PAGE_HEIGHT = 390, HALF = 340, HALF_DRAWN = 500;
  // Tables wider than the page are scaled down to it, as a browser would cut
  // them off
  var tables = document.querySelectorAll('table');
  function fitTables() {
    document.body.classList.add('paper');
    // Paper has nothing to click: collapsed parts are printed open
    document.querySelectorAll('details:not([open])').forEach(function (d) {
      d.open = true;
      d.dataset.closed = '';
    });
    tables.forEach(function (t) {
      t.style.zoom = '';
      t.style.width = 'min-content';
      var width = t.offsetWidth, page = t.closest('.wide') ? 1030 : PAGE;
      t.style.width = '';
      if (width > page) t.style.zoom = page / width;
    });
  }
  function freeTables() {
    document.body.classList.remove('paper');
    document.querySelectorAll('details[data-closed]').forEach(function (d) {
      d.open = false;
      delete d.dataset.closed;
    });
    tables.forEach(function (t) { t.style.zoom = ''; });
  }
  async function prepare() {
    fitTables();
    // In batches of a tenth of a second: the page stays responsive and shows how
    // far it is, whatever a figure costs
    var pause = 0;
    for (var i = 0; i < plots.length; i++) {
      var el = plots[i];
      if (performance.now() > pause) {
        button.textContent = 'Preparing figure ' + (i + 1) + ' of ' + plots.length + ' ...';
        await new Promise(function (r) { setTimeout(r); });
        pause = performance.now() + 100;
      }
      var half = el.closest('.grid2');
      var size = { width: half ? HALF_DRAWN : PAGE, height: el.offsetHeight };
      if (!half) {
        size.height = Math.max(Math.min(size.height, PAGE_HEIGHT), +el.dataset.legend);
        el.style.height = size.height + 'px';
      }
      discard(el);
      try {
        await draw(el, size);
        if (half) el.style.zoom = HALF / HALF_DRAWN;
        if (el._fullLayout && is3d(el)) {
          var url = await Plotly.toImage(el, { format: 'png', width: size.width, height: el._fullLayout.height, scale: 2 });
          discard(el);
          el.innerHTML = '<img alt="" src="' + url + '">';
        }
      } catch (e) {
        console.warn(e);
        discard(el);
        failed(el);
      }
    }
  }
  function restore() {
    printing = false;
    button.disabled = false;
    button.textContent = 'Print / Save as PDF';
    freeTables();
    plots.forEach(function (el) {
      discard(el);
      el.style.zoom = '';
      el.style.height = el._height;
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
  // Printed from the browser's menu: the browser waits for this function and
  // for nothing after it. plotly draws a 2D figure before it returns, so those
  // not seen yet are drawn as long as that takes a few seconds. What is left,
  // and 3D figures, which take longer than the browser waits, say how to get
  // them instead of being blank.
  var BUDGET = 3000;
  function is3dText(el) { return /"type":"(scatter3d|surface)"/.test(el.nextElementSibling.textContent); }
  window.addEventListener('beforeprint', function () {
    if (printing) return;
    fitTables();
    // Drawn at the width of the screen, which is scaled down to the page
    var widths = plots.map(function (el) { return el.offsetWidth; });
    var until = performance.now() + BUDGET;
    plots.forEach(function (el) {
      if (el._drawn) return;
      if (performance.now() < until && !is3dText(el)) return draw(el);
      el.classList.add('undrawn');
      el.textContent = 'Figure not drawn. "Print / Save as PDF" at the top of the report prints all figures.';
    });
    plots.forEach(function (el, i) {
      var page = el.closest('.grid2') ? HALF : PAGE;
      if (el._drawn && widths[i] > page) el.style.zoom = page / widths[i];
    });
  });
  window.addEventListener('afterprint', function () {
    if (printing) return;
    freeTables();
    plots.forEach(function (el) { el.style.zoom = ''; });
    document.querySelectorAll('.undrawn').forEach(function (el) {
      el.classList.remove('undrawn');
      el.textContent = '';
      near.unobserve(el);
      near.observe(el);
    });
  });
})();
