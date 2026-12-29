// WebGL plots (loaded for the whole page)
// The lines of 2D spectra are scattergl traces, the 3D views scatter3d or
// surface. plotly.js leaves four things to do around them:
//   - its 2D canvas lies above the SVG markers; it belongs behind them
//   - a purged plot keeps its WebGL contexts until the garbage collector runs,
//     and beyond 16 per page the browser drops the oldest, perhaps one in use
//   - without WebGL, or once a context is lost, 2D lines are drawn as SVG
//   - "Fit Mass Range" of the spectra (kiwiFitSpectrum())
(function () {
  var supported = (function () {
    var gl = null;
    try { gl = document.createElement('canvas').getContext('webgl'); } catch (e) { /* none */ }
    if (gl) free([gl]);
    return !!gl;
  })();

  function free(contexts) {
    contexts.forEach(function (gl) {
      var ext = gl.getExtension('WEBGL_lose_context');
      if (ext) ext.loseContext();
    });
  }

  // The contexts of a plot. A 2D canvas may have none yet, and asking it for
  // one would create it; plotly keeps it in the canvas' data.
  function contextsOf(gd) {
    return Array.prototype.map.call(gd.querySelectorAll('.gl-container canvas'), function (c) {
      if (c.classList.contains('gl-canvas')) {
        var regl = c.__data__ && c.__data__.regl;
        return regl ? regl._gl : null;
      }
      return c.getContext('webgl');
    }).filter(Boolean);
  }

  function toSvg(data) {
    (data || []).forEach(function (t) { if (t.type === 'scattergl') t.type = 'scatter'; });
  }

  // plotly.js arrives with the first plot output
  function install() {
    if (!window.Plotly || Plotly._kiwi) return;
    Plotly._kiwi = true;
    var purge = Plotly.purge, newPlot = Plotly.newPlot;
    Plotly.purge = function (gd) {
      var el = typeof gd === 'string' ? document.getElementById(gd) : gd;
      var contexts = el ? contextsOf(el) : [];
      var out = purge.apply(this, arguments);
      free(contexts);
      return out;
    };
    if (!supported) {
      Plotly.newPlot = function (gd, fig) {
        toSvg(Array.isArray(fig) ? fig : fig && fig.data);
        return newPlot.apply(this, arguments);
      };
    }
  }
  $(document).on('shiny:value', install);

  // Outputs replaced by a renderUI are taken off the page without a purge
  $(document).on('shiny:unbound', function (e) {
    var el = e.target;
    if (!el.classList || !el.classList.contains('js-plotly-plot')) return;
    setTimeout(function () {
      if (!document.contains(el) && window.Plotly) Plotly.purge(el);
    });
  });

  // Behind the markers on screen, and in the image layer plotly copies the
  // canvas to for an export. A 3D canvas stays on top, as it takes the mouse.
  $(document).on('plotly_afterplot', function (e) {
    var full = e.target._fullLayout;
    if (!full || !full._has || !full._has('regl') || full._has('gl3d')) return;
    var paper = full._paper.node(), canvas = full._glcontainer.node();
    if (canvas.nextSibling !== paper) paper.parentNode.insertBefore(canvas, paper);
    var images = full._glimages.node(), lines = full._cartesianlayer.node();
    if (images.nextSibling !== lines) lines.parentNode.insertBefore(images, lines);
  });

  $(document).on('plotly_webglcontextlost', function (e, lost) {
    var gd = e.target;
    // Not one freed above, whose event comes after the next plot is drawn
    if (!lost || !lost.event || !gd.data || !gd.contains(lost.event.target)) return;
    var idx = [];
    gd.data.forEach(function (t, i) { if (t.type === 'scattergl') idx.push(i); });
    if (idx.length) Plotly.restyle(gd, { type: 'scatter' }, idx);
  });

  // Switches a spectrum on screen between the range with signal and the whole
  // one, see spectrum_x_meta() in deconvolution_functions.R
  window.kiwiFitSpectrum = function (id, fit) {
    var gd = document.getElementById(id);
    var meta = gd && gd.layout && gd.layout.meta;
    if (!meta || !meta.x_views || meta.fit === fit) return;
    meta.fit = fit;
    Plotly.relayout(gd, meta.x_views[fit ? 'fit' : 'full']).then(function () {
      // A double-click resets to the range chosen last
      var axis = gd._fullLayout.xaxis;
      if (axis && !gd._fullLayout._has('gl3d')) axis._rangeInitial = axis.range.slice();
    });
  };

  // Shows or hides the peak symbols: `vis`, the visibility of the traces `idx`.
  // The key of the UniScore colours (uniscore_scale() in
  // deconvolution_functions.R) goes along, as it explains the symbols only.
  window.kiwiShowPeakSymbols = function (gd, vis, idx) {
    var update = {}, layout = gd.layout || {};
    var margin = (layout.meta || {}).key_margin;
    if (margin) {
      var shown = gd.data.some(function (t, i) {
        var at = idx.indexOf(i), v = at < 0 ? t.visible : vis[at];
        return !!(t.marker && t.marker.coloraxis) && v !== false && v !== 'legendonly';
      });
      ['shapes', 'annotations'].forEach(function (part) {
        (layout[part] || []).forEach(function (el, i) {
          if (el.name === 'kiwims-uniscore') update[part + '[' + i + '].visible'] = shown;
        });
      });
      update['margin.b'] = shown ? margin.shown : margin.hidden;
    }
    return Plotly.update(gd, { visible: vis }, update, idx);
  };
})();
