// Well plate heatmaps (Batch Control): the plate's geometry, fitted to the
// plot after every drawing and resize.
//
// plotly keeps the tiles square on its own (scaleanchor with constrain:
// "domain"), but the constrained domain sticks: drawn first while the tab is
// hidden, or at another size, the plate stayed that size in a larger card.
// So here the plate is laid out from the plot's real size each time:
// - the largest square tiles that fit beside the legend on the right and
//   above the colorbar and the row of well states (legend2),
// - plate and legend centred as one in the plot, the plate at the top,
// - the colorbar and the row of well states right under the plate, side by
//   side where the card is wide enough,
// - the tile labels sized to the tiles.
// `spec` comes from batch_plate_heatmap(): cols, rows and the margins l, t, b.
(function () {
  var MAX_PASSES = 4;
  // Between the plate and the colorbar, and between it and the well states
  var BAR_GAP = 8;
  var KEY_GAP = 8;
  // The colorbar's shortest and longest bar
  var BAR_MIN = 75;
  var BAR_MAX = 220;

  function rightWidth(gd) {
    var bg = gd.querySelector('.infolayer g.legend rect.bg');
    return bg ? parseFloat(bg.getAttribute('width')) || 0 : 0;
  }

  // The row of well states, which wraps on a narrow plate
  function keyRow(gd) {
    var bg = gd.querySelector('.infolayer g.legend2 rect.bg');
    return {
      width: bg ? parseFloat(bg.getAttribute('width')) || 0 : 0,
      height: bg ? parseFloat(bg.getAttribute('height')) || 0 : 0
    };
  }

  // Where the colorbar goes under a plot of the width `availW`, null without
  // one: beside the well states, or over them where both do not fit
  function placeBar(gd, key, availW) {
    var cb = gd.querySelector('.infolayer g.colorbar');
    var trace = gd._fullData.find(function (t) {
      return t.showscale && t.colorbar;
    });
    if (!cb || !trace) return null;
    var box = cb.getBoundingClientRect();
    // Its name is an annotation left of it
    var name = gd.querySelector('.infolayer g.annotation');
    var title = name ? name.getBoundingClientRect().width + 8 : 0;
    var other = key.width > 0 ? key.width + KEY_GAP : 0;
    var beside = title + BAR_MIN + other <= availW;
    var len = Math.min(BAR_MAX, availW - title - (beside ? other : 0));
    var left = (availW - title - len - (beside ? other : 0)) / 2;
    return {
      index: trace.index,
      now: trace.colorbar,
      name: (gd._fullLayout.annotations || [])[0],
      len: len / availW,
      x: (left + title) / availW,
      nameX: (left + title - 8) / availW,
      keyX: (beside ? left + title + len + KEY_GAP : (availW - key.width) / 2) / availW,
      keyTop: beside ? 0 : BAR_GAP + box.height,
      bottom: beside
        ? Math.max(BAR_GAP + box.height + 4, key.height + 4)
        : BAR_GAP + box.height + (key.height > 0 ? key.height + 4 : 4)
    };
  }

  function near(a, b, tol) {
    return Math.abs((a || 0) - (b || 0)) <= tol;
  }

  function fit(gd, spec) {
    var fl = gd._fullLayout;
    if (!fl || !gd.offsetWidth || !gd.offsetHeight || gd._kiwiFitBusy) return;

    var W = fl.width;
    var H = fl.height;
    var key = W + 'x' + H;
    if (gd._kiwiFitKey !== key) {
      gd._kiwiFitKey = key;
      gd._kiwiFitPasses = 0;
    }
    if (gd._kiwiFitPasses >= MAX_PASSES) return;

    var right = rightWidth(gd);
    // The legend sits a little off the plot (x = 1.02)
    var gap = right > 0 ? 14 : 4;
    var availW = W - spec.l - right - gap;
    var row = keyRow(gd);
    var bar = placeBar(gd, row, availW);
    // plotly sets the row of well states 12 px below the plot
    var marginB = bar ? bar.bottom
      : row.height > 0 ? Math.max(spec.b, row.height + 12) : spec.b;
    var availH = H - spec.t - marginB;
    if (availW <= 0 || availH <= 0) return;

    var tile = Math.min(availW / spec.cols, availH / spec.rows);
    var plateW = tile * spec.cols;
    var plateH = tile * spec.rows;
    // The plot area ends at the plate: its legend row keeps to it.
    // With all of the legend in that row it stays as wide as the card, which
    // is the width plotly gives the row.
    var spare = (availW - plateW) / 2;
    var marginL = spec.l + (right > 0 ? spare : 0);
    var marginR = right > 0 ? W - marginL - plateW : gap;
    var xd0 = right > 0 ? 0 : spare / availW;
    marginB = H - spec.t - plateH;

    var layout = {};
    if (!near(fl.margin.l, marginL, 0.5)) layout['margin.l'] = marginL;
    if (!near(fl.margin.r, marginR, 0.5)) layout['margin.r'] = marginR;
    if (!near(fl.margin.b, marginB, 0.5)) layout['margin.b'] = marginB;
    if (!near(fl.xaxis.domain[0], xd0, 0.002) || !near(fl.xaxis.domain[1], 1 - xd0, 0.002)) {
      layout['xaxis.domain'] = [xd0, 1 - xd0];
    }
    if (!near(fl.yaxis.domain[0], 0, 0.002) || !near(fl.yaxis.domain[1], 1, 0.002)) {
      layout['yaxis.domain'] = [0, 1];
    }
    // The domains are set here now: plotly's own constraint would shift them
    if (gd.layout.yaxis && gd.layout.yaxis.scaleanchor) {
      layout['yaxis.scaleanchor'] = null;
      layout['xaxis.constrain'] = null;
      layout['yaxis.constrain'] = null;
    }

    var barAt = null;
    if (bar) {
      var barY = -BAR_GAP / plateH;
      if (!near(bar.now.x, bar.x, 0.002) || !near(bar.now.y, barY, 0.002) ||
          !near(bar.now.len, bar.len, 0.002) || bar.now.xanchor !== 'left') {
        barAt = {
          'colorbar.x': bar.x,
          'colorbar.xanchor': 'left',
          'colorbar.y': barY,
          'colorbar.len': bar.len
        };
      }
      // Level with the bar (12 px), being a little higher
      var nameY = -(BAR_GAP - 4) / plateH;
      if (bar.name && (!near(bar.name.x, bar.nameX, 0.002) || !near(bar.name.y, nameY, 0.002))) {
        layout['annotations[0].x'] = bar.nameX;
        layout['annotations[0].y'] = nameY;
      }
      if (row.height > 0 && fl.legend2) {
        var keyY = -bar.keyTop / plateH;
        if (!near(fl.legend2.x, bar.keyX, 0.002) || !near(fl.legend2.y, keyY, 0.002)) {
          layout['legend2.x'] = bar.keyX;
          layout['legend2.xanchor'] = 'left';
          layout['legend2.y'] = keyY;
        }
      }
    }

    // Tile labels sized to the tiles
    var textIdx = [];
    var labelSize = Math.max(7, Math.min(12, Math.round(tile * 0.45)));
    gd._fullData.forEach(function (t) {
      if (t.texttemplate && t.textfont && t.textfont.size !== labelSize) {
        textIdx.push(t.index);
      }
    });

    if (!Object.keys(layout).length && !textIdx.length && !barAt) return;

    gd._kiwiFitPasses += 1;
    gd._kiwiFitBusy = true;
    var done = function () {
      gd._kiwiFitBusy = false;
    };
    var steps = Promise.resolve();
    if (textIdx.length) {
      steps = steps.then(function () {
        return Plotly.restyle(gd, { 'textfont.size': labelSize }, textIdx);
      });
    }
    if (barAt) {
      steps = steps.then(function () {
        return Plotly.restyle(gd, barAt, [bar.index]);
      });
    }
    if (Object.keys(layout).length) {
      steps = steps.then(function () {
        return Plotly.relayout(gd, layout);
      });
    }
    steps.then(done, done).then(function () {
      // The new layout may move the legend's width (a scrollbar): check again
      fit(gd, spec);
    });
  }

  window.kiwiMS_fitPlate = function (el, spec) {
    if (!el || typeof el.on !== 'function') return;
    if (el._kiwiFitHandler && el.removeListener) {
      el.removeListener('plotly_afterplot', el._kiwiFitHandler);
    }
    el._kiwiFitKey = null;
    el._kiwiFitHandler = function () {
      fit(el, spec);
    };
    el.on('plotly_afterplot', el._kiwiFitHandler);
    fit(el, spec);
  };
})();
