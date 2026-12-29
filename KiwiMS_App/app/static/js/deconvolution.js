// Deconvolution spinner guard
// Keeps the deconv-pre-init class (which hides the shinycssloaders spinner)
// until the user first interacts with the deconvolution main panel or sidebar.
// This prevents a spinner flash on initial page load.
document.addEventListener('DOMContentLoaded', function () {
  var cid = 'app-deconvolution_main-deconvolution_ui_container';

  function activate() {
    var el = document.getElementById(cid);
    if (el) el.classList.remove('deconv-pre-init');
    document.body.removeEventListener('change', h, true);
    document.body.removeEventListener('click', h, true);
  }

  function h(e) {
    var c = document.getElementById(cid);
    var s = document.querySelector('.deconvolution-sidebar');
    if ((c && c.contains(e.target)) || (s && s.contains(e.target))) activate();
  }

  document.body.addEventListener('change', h, true);
  document.body.addEventListener('click', h, true);
});

// shinyWidgets fails on progress for a bar that is not on the page (before a
// run's interface is drawn, or after it is gone): such a message is dropped
$(document).on('shiny:message', function (e) {
  var custom = e.message.custom || {};
  var key = 'update-progressBar-shinyWidgets';
  if (custom[key] && !document.getElementById(custom[key].id)) delete custom[key];
});

// Plot busy state (see spectrum_busy() in deconvolution_main.R and the
// overview spectrum in conversion_binding.R; loaded for the whole page)
// The server is done with a figure well before it is on screen: "Show All"
// sends every spectrum of the run, and plotly takes seconds to draw that
// scene. So the server only raises the spinner, as its render starts, and it
// is lifted here once plotly has drawn the new figure (or the render failed).
//   {output, host, block}  spinner over #host until #output is drawn; with
//                          block, the page-wide wait-cursor overlay as well
//                          (host may be left out for the overlay alone)
//   {output, off}          lift that output's state now (render aborted)
//   {}                     lift everything (reset)
// Lifting after a draw sets the input <output>_drawn for the server.
// One state per output: plots of different modules are drawn independently,
// and one of them going busy must not orphan another that is still drawing.
(function () {
  var pending = {};
  var raised = false;

  function blocker() {
    var el = document.getElementById('blocking-overlay');
    var on = Object.keys(pending).some(function (k) { return pending[k].block; });
    // The overlay is one page-wide element that the server also raises
    // directly (a samples upload holds it across several observers, KIWI-130),
    // so a plot that never raised it must not take it down either.
    if (!el || (!on && !raised)) return;
    el.style.display = on ? 'block' : 'none';
    raised = on;
  }

  function lift(p, notify) {
    if (!p || pending[p.output] !== p) return;
    delete pending[p.output];
    clearTimeout(p.timer);
    var host = p.host && document.getElementById(p.host);
    if (host) host.classList.remove('is-busy');
    blocker();
    if (notify) {
      Shiny.setInputValue(p.output + '_drawn', Date.now(), { priority: 'event' });
    }
  }

  function raise(msg) {
    if (!msg.output) {
      return Object.keys(pending).forEach(function (k) { lift(pending[k], false); });
    }
    var prev = pending[msg.output];
    if (msg.off) return lift(prev, false);
    // A render that follows one still being drawn keeps its blocking
    var block = !!msg.block || !!(prev && prev.block);
    if (prev) clearTimeout(prev.timer);
    var p = { output: msg.output, host: msg.host, block: block, seen: false };
    // Never leave the page blocked should no draw ever come
    p.timer = setTimeout(function () { lift(p, true); }, 120000);
    pending[msg.output] = p;
    var host = p.host && document.getElementById(p.host);
    if (host) host.classList.add('is-busy');
    blocker();
  }

  Shiny.addCustomMessageHandler('kiwi-plot-busy', raise);

  // Draws before the new value arrived belong to the figure being replaced
  $(document).on('shiny:value', function (e) {
    if (pending[e.name]) pending[e.name].seen = true;
  });

  $(document).on('shiny:error', function (e) {
    lift(pending[e.name], true);
  });

  // Two frames on, so the figure is painted when the spinner goes
  $(document).on('plotly_afterplot', function (e) {
    var p = pending[e.target.id];
    if (!p || !p.seen) return;
    requestAnimationFrame(function () {
      requestAnimationFrame(function () { lift(p, true); });
    });
  });

  // Arrow keys on the results of a run: Right/Down selects the next sample of
  // the picker, Left/Up the previous one, from "Show All" the first. The page
  // is blocked from the key press until the spectrum is drawn, and keys
  // pressed meanwhile (or held down) are dropped rather than queued.
  var NS = 'app-deconvolution_main-';
  var STEP = { ArrowRight: 1, ArrowDown: 1, ArrowLeft: -1, ArrowUp: -1 };

  // Whatever uses the arrow keys itself, or lies over the results (.inner: the
  // list within a picker's menu, which is marked as shown even when closed)
  function keysTaken(target) {
    if (document.querySelector('.modal.show, .popover.show, .dropdown-menu.show:not(.inner)')) return true;
    return !!(target.closest && target.closest(
      'input, textarea, select, [contenteditable="true"], [role="tab"], [role="slider"]'));
  }

  // On the window while capturing, before Bootstrap's handler on the document:
  // on the picker's button, focused after a pick, Up/Down would open its list
  window.addEventListener('keydown', function (e) {
    var step = STEP[e.key];
    if (!step || e.ctrlKey || e.altKey || e.metaKey || e.shiftKey) return;
    var picker = document.getElementById(NS + 'result_picker');
    if (!picker || picker.disabled || !picker.closest('.run-controls').offsetParent) return;
    if (keysTaken(e.target)) return;
    e.preventDefault();
    e.stopPropagation();

    var overlay = document.getElementById('blocking-overlay');
    if (pending[NS + 'spectrum'] || (overlay && getComputedStyle(overlay).display !== 'none')) return;
    var samples = Array.prototype.map.call(picker.options, function (o) { return o.value; })
      .filter(function (v) { return v !== '__show_all__'; });
    var at = samples.indexOf(picker.value);
    var next = samples[at < 0 ? (step > 0 ? 0 : -1) : at + step];
    if (!next) return;
    raise({ output: NS + 'spectrum', host: NS + 'spectrum_plot', block: true });
    $(picker).selectpicker('val', next).trigger('change');
  }, true);
})();

// Cubic spectra of a run (layout.meta.fit_scene, set in deconvolution_main.R)
// Plotly scales a 3D scene by its height alone, so with a fixed camera the
// cube left much of one card empty and was cut off in another. The camera is
// set to the closest distance at which the cube and its labels fit into the
// plot area, and the mass axis drawn out where the card is wide: before the
// figure is drawn, and again when the card changes size, unless the view was
// turned or zoomed by then.
(function () {
  // Room for the tick labels and axis titles around the cube, in pixels
  var PAD = { left: 60, right: 12, top: 12, bottom: 20 };
  // The longest mass axis, as a multiple of its length in the figure
  var MAX_STRETCH = 2.5;
  var fitted = {};

  function vec(p) { return [p.x, p.y, p.z]; }
  function xyz(a) { return { x: a[0], y: a[1], z: a[2] }; }
  function dot(a, b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
  function add(a, b, k) { return a.map(function (v, i) { return v + k * b[i]; }); }
  function unit(a) { return a.map(function (v) { return v / Math.sqrt(dot(a, a)); }); }
  function cross(a, b) {
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]];
  }

  function isFitted(layout) {
    return !!(layout && layout.meta && layout.meta.fit_scene && layout.scene &&
      layout.scene.camera && layout.scene.aspectratio);
  }

  // The camera looking the way `camera` does, for a scene of w x h pixels with
  // sample names `labels` pixels wide on its right, and the area the cube takes
  function fitScene(camera, aspect, w, h, labels) {
    var look = unit(add(vec(camera.center), vec(camera.eye), -1));
    var right = unit(cross(look, vec(camera.up)));
    var up = cross(right, look);
    var focal = h / 2 / Math.tan(Math.PI / 8); // plotly's 45 degree field of view
    var corners = [];
    [-0.5, 0.5].forEach(function (x) {
      [-0.5, 0.5].forEach(function (y) {
        [-0.5, 0.5].forEach(function (z) {
          corners.push([x * aspect.x, y * aspect.y, z * aspect.z]);
        });
      });
    });
    var padRight = PAD.right + labels, padBottom = PAD.bottom + labels / 3;
    var roomX = w - PAD.left - padRight, roomY = h - PAD.top - padBottom;
    if (roomX < 50 || roomY < 50) return null;

    // The cube centred in the room at distance `d`: the camera's target, and
    // whether the cube fits
    function place(d) {
      var c = [0, 0, 0], box;
      for (var i = 0; i < 12; i++) {
        box = [Infinity, -Infinity, Infinity, -Infinity];
        for (var k = 0; k < corners.length; k++) {
          var v = add(corners[k], c, -1);
          var depth = d + dot(v, look);
          if (depth < 0.1) return null;
          var x = dot(v, right) / depth * focal, y = dot(v, up) / depth * focal;
          box = [Math.min(box[0], x), Math.max(box[1], x), Math.min(box[2], y), Math.max(box[3], y)];
        }
        var dx = (box[0] + box[1]) / 2 - (PAD.left - padRight) / 2;
        var dy = (box[2] + box[3]) / 2 - (padBottom - PAD.top) / 2;
        c = add(add(c, right, dx * d / focal), up, dy * d / focal);
      }
      var bw = box[1] - box[0], bh = box[3] - box[2];
      return { center: c, area: bw * bh, fits: bw <= roomX && bh <= roomY };
    }

    var near = 0.5, far = 20;
    for (var i = 0; i < 25; i++) {
      var mid = (near + far) / 2, at = place(mid);
      if (at && at.fits) far = mid; else near = mid;
    }
    var best = place(far);
    return best && {
      area: best.area,
      camera: {
        up: camera.up,
        center: xyz(best.center),
        eye: xyz(add(best.center, look, -far))
      }
    };
  }

  // { camera, aspect }, from the proportions `aspect` the figure came with
  function fit(el, layout, aspect) {
    var m = layout.margin || {}, z = layout.scene.zaxis || {};
    var names = z.showticklabels ? [].concat(z.ticktext || []) : [];
    var longest = Math.max.apply(null, [0].concat(names.map(function (n) { return String(n).length; })));
    var best = null;
    for (var s = 1; s <= MAX_STRETCH + 0.01; s += 0.1) {
      var stretched = { x: aspect.x * s, y: aspect.y, z: aspect.z };
      var view = fitScene(
        layout.scene.camera, stretched,
        el.clientWidth - (m.l || 0) - (m.r || 0), el.clientHeight - (m.t || 0) - (m.b || 0),
        longest * 4 // slanted, and partly over the cube
      );
      if (view && (!best || view.area > best.area)) {
        best = { area: view.area, camera: view.camera, aspect: stretched };
      }
    }
    return best;
  }

  function remember(el, view, aspect) {
    // Copies: plotly writes later changes of the view into the object it got
    fitted[el.id] = JSON.parse(JSON.stringify({
      camera: view.camera, aspect: aspect, w: el.clientWidth, h: el.clientHeight
    }));
  }

  $(document).on('shiny:value', function (e) {
    delete fitted[e.name];
    var layout = e.value && e.value.x && e.value.x.layout;
    var el = document.getElementById(e.name);
    if (!el || !el.clientWidth || !isFitted(layout)) return;
    var aspect = layout.scene.aspectratio;
    var view = fit(el, layout, aspect);
    if (!view) return;
    layout.scene.camera = view.camera;
    layout.scene.aspectratio = view.aspect;
    remember(el, view, aspect);
  });

  $(document).on('plotly_afterplot', function (e) {
    var el = e.target, last = fitted[el.id];
    if (!last || !el.clientWidth || !isFitted(el.layout)) return;
    if (last.w === el.clientWidth && last.h === el.clientHeight) return;
    var scene = el._fullLayout.scene._scene, now = scene && scene.getCamera();
    if (!now) return;
    // (plotly normalises `up`, and turning the view moves the eye anyway)
    var kept = ['eye', 'center'].every(function (k) {
      return ['x', 'y', 'z'].every(function (i) {
        return Math.abs(now[k][i] - last.camera[k][i]) < 1e-3;
      });
    });
    if (!kept) return void delete fitted[el.id];
    var view = fit(el, el.layout, last.aspect);
    if (!view) return;
    remember(el, view, last.aspect);
    Plotly.relayout(el, { 'scene.camera': view.camera, 'scene.aspectratio': view.aspect });
  });
})();

// Target file list (Start Deconvolution dialog)
// Spreadsheet-style selection on the .kiwi-file-list checkbox groups:
//   click               toggle one file (it becomes the anchor)
//   Shift+click         give the range anchor..file the anchor's state
//   drag                paint the first file's new state over the rows passed,
//                       scrolling the list when held near its edges
//   Up/Down, Home/End   move focus; with Shift the rows passed take the
//                       anchor's state
//   Enter (or Space)    toggle (with Shift: range, as Shift+click)
//   Ctrl/Cmd+A          select all, or deselect all when all are selected
// Shiny hears one change event per gesture, not one per file.
(function () {
  var BOX = 'input[type="checkbox"]';
  var anchor = null;
  var drag = null;

  function boxes(list) {
    return Array.prototype.slice.call(list.querySelectorAll(BOX));
  }

  function setRange(all, from, to, state) {
    var lo = Math.min(from, to), hi = Math.max(from, to);
    for (var k = lo; k <= hi; k++) all[k].checked = state;
  }

  function notify(list) {
    var first = list.querySelector(BOX);
    if (first) first.dispatchEvent(new Event('change', { bubbles: true }));
  }

  function anchorIn(all) {
    return anchor ? all.indexOf(anchor) : -1;
  }

  // Paint up to the row under (x, y), clamped into the list so a pointer
  // above/below or beside it still reaches the edge rows
  function paintAt(x, y) {
    var r = drag.list.getBoundingClientRect();
    var cx = Math.min(Math.max(x, r.left + 4), r.right - 20);
    var cy = Math.min(Math.max(y, r.top + 2), r.bottom - 2);
    var el = document.elementFromPoint(cx, cy);
    var row = el && el.closest('.checkbox');
    if (!row || !drag.list.contains(row)) return;
    var idx = drag.all.indexOf(row.querySelector(BOX));
    if (idx < 0) return;
    setRange(drag.all, drag.last, idx, drag.state);
    drag.last = idx;
  }

  function autoscroll() {
    if (!drag) return;
    var r = drag.list.getBoundingClientRect(), edge = 24, dy = 0;
    if (drag.y < r.top + edge) dy = -Math.ceil((r.top + edge - drag.y) / 3);
    else if (drag.y > r.bottom - edge) dy = Math.ceil((drag.y - r.bottom + edge) / 3);
    if (dy) {
      drag.list.scrollTop += dy;
      paintAt(drag.x, drag.y);
    }
    drag.raf = requestAnimationFrame(autoscroll);
  }

  function endDrag() {
    if (!drag) return;
    cancelAnimationFrame(drag.raf);
    notify(drag.list);
    drag = null;
  }

  document.addEventListener('mousedown', function (e) {
    if (e.button !== 0) return;
    var row = e.target.closest && e.target.closest('.kiwi-file-list .checkbox');
    if (!row) return;
    var box = row.querySelector(BOX);
    if (!box) return;
    // No text selection, and the click that follows is cancelled below:
    // the state is set here so drag and Shift work the same way
    e.preventDefault();

    var list = row.closest('.kiwi-file-list');
    var all = boxes(list);
    var i = all.indexOf(box);
    var a = anchorIn(all);
    var state;

    if (e.shiftKey && a >= 0) {
      state = anchor.checked;
      setRange(all, a, i, state);
    } else {
      state = !box.checked;
      box.checked = state;
      anchor = box;
    }
    box.focus({ preventScroll: true });

    drag = { list: list, all: all, state: state, last: i, x: e.clientX, y: e.clientY };
    drag.raf = requestAnimationFrame(autoscroll);
  });

  document.addEventListener('mousemove', function (e) {
    if (!drag) return;
    if (!(e.buttons & 1)) return endDrag();
    drag.x = e.clientX;
    drag.y = e.clientY;
    paintAt(e.clientX, e.clientY);
  });

  window.addEventListener('mouseup', endDrag);
  window.addEventListener('blur', endDrag);

  // Mouse clicks were handled on mousedown. Keyboard clicks (Space, detail 0)
  // keep the native toggle.
  document.addEventListener('click', function (e) {
    if (e.detail === 0) return;
    if (e.target.closest && e.target.closest('.kiwi-file-list .checkbox')) {
      e.preventDefault();
    }
  }, true);

  // A native toggle (Space) moves the anchor; our own notify() events are
  // untrusted and leave it alone
  document.addEventListener('change', function (e) {
    if (e.isTrusted && e.target.matches && e.target.matches('.kiwi-file-list ' + BOX)) {
      anchor = e.target;
    }
  });

  // One tab stop for the whole list instead of one per file
  document.addEventListener('focusin', function (e) {
    var t = e.target;
    if (!t.matches || !t.matches('.kiwi-file-list ' + BOX)) return;
    boxes(t.closest('.kiwi-file-list')).forEach(function (b) {
      b.tabIndex = b === t ? 0 : -1;
    });
  });

  document.addEventListener('keydown', function (e) {
    var t = e.target;
    if (!t || !t.closest) return;

    if ((e.ctrlKey || e.metaKey) && !e.altKey && (e.key === 'a' || e.key === 'A')) {
      // Inside the picker, or on the freshly opened dialog itself (never in
      // a text field, where Ctrl+A selects text)
      var sel = t.closest('.kiwi-file-selector');
      var host = sel || (t.classList.contains('modal') ? t : null);
      var target = host && host.querySelector('.kiwi-file-list');
      if (!target) return;
      e.preventDefault();
      var every = boxes(target);
      var on = !every.every(function (b) { return b.checked; });
      every.forEach(function (b) { b.checked = on; });
      notify(target);
      return;
    }

    if (!t.matches('.kiwi-file-list ' + BOX)) return;
    var list = t.closest('.kiwi-file-list');
    var all = boxes(list);
    var i = all.indexOf(t);
    var a = anchorIn(all);
    var j;

    switch (e.key) {
      case 'ArrowDown': j = Math.min(i + 1, all.length - 1); break;
      case 'ArrowUp': j = Math.max(i - 1, 0); break;
      case 'Home': j = 0; break;
      case 'End': j = all.length - 1; break;
      case 'Enter':
        e.preventDefault();
        if (e.shiftKey && a >= 0) {
          setRange(all, a, i, anchor.checked);
        } else {
          t.checked = !t.checked;
          anchor = t;
        }
        notify(list);
        return;
      case ' ':
        if (e.shiftKey && a >= 0) {
          e.preventDefault();
          setRange(all, a, i, anchor.checked);
          notify(list);
        }
        return;
      default:
        return;
    }

    e.preventDefault();
    if (e.shiftKey) {
      if (a < 0) {
        anchor = t;
        t.checked = true;
      }
      setRange(all, i, j, anchor.checked);
      notify(list);
    }
    all[j].focus();
    all[j].scrollIntoView({ block: 'nearest' });
  });
})();

// Tab through the deconvolution parameters
// Tab goes from field to field. bslib gives every tooltip trigger (titles,
// labels, the wrappers of the help and save buttons) its own tabindex="0"
// when it enters the page, and the buttons are stops of their own, so all of
// them are taken out of the tab order. They stay clickable, and every default
// is also editable in Settings.
// The card is a renderUI output. shiny:value fires before it is in the page;
// shiny:bound fires on its inputs once it is, after bslib set the tabindex.
$(document).on('shiny:bound',
  '.deconvolution-init .param-card button',
  function () {
    this.closest('.param-card')
      .querySelectorAll('[data-bs-toggle="tooltip"], button')
      .forEach(function (el) { el.tabIndex = -1; });
  });
