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

// Spectrum busy state (see spectrum_busy() in deconvolution_main.R)
// The server is done with a spectrum well before it is on screen: "Show All"
// sends every spectrum of the run, and plotly takes seconds to draw that
// scene. So the server only raises the spinner, as its render starts, and it
// is lifted here once plotly has drawn the new figure (or the render failed).
//   {output, host, block}  spinner over #host until #output is drawn; with
//                          block, the page-wide wait-cursor overlay as well
//   {}                     lift now (reset, abort)
// Lifting after a draw sets the input <output>_drawn for the server.
(function () {
  var pending = null;

  function blocker(on) {
    var el = document.getElementById('blocking-overlay');
    if (el) el.style.display = on ? 'block' : 'none';
  }

  function lift(p, notify) {
    if (!p || p !== pending) return;
    pending = null;
    clearTimeout(p.timer);
    var host = document.getElementById(p.host);
    if (host) host.classList.remove('is-busy');
    if (p.block) blocker(false);
    if (notify) {
      Shiny.setInputValue(p.output + '_drawn', Date.now(), { priority: 'event' });
    }
  }

  Shiny.addCustomMessageHandler('decon-spectrum-busy', function (msg) {
    if (!msg.output) return lift(pending, false);
    // A render that follows one still being drawn keeps its blocking
    var block = !!msg.block || !!(pending && pending.block);
    if (pending) clearTimeout(pending.timer);
    var p = { output: msg.output, host: msg.host, block: block, seen: false };
    // Never leave the page blocked should no draw ever come
    p.timer = setTimeout(function () { lift(p, true); }, 120000);
    pending = p;
    var host = document.getElementById(p.host);
    if (host) host.classList.add('is-busy');
    if (block) blocker(true);
  });

  // Draws before the new value arrived belong to the figure being replaced
  $(document).on('shiny:value', function (e) {
    if (pending && e.name === pending.output) pending.seen = true;
  });

  $(document).on('shiny:error', function (e) {
    if (pending && e.name === pending.output) lift(pending, true);
  });

  // Two frames on, so the figure is painted when the spinner goes
  $(document).on('plotly_afterplot', function (e) {
    var p = pending;
    if (!p || !p.seen || e.target.id !== p.output) return;
    requestAnimationFrame(function () {
      requestAnimationFrame(function () { lift(p, true); });
    });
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

// Tab through the deconvolution parameters (Configure Spectrum Deconvolution)
// Each parameter sits beside a "Save Setting" button, and bslib gives every
// tooltip trigger its own tabindex="0" (see getOrCreateTriggerEl), so Tab
// used to stop three times per parameter: the field, the tooltip wrapper, and
// the button inside it. Two of those are fixed here:
//   - the wrapper stop is a duplicate of the control it wraps; it only
//     carried the tooltip text, which moves onto the control as its
//     accessible name (the icon-only buttons had none worth hearing)
//   - a save button is a tab stop only while the field differs from the
//     saved default, i.e. only while pressing it would do anything
// Nothing becomes unreachable: every default is also editable in Settings,
// and a save button that can act is always in the tab order. A field focused
// from the keyboard has its value selected so it can be overtyped; focusing
// it with the mouse still places the caret.
(function () {
  var CARD = '.deconvolution-init-ui-wrapper';
  var FIELD = '.deconv-param-input input, .deconv-param-input-adv input,' +
    ' .deconv-param-input-adv select';

  function saveBtn(field) {
    var row = field.closest('.save-default-button');
    return row && row.querySelector('.save-button button');
  }

  // A save button only answers for a value that is not the stored default
  function gate(field) {
    var btn = saveBtn(field);
    if (btn) btn.tabIndex = field.value === field.dataset.kiwiDefault ? -1 : 0;
  }

  function tidy() {
    var card = document.querySelector(CARD);
    if (!card) return;

    card.querySelectorAll('.save-button, .tooltip-bttn').forEach(function (w) {
      var btn = w.querySelector('button');
      if (!btn || w.tabIndex < 0) return;
      w.tabIndex = -1;
      var tip = w.closest('bslib-tooltip');
      var text = tip && tip.firstElementChild !== w &&
        tip.firstElementChild.textContent.trim();
      if (text && !btn.getAttribute('aria-label')) {
        btn.setAttribute('aria-label', text);
      }
    });

    card.querySelectorAll(FIELD).forEach(function (f) {
      // The value the card was rendered with is the saved default
      if (f.dataset.kiwiDefault === undefined) f.dataset.kiwiDefault = f.value;
      gate(f);
    });
  }

  function fieldOf(e) {
    var t = e.target;
    return t && t.closest && t.closest(CARD) && t.matches(FIELD) ? t : null;
  }

  // jQuery, not addEventListener: selectize (the peaknorm select) and Shiny's
  // update*Input fire change/input with jQuery .trigger() on the hidden
  // control, which never reaches a native listener.
  $(document).on('input change', function (e) {
    var f = fieldOf(e);
    if (f) gate(f);
  });

  // Saving makes the current value the default, so the button steps aside
  document.addEventListener('click', function (e) {
    var btn = e.target.closest && e.target.closest('.save-button button');
    if (!btn || !btn.closest(CARD)) return;
    var f = btn.closest('.save-default-button').querySelector(FIELD);
    if (f) {
      f.dataset.kiwiDefault = f.value;
      gate(f);
    }
  });

  // :focus-visible is the browser's own "arrived here by keyboard" answer
  document.addEventListener('focusin', function (e) {
    var f = fieldOf(e);
    if (f && f.select && f.matches(':focus-visible')) f.select();
  });

  // The card is a renderUI output, so re-run whenever it is drawn again
  $(document).on('shiny:value', function (e) {
    if (!/-deconvolution_ui$/.test(e.name)) return;
    requestAnimationFrame(tidy);
  });

  document.addEventListener('DOMContentLoaded', tidy);
})();
