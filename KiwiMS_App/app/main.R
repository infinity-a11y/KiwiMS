# app/main.R

box::use(
  bslib,
  shiny,
  shinyjs[disable, enable, hide, hidden, show, runjs, useShinyjs],
  shinyWidgets[show_toast],
  waiter[useWaiter, waiter_hide, waiterShowOnLoad],
)

box::use(
  app / logic / dev_utils,
  app /
    logic /
    main_ui[licence_modal_body, unidec_modal_body, update_modal_body],
  app / logic / update_check[fetch_remote_version, update_state],
  app / view / conversion_main,
  app / view / conversion_sidebar,
  app / view / deconvolution_main,
  app / view / deconvolution_sidebar,
  app / view / log_view,
  app / view / log_sidebar,
  app /
    logic /
    logging[
      start_logging,
      write_log,
      close_logging,
      get_session_dir,
      log_app_errors,
      last_app_error_age,
    ],
  app /
    logic /
    user_settings[
      read_user_settings,
      save_user_settings,
      update_user_setting,
      get_default_user_settings,
      unidec_conf_file,
      save_unidec_conf,
      clear_unidec_conf,
      ADD_SETTINGS_PROFILE,
      DEFAULT_SETTINGS_PROFILE,
      active_settings_profile,
      active_settings_profile_changed,
      delete_settings_profile,
      rename_settings_profile,
      set_active_settings_profile,
      settings_profile_choices,
      settings_profile_name_problem,
    ],
  app /
    logic /
    helper_functions[
      config_badge,
      config_icon,
      example_config,
      get_kiwims_version,
      normalize_colnames,
      normalize_config_units,
      read_config_file,
      validate_config,
      write_example_config_xlsx,
    ],
  app / logic / ms_formats[has_ms_extension],
  app /
    logic /
    support_bundle[list_log_sessions, session_choices, write_support_bundle],
  app / logic / help_modal[help_modal, help_note, help_section],
  app /
    logic /
    session_restore[
      park_state,
      register_live,
      tab_token,
      take_state,
      unregister_live,
    ],
  app /
    logic /
    conversion_functions[hit_preference_choices, hit_preference_rule],
)

suppressWarnings(library(logr))

# Browser connections of this R process. The server used to stop as soon as
# its browser session ended, but a session also ends when the browser drops
# the connection on its own: a background tab put to sleep or discarded after
# some time without use, a laptop in standby. The page then stayed greyed out
# and KiwiMS had to be started again. Now only a page that was closed or
# reloaded (static/js/connection.js says so before it goes) stops the server,
# after a grace period in which a reload comes back; after a dropped
# connection the server keeps running and the page reconnects by reloading.
connections <- new.env()
connections$open <- 0L
connections$cancel_stop <- NULL
connections$logging <- FALSE

# Seconds a closed page has to come back (a reload) before the server stops
close_grace <- 15

# The count is also written for the launcher (KIWIMS_SESSION_FILE, set by
# dev/launcher/KiwiMS.Launcher.cs): a second launch opens a browser tab while no page is open
set_open_connections <- function(n) {
  connections$open <- max(0L, n)
  file <- Sys.getenv("KIWIMS_SESSION_FILE")
  if (nzchar(file)) {
    try(writeLines(as.character(connections$open), file), silent = TRUE)
  }
}

# Notes in the log when R itself did not run for a while - the computer was in
# standby or hibernation - which is what a dropped connection often follows.
# One loop per process.
watch_r_pauses <- function() {
  last <- Sys.time()
  tick <- function() {
    now <- Sys.time()
    gap <- as.numeric(difftime(now, last, units = "secs"))
    if (gap > 120) {
      write_log(sprintf(
        "KiwiMS did not run for %.0f s (computer in standby?)",
        gap
      ))
    }
    last <<- now
    later::later(tick, 30)
  }
  later::later(tick, 30)
}

# A parked state without the place in the app it was left at: the main tab,
# the result interface and the deconvolution sample shown. Kept for a session
# an error ended, so the reload opens the analysis but not the view that
# failed. Marked, so a failure right after it is recognised (see server()).
without_place <- function(state) {
  state$crashed <- TRUE
  state$main$tab <- NULL
  state$conv_sidebar$analysis_select <- NULL
  state$decon_main$selected <- NULL
  state
}

cancel_pending_stop <- function() {
  if (is.function(connections$cancel_stop)) {
    connections$cancel_stop()
  }
  connections$cancel_stop <- NULL
}

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)

  shiny$tagList(
    dev_utils$add_dev_headers(),
    shiny$tags$head(
      shiny$tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = paste0(
          "static/css/app.min.css?v=",
          get_kiwims_version()["version"]
        )
      ),
      # Tells a closed page from a dropped connection, reconnects after one
      shiny$tags$script(
        src = paste0(
          "static/js/connection.js?v=",
          get_kiwims_version()["version"]
        )
      ),
      # Lets spinner-wrapped outputs built hidden render once they are shown
      shiny$tags$script(
        src = paste0(
          "static/js/hidden_outputs.js?v=",
          get_kiwims_version()["version"]
        )
      ),
      # WebGL plots: layering, context limit, SVG fallback, mass range
      shiny$tags$script(
        src = paste0(
          "static/js/webgl.js?v=",
          get_kiwims_version()["version"]
        )
      ),
      # Two things of Shiny that made every change of the page costly
      shiny$tags$script(
        src = paste0(
          "static/js/style_cost.js?v=",
          get_kiwims_version()["version"]
        )
      ),
      # Report dialog and the include toggles of the card headers
      shiny$tags$script(
        src = paste0(
          "static/js/report.js?v=",
          get_kiwims_version()["version"]
        )
      )
    ),
    shiny$div(id = "blocking-overlay"),
    shiny$tags$script(shiny$HTML(
      "
      (function() {
        var map = new Map();
        $(document).on('shiny:recalculating', function(event) {
          var el = event.target;
          if (el.closest && el.closest('.conversion-main-spinner')) {
            el.classList.add('kiwi-rendering');
            map.set(el.id, el);
          }
        });
        $(document).on('shiny:value shiny:error', function(event) {
          var el = map.get(event.name);
          if (!el) return;
          map.delete(event.name);
          requestAnimationFrame(function() {
            requestAnimationFrame(function() {
              el.classList.remove('kiwi-rendering');
            });
          });
        });
      })();
    "
    )),
    shiny$tags$script(shiny$HTML(
      "
      // Legend rows that only explain a symbol or colour (legendgroup prefix
      // 'kiwims-key-', see legend_key_group()) draw no data, so a click would
      // only grey out the row and a double click would hide every trace that
      // does. plotly cancels the click when a jQuery handler on the plot
      // returns false; plots announce themselves through the bubbling
      // plotly_afterplot event, and the handler is bound once per plot.
      (function() {
        function keyRowClick(e, d) {
          var t = d && d.fullData && d.fullData[d.curveNumber];
          if (t && String(t.legendgroup || '').indexOf('kiwims-key-') === 0) {
            return false;
          }
        }
        $(document).on('plotly_afterplot', function(e) {
          var $gd = $(e.target);
          if ($gd.data('kiwiKeyGuard')) return;
          $gd.data('kiwiKeyGuard', true);
          $gd.on('plotly_legendclick.kiwiKey', keyRowClick);
        });
      })();
    "
    )),
    shiny$tags$script(shiny$HTML(
      "
      // Captured from the on-screen plot at click time (see the click handler
      // below) so a zoomed-in export matches what the user is looking at
      // instead of always re-rendering the full, unzoomed figure — the
      // server only ever knows the plot's default view, never the client-side
      // zoom state, so this has to be read out of the live Plotly DOM node.
      var _kiwiPendingZoomRange = null;
      var _kiwiPendingCamera = null;
      // The tick values each 3D axis showed on screen, by scene and axis, so
      // the export labels the same values rather than ones plotly picks anew
      var _kiwiPendingTicks = null;

      // Annotations and axis titles are cut off by the SVG viewport as soon as
      // they're drawn past the edge of the paper - a label anchored above a
      // plot area whose top margin is 0, for one. Estimating how much room
      // those need from font size and text length is guesswork, so instead
      // render once, measure what actually overflowed, and hand back exactly
      // that much. Deliberately left/top/bottom only: a legend at x > 1 is
      // NOT part of this - see kiwiFitLegend for why measuring its right-edge
      // overflow the same way is actively misleading.
      function kiwiFitPaper(div) {
        var paper = div.getBoundingClientRect();
        if (!paper.width || !paper.height) return Promise.resolve();
        var grow = { l: 0, t: 0, b: 0 };
        var anns = (div.layout && div.layout.annotations) || [];
        var nodes = div.querySelectorAll('.infolayer .annotation, .infolayer .g-gtitle');
        Array.prototype.forEach.call(nodes, function(node) {
          // The side tables hang from the top of the plot area, so a bigger
          // bottom margin never brings them back onto the canvas - it only
          // squashed the spectrum. kiwiFitSideTables sizes the canvas for them.
          var ann = anns[+node.getAttribute('data-index')];
          if (node.classList.contains('annotation') && kiwiIsSideTable(ann)) return;
          var b = node.getBoundingClientRect();
          if (!b.width && !b.height) return;
          grow.l = Math.max(grow.l, paper.left - b.left);
          grow.t = Math.max(grow.t, paper.top - b.top);
          grow.b = Math.max(grow.b, b.bottom - paper.bottom);
        });
        var m = (div._fullLayout && div._fullLayout.margin) || {};
        var update = {}, any = false;
        ['l', 't', 'b'].forEach(function(side) {
          if (grow[side] > 1) {
            update['margin.' + side] = Math.ceil((m[side] || 0) + grow[side] + 8);
            any = true;
          }
        });
        return any ? Plotly.relayout(div, update) : Promise.resolve();
      }

      // The tables add_side_tables() (deconvolution_functions.R) draws beside
      // a spectrum: annotations and pixel-sized lines carrying this name.
      function kiwiIsSideTable(item) {
        return !!item && item.name === 'kiwims-side-table';
      }

      function kiwiHasSideTables(layout) {
        return (layout.shapes || []).some(kiwiIsSideTable);
      }

      // The tables are placed in pixels down from the top of the plot area,
      // so once their text is scaled up for export they can run longer than
      // the plot is tall and off the bottom of the canvas. Grow the canvas by
      // exactly the shortfall: the top margin stays put, so the plot area
      // takes all of the extra height and the tables end inside it. Resolves
      // to the canvas height.
      function kiwiFitSideTables(div, height) {
        var extent = 0;
        ((div.layout && div.layout.shapes) || []).forEach(function(s) {
          if (!kiwiIsSideTable(s) || s.ysizemode !== 'pixel') return;
          extent = Math.max(extent, -Math.min(s.y0, s.y1));
        });
        var plotHeight = div._fullLayout && div._fullLayout._size &&
                         div._fullLayout._size.h;
        if (!(extent > 0) || !(plotHeight > 0)) return Promise.resolve(height);
        var shortfall = Math.ceil(extent + 8 - plotHeight);
        if (shortfall <= 0) return Promise.resolve(height);
        var newHeight = height + shortfall;
        div.style.height = newHeight + 'px';
        return Plotly.relayout(div, { height: newHeight })
          .then(function() { return newHeight; });
      }

      // A legend at the default x=1.02/xref='paper' is NOT positioned relative
      // to margin.r at all - it is paper-relative, and Plotly clamps it to
      // paperWidth - legend._width so it never draws past the right edge of the
      // canvas. That clamp is why measuring whether the legend crosses
      // paper.right always reads ~0: it can't not be true, whatever margin.r
      // is set to.
      // Confirmed against the real renderer (not just this comment): growing
      // margin.r from 0 to several thousand px moved the legend's rendered
      // position by exactly zero pixels.
      //
      // What actually happens when the legend is wider than the room left of
      // that clamp point is it lands on top of the plot instead of past its
      // edge - spectrum_plot() sets margin.r = 0 outright, so this is the
      // normal case for any legend entry longer than a couple of characters
      // once the label-size scaling below is applied. The only lever that
      // moves a paper-relative legend is the paper's own width, so this grows
      // it by exactly the legend's measured width and reserves that same
      // amount as margin.r, which keeps the plot itself the same size and
      // simply appends a legend-width gutter to its right.
      function kiwiFitLegend(div, width) {
        if (div._fullLayout.showlegend === false) return Promise.resolve(width);
        // A horizontal legend runs along the top or bottom and wraps to the
        // canvas width. It always overlaps the plot area's span, which read
        // as a legend lying on the plot and appended an empty gutter.
        if (div._fullLayout.legend && div._fullLayout.legend.orientation === 'h')
          return Promise.resolve(width);
        var legend = div.querySelector('.infolayer .legend');
        if (!legend) return Promise.resolve(width);
        var legendWidth = kiwiLegendWidth(div);
        if (!(legendWidth > 0)) return Promise.resolve(width);
        var domainRight = div.getBoundingClientRect().right -
          ((div._fullLayout.margin && div._fullLayout.margin.r) || 0);
        // Labels hung just right of the plot (the Mean / SD lines of the
        // binding-vs-hit-rate plot) share the right margin with the legend,
        // which sits at the canvas edge: the room they take comes out of the
        // gutter next to the legend
        var notes = kiwiMarginNotes(div);
        var noteNeed = notes.reach > 0 ? Math.ceil(notes.reach + 12) : 0;
        if (legend.getBoundingClientRect().left >= domainRight - 1) {
          var shortfall = noteNeed ?
            Math.ceil(noteNeed - (legend.getBoundingClientRect().left - notes.edge)) : 0;
          if (shortfall <= 0) return Promise.resolve(width);
          var grownWidth = width + shortfall;
          var grownMargin = ((div._fullLayout.margin && div._fullLayout.margin.r) || 0) + shortfall;
          div.style.width = grownWidth + 'px';
          return Plotly.relayout(div, { width: grownWidth, 'margin.r': grownMargin })
            .then(function() { return grownWidth; });
        }
        // Room for the safety margin kiwiFitLegendClip takes, plus a visible
        // gap: at export sizes a fixed 12px gutter is invisible and the last
        // glyph ends up flush against the edge of the page.
        var neededR = Math.ceil(legendWidth + kiwiLegendSafetyPad(div) + 12) + noteNeed;
        var newWidth = width + neededR;
        div.style.width = newWidth + 'px';
        return Plotly.relayout(div, { width: newWidth, 'margin.r': neededR })
          .then(function() { return newWidth; });
      }

      // The annotations anchored at the plot's right edge (paper x >= 1): where
      // that edge is on the page, and how far the widest of them reaches past it
      function kiwiMarginNotes(div) {
        var anns = div._fullLayout.annotations || [];
        var edge = Infinity, reach = 0;
        Array.prototype.forEach.call(
          div.querySelectorAll('.infolayer .annotation[data-index]'), function(node) {
            var ann = anns[+node.getAttribute('data-index')];
            if (!ann || ann.xref !== 'paper' || !(ann.x >= 1)) return;
            var nb = node.getBoundingClientRect();
            if (!nb.width) return;
            var shift = ann.xshift || 0;
            edge = Math.min(edge, nb.left - shift);
            reach = Math.max(reach, nb.width + shift);
          });
        return { edge: edge, reach: reach };
      }

      // A legend taller than the canvas allows (_effHeight, capped by the
      // figure's height) gets a scrollbar, and in an image the entries past
      // it are simply gone - at the larger label sizes the fit key of the
      // binding curve. Grow the canvas by the shortfall until it fits; the
      // margins stay put, so the plot area takes the extra height. Resolves
      // to the canvas height.
      function kiwiFitLegendHeight(div, height, tries) {
        var lg = div._fullLayout.legend;
        tries = tries || 0;
        if (div._fullLayout.showlegend === false || !lg || tries > 3 ||
            !(lg._height > lg._effHeight + 0.5))
          return Promise.resolve(height);
        var newHeight = height + Math.ceil(lg._height - lg._effHeight) + 8;
        div.style.height = newHeight + 'px';
        return Plotly.relayout(div, { height: newHeight }).then(function() {
          return kiwiFitLegendHeight(div, newHeight, tries + 1);
        });
      }

      // How wide the legend really is, which is not always what Plotly thinks.
      // legend._width is Plotly's own estimate and it is what the legend's clip
      // rectangle is cut to, so when the estimate falls short of the text that
      // actually got drawn the last characters are shaved off - the compound
      // name ending mid-glyph at the edge of an export. Measuring the rendered
      // contents gives the true number; the bigger of the two is the one to
      // reserve room for.
      function kiwiLegendWidth(div) {
        var declared = (div._fullLayout.legend && div._fullLayout.legend._width) || 0;
        return Math.max(declared, kiwiLegendContentWidth(div));
      }

      function kiwiLegendContentWidth(div) {
        var scrollbox = div.querySelector('.infolayer .legend .scrollbox');
        if (!scrollbox || !scrollbox.getBBox) return 0;
        try {
          var box = scrollbox.getBBox();
          return Math.ceil(box.x + box.width + 4);
        } catch (e) {
          return 0;
        }
      }

      // Roughly one character at the legend's own type size. Both the measured
      // content width and Plotly's own estimate come from text metrics, and a
      // shortfall of a few percent is the difference between a compound name
      // ending in a digit and one ending in half a digit - so the legend gets
      // a character of slack on top of whatever was measured rather than being
      // trusted to the pixel.
      function kiwiLegendSafetyPad(div) {
        var size = (div._fullLayout.legend && div._fullLayout.legend.font &&
                    div._fullLayout.legend.font.size) || 12;
        return Math.max(12, Math.ceil(size * 0.75));
      }

      // Widens the legend's clip rectangle past whatever was actually drawn and
      // slides the legend left by the same amount, so the extra width comes out
      // of the gutter kiwiFitLegend reserved rather than off the edge of the
      // page. Has to run after the final relayout, because a relayout redraws
      // the legend and puts the original clip back.
      function kiwiFitLegendClip(div) {
        var legend = div.querySelector('.infolayer .legend');
        if (!legend) return;
        var scrollbox = legend.querySelector('.scrollbox');
        if (!scrollbox) return;
        var declared = (div._fullLayout.legend && div._fullLayout.legend._width) || 0;
        var extra = Math.max(0, kiwiLegendContentWidth(div) - declared) +
                    kiwiLegendSafetyPad(div);
        var clip = scrollbox.getAttribute('clip-path') || '';
        var id = clip.replace(/^url\\(['\"]?#?/, '').replace(/['\"]?\\)$/, '');
        if (id) {
          var clipRect = div.querySelector('[id=\"' + id + '\"] rect');
          if (clipRect)
            clipRect.setAttribute(
              'width', parseFloat(clipRect.getAttribute('width') || 0) + extra);
        }
        var bg = legend.querySelector('rect.bg');
        if (bg)
          bg.setAttribute('width', parseFloat(bg.getAttribute('width') || 0) + extra);
        var move = /translate\\(\\s*([-0-9.]+)[ ,]\\s*([-0-9.]+)\\s*\\)/.exec(
          legend.getAttribute('transform') || '');
        if (!move) return;
        var legendX = parseFloat(move[1]);
        var paperWidth = div._fullLayout.width || 0;
        // Plotly does not always pull the legend back onto the canvas: left to
        // itself it can sit at x = 1.02 of the plot area and hang off the right
        // edge, which is the last glyph of a compound name going missing. Slide
        // it by whatever that overhang actually measures, never less than the
        // safety margin...
        var rightEdge = legendX + Math.max(declared, kiwiLegendContentWidth(div));
        var pad = kiwiLegendSafetyPad(div);
        var shift = Math.max(pad, rightEdge + pad - paperWidth);
        // ...and never more than the gutter kiwiFitLegend reserved, or the
        // legend backs out of it and onto the plot.
        var domainRight = paperWidth -
                          ((div._fullLayout.margin && div._fullLayout.margin.r) || 0);
        shift = Math.min(shift, Math.max(0, legendX - domainRight));
        legend.setAttribute(
          'transform', 'translate(' + (legendX - shift) + ',' + move[2] + ')');
      }

      // The only way past Plotly's 16px clamp on legend key symbols: resize
      // them in the rendered SVG. The symbol paths are drawn centred on their
      // own translate origin, so appending a scale keeps each one centred where
      // it already sits. Runs after the last relayout, since a relayout redraws
      // the legend.
      function kiwiScaleLegendSymbols(div, scale) {
        if (!(scale > 1)) return;
        var nodes = div.querySelectorAll('.legend .legendpoints path');
        Array.prototype.forEach.call(nodes, function(p) {
          var t = p.getAttribute('transform') || '';
          p.setAttribute('transform', t + ' scale(' + scale + ')');
          // A scale multiplies the outline along with the shape, so the key
          // came out ringed in a border several times heavier than the same
          // marker carries inside the plot. Dividing it back out leaves the
          // stroke at the width-to-size ratio the in-plot markers hold, which
          // is constant across label sizes.
          var w = parseFloat(p.style.strokeWidth || p.getAttribute('stroke-width'));
          if (w > 0) p.style.strokeWidth = (w / scale) + 'px';
        });
      }

      function kiwiWait(ms) {
        return new Promise(function(resolve) { setTimeout(resolve, ms); });
      }

      // A 3D scene is drawn by WebGL onto a transparent canvas laid over its
      // part of the plot. Draws a frame of it and reads it back at layout
      // pixels, whatever ratio the canvas is drawn at: { px (RGBA), w, h,
      // frame }, the frame being the canvas's box in the div's own pixels.
      function kiwiScenePixels(div, key) {
        var scene = div._fullLayout[key] && div._fullLayout[key]._scene;
        var canvas = scene && ((scene.glplot && scene.glplot.canvas) || scene.canvas);
        if (!canvas || !canvas.width) return null;
        var page = div.getBoundingClientRect();
        var box = canvas.getBoundingClientRect();
        var w = Math.max(1, Math.round(box.width));
        var h = Math.max(1, Math.round(box.height));
        var probe = document.createElement('canvas');
        probe.width = w;
        probe.height = h;
        var ctx = probe.getContext('2d', { willReadFrequently: true });
        // The canvas only holds a frame until the browser has shown it, so
        // draw one and read it in the same go, as Plotly's own toImage does.
        if (scene.glplot && scene.glplot.redraw) scene.glplot.redraw();
        ctx.drawImage(canvas, 0, 0, w, h);
        var l = box.left - page.left, t = box.top - page.top;
        return {
          px: ctx.getImageData(0, 0, w, h).data, w: w, h: h,
          frame: { left: l, top: t, right: l + w, bottom: t + h }
        };
      }

      // Whatever is not transparent on the scene's canvas is the figure
      // itself: lines, markers, grid and axis labels. Returns its box in the
      // div's own pixels, along with the box of the canvas (frame), or null.
      function kiwiSceneContentBox(div, key) {
        var shot = kiwiScenePixels(div, key);
        if (!shot) return null;
        var w = shot.w, h = shot.h, px = shot.px;
        var x0 = w, y0 = h, x1 = -1, y1 = -1;
        for (var y = 0; y < h; y++) {
          for (var x = 0; x < w; x++) {
            if (px[(y * w + x) * 4 + 3] <= 8) continue;
            if (x < x0) x0 = x;
            if (x > x1) x1 = x;
            if (y < y0) y0 = y;
            y1 = y;
          }
        }
        if (x1 < 0) return null;
        var f = shot.frame;
        var box = {
          left: f.left + x0, top: f.top + y0, right: f.left + x1 + 1,
          bottom: f.top + y1 + 1, frame: f
        };
        // TRIAL: axis titles drawn as scene annotations are SVG, not part of
        // the canvas, but belong to the drawing all the same
        var page = div.getBoundingClientRect();
        Array.prototype.forEach.call(
          div.querySelectorAll('.infolayer g.annotation-' + key),
          function(node) {
            var b = node.getBoundingClientRect();
            if (!b.width || !b.height) return;
            box.left = Math.min(box.left, b.left - page.left);
            box.top = Math.min(box.top, b.top - page.top);
            box.right = Math.max(box.right, b.right - page.left);
            box.bottom = Math.max(box.bottom, b.bottom - page.top);
          });
        return box;
      }

      // TRIAL (KIWIMS_AXIS_TITLES=key): the paper annotation naming the 3D
      // axes, { index, node } or null
      function kiwiAxisKey(div) {
        var anns = (div._fullLayout && div._fullLayout.annotations) || [];
        for (var i = 0; i < anns.length; i++) {
          if (anns[i].name !== 'kiwims-axis-key') continue;
          var node = div.querySelector('.infolayer g.annotation[data-index=\"' + i + '\"]');
          return { index: i, node: node };
        }
        return null;
      }

      // The pixels that differ between two reads of the scene, as a 0/1 mask
      function kiwiPixelDiff(a, b) {
        var n = a.w * a.h, mask = new Uint8Array(n);
        for (var i = 0; i < n; i++) {
          var k = i * 4;
          if (Math.abs(a.px[k] - b.px[k]) + Math.abs(a.px[k + 1] - b.px[k + 1]) +
              Math.abs(a.px[k + 2] - b.px[k + 2]) + Math.abs(a.px[k + 3] - b.px[k + 3]) > 40)
            mask[i] = 1;
        }
        return mask;
      }

      // Grows a mask by r pixels in every direction (a square neighbourhood)
      function kiwiDilate(mask, w, h, r) {
        var tmp = new Uint8Array(w * h), out = new Uint8Array(w * h);
        for (var y = 0; y < h; y++) {
          var run = -Infinity;
          for (var x = 0; x < w; x++) {
            if (mask[y * w + x]) run = x;
            if (x - run <= r) tmp[y * w + x] = 1;
          }
          run = Infinity;
          for (x = w - 1; x >= 0; x--) {
            if (mask[y * w + x]) run = x;
            if (run - x <= r) tmp[y * w + x] = 1;
          }
        }
        for (x = 0; x < w; x++) {
          run = -Infinity;
          for (y = 0; y < h; y++) {
            if (tmp[y * w + x]) run = y;
            if (y - run <= r) out[y * w + x] = 1;
          }
          run = Infinity;
          for (y = h - 1; y >= 0; y--) {
            if (tmp[y * w + x]) run = y;
            if (run - y <= r) out[y * w + x] = 1;
          }
        }
        return out;
      }

      // Plotly places 3D tick labels and axis titles fixed distances out from
      // their axes (tickPad, labelPad), whatever size they are drawn at, so
      // at larger label sizes, or with long tick labels, the ticks run into
      // the titles, and the tick labels of two axes into each other where
      // the axes meet. Nothing in the layout reaches those distances, but the
      // scene keeps them on its axes options, where a replot leaves them
      // alone.
      //
      // How the pads work, as plotly's gl3d axes draw them: an axis's labels
      // are pushed out at right angles to it, component j of that push
      // scaled by pad[j] - so pad[j] moves the labels of every axis whose
      // push has a j part, and never those of axis j itself. A title is
      // pushed on from where its tick labels were pushed to, so it has to be
      // measured with them in place: they are made transparent, not hidden.
      //
      // The labels are drawn a group at a time and compared pixel by pixel,
      // a clash being any pixel of one within a gap of another. Each round
      // tries growing each pad component and keeps the one that leaves the
      // least clash - first among the tick labels of different axes, then
      // between the titles and the tick labels - until nothing clashes, or
      // no step helps any more.
      //
      // Where two axes meet, both their end labels are pushed the same way,
      // and no pad parts them. What is left of such a clash is resolved by
      // leaving out the clashing tick label of the axis that has more of
      // them (the intensity axis's 0 rather than the first mass), through
      // the axis's tickvals, and checking again.
      //
      // Resolves to whether anything moved.
      function kiwiSeparateSceneLabels(div, key, depth) {
        depth = depth || 0;
        var scene = div._fullLayout[key] && div._fullLayout[key]._scene;
        var opts = scene && scene.axesOptions;
        if (!opts || !opts.labelPad || !opts.tickPad || !opts.tickColor ||
            !opts.ticks || !scene.glplot || !scene.glplot.axes)
          return Promise.resolve(false);
        var ticksOn = opts.tickEnable.slice(), titlesOn = opts.labelEnable.slice();
        var tickColors = opts.tickColor.map(function(c) { return c.slice(); });
        var ALL = 3, NONE = -1;
        // Draws the tick labels of one axis (or ALL, or NONE) and one title
        function shoot(tickAxis, titleAxis) {
          for (var i = 0; i < 3; i++) {
            var c = tickColors[i];
            var shown = tickAxis === ALL || tickAxis === i;
            opts.tickColor[i] = [c[0], c[1], c[2], shown ? c[3] : 0];
            opts.labelEnable[i] = i === titleAxis && titlesOn[i];
          }
          scene.glplot.axes.update(opts);
          return kiwiScenePixels(div, key);
        }
        function overlap(a, b) {
          var n = 0;
          for (var p = 0; p < a.length; p++) if (a[p] === 1 && b[p] === 1) n++;
          return n;
        }
        var moved = false, drop = null;
        var bare, gap, step;
        function relieve(pads, clash) {
          var now = clash();
          for (var round = 0; round < 16 && now > 0; round++) {
            var best = -1, least = now;
            for (var j = 0; j < 3; j++) {
              pads[j] += step;
              var c = clash();
              pads[j] -= step;
              if (c < least) { best = j; least = c; }
            }
            if (best < 0) break;
            pads[best] += step;
            now = least;
            moved = true;
          }
          return now;
        }
        function ownTicks() {
          return [0, 1, 2].map(function(a) {
            return ticksOn[a] ? kiwiPixelDiff(shoot(a, NONE), bare) : null;
          });
        }
        // The pairs of axes whose tick labels clash, and by how much
        function tickPairs(own) {
          var pairs = [];
          for (var i = 0; i < 3; i++) {
            if (!own[i]) continue;
            var near = null;
            for (var k = i + 1; k < 3; k++) {
              if (!own[k]) continue;
              near = near || kiwiDilate(own[i], bare.w, bare.h, gap);
              var n = overlap(near, own[k]);
              if (n > 0) pairs.push({ a: i, b: k, n: n });
            }
          }
          return pairs;
        }
        // The tickvals that leave out the labels of one axis clashing with
        // another's - of the pair, the axis with more labels
        function dropClashing(own, pair) {
          var d = opts.ticks[pair.a].length > opts.ticks[pair.b].length ? pair.a : pair.b;
          var other = kiwiDilate(own[d === pair.a ? pair.b : pair.a], bare.w, bare.h, gap);
          // The scene works its ticks out from the axis afresh on every
          // redraw, so each label is drawn alone by giving the axis that one
          // tick for the moment. It has to be the axis the scene draws
          // from: after a relayout that did not replot the scene (the
          // legend's gutter), _fullLayout holds a newer copy the scene never
          // reads. A tick's position is in the scene's scaled units, and on
          // a log axis in log10 of the value.
          var axis = (scene.fullSceneLayout || div._fullLayout[key])[['xaxis', 'yaxis', 'zaxis'][d]];
          var saved = { tickmode: axis.tickmode, tickvals: axis.tickvals, ticktext: axis.ticktext };
          var ticks = opts.ticks[d].slice(), keep = [];
          try {
            ticks.forEach(function(tick) {
              var value = tick.x / scene.dataScale[d];
              if (axis.type === 'log') value = Math.pow(10, value);
              value = +value.toPrecision(12);
              axis.tickmode = 'array';
              axis.tickvals = [value];
              axis.ticktext = [tick.text];
              // Against the scene drawn with the same single tick, but its
              // label hidden: the grid follows the ticks, so against the
              // full grid of `bare` the missing grid lines would count as
              // part of the label
              var label = kiwiPixelDiff(shoot(d, NONE), shoot(NONE, NONE));
              if (overlap(label, other) === 0)
                keep.push(value);
            });
          } finally {
            axis.tickmode = saved.tickmode;
            axis.tickvals = saved.tickvals;
            axis.ticktext = saved.ticktext;
          }
          if (keep.length === ticks.length || keep.length < 2) return null;
          var update = {};
          update[key + '.' + ['xaxis', 'yaxis', 'zaxis'][d] + '.tickvals'] = keep;
          return update;
        }
        try {
          bare = shoot(NONE, NONE);
          if (!bare) return Promise.resolve(false);
          var size = Math.max.apply(null, opts.tickSize.concat(opts.labelSize));
          gap = Math.max(3, Math.round(0.3 * size));
          step = Math.max(2, Math.round(0.25 * size));
          var left = relieve(opts.tickPad, function() {
            return tickPairs(ownTicks()).reduce(function(n, p) { return n + p.n; }, 0);
          });
          if (left > 0 && depth < 3) {
            var own = ownTicks(), pairs = tickPairs(own);
            if (pairs.length) drop = dropClashing(own, pairs[0]);
          }
          var ticks = kiwiDilate(kiwiPixelDiff(shoot(ALL, NONE), bare), bare.w, bare.h, gap);
          relieve(opts.labelPad, function() {
            var n = 0;
            for (var i = 0; i < 3; i++) {
              if (!titlesOn[i] || !opts.labels[i]) continue;
              n += overlap(kiwiPixelDiff(shoot(NONE, i), bare), ticks);
            }
            return n;
          });
        } finally {
          for (var j = 0; j < 3; j++) {
            opts.tickColor[j] = tickColors[j];
            opts.labelEnable[j] = titlesOn[j];
          }
          scene.glplot.axes.update(opts);
          if (scene.glplot.redraw) scene.glplot.redraw();
        }
        if (!drop) return Promise.resolve(moved);
        return Plotly.relayout(div, drop).then(function() {
          return kiwiWait(300);
        }).then(function() {
          return kiwiSeparateSceneLabels(div, key, depth + 1);
        }).then(function() { return true; });
      }

      // Points the scene's camera from `distance` away along the direction it
      // already looks in, at a target panned by dx/dy pixels on screen.
      // Camera and target move together, so the view direction - and a
      // rotation set on screen - is kept.
      function kiwiMoveCamera(div, key, distance, dx, dy, frameHeight) {
        var cam = div._fullLayout[key]._scene.getCamera();
        var c = cam.center, e = cam.eye, u = cam.up;
        function cross(a, b) {
          return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2],
                  a[0] * b[1] - a[1] * b[0]];
        }
        function unit(a) {
          var n = Math.sqrt(a[0] * a[0] + a[1] * a[1] + a[2] * a[2]) || 1;
          return [a[0] / n, a[1] / n, a[2] / n];
        }
        var toward = [c.x - e.x, c.y - e.y, c.z - e.z];
        var dist = Math.sqrt(toward[0] * toward[0] + toward[1] * toward[1] +
                             toward[2] * toward[2]);
        var look = unit(toward);
        var right = unit(cross(look, [u.x, u.y, u.z]));
        var upScreen = unit(cross(right, look));
        // Scene units per pixel at the target's depth, for the 45 degree
        // vertical field of view plotly's 3D camera uses
        var perPx = 2 * dist * Math.tan(Math.PI / 8) / frameHeight;
        var nc = [0, 1, 2].map(function(i) {
          return [c.x, c.y, c.z][i] + (dx * right[i] - dy * upScreen[i]) * perPx;
        });
        var update = {};
        update[key + '.camera'] = {
          up: u, projection: cam.projection,
          center: { x: nc[0], y: nc[1], z: nc[2] },
          eye: {
            x: nc[0] - look[0] * distance,
            y: nc[1] - look[1] * distance,
            z: nc[2] - look[2] * distance
          }
        };
        return Plotly.relayout(div, update).then(function() { return kiwiWait(300); });
      }

      // The tick values a 3D axis showed on screen, cut to at most six for
      // the export's larger labels by keeping every second (third, …) one.
      // Which of them to start from is the one that keeps the roundest
      // values: multiples of the new step (20k, 21k, … rather than 20.5k,
      // 21.5k, …), or powers of ten on a log axis. Null without values.
      function kiwiThinTicks(vals, log) {
        if (!Array.isArray(vals) || vals.length < 2) return null;
        vals = vals.slice().sort(function(a, b) { return a - b; });
        var max = 6;
        if (vals.length <= max) return vals;
        var step = Math.ceil(vals.length / max);
        var spacing = vals[1] - vals[0];
        var start = 0;
        for (var o = 0; o < step; o++) {
          var v = vals[o];
          var round = log ? Math.abs(Math.log10(v) - Math.round(Math.log10(v))) < 1e-6 :
            Math.abs(v / (step * spacing) - Math.round(v / (step * spacing))) < 1e-6;
          if (round) { start = o; break; }
        }
        return vals.filter(function(v, i) { return i >= start && (i - start) % step === 0; });
      }

      function kiwiCameraDistance(div, key) {
        var cam = div._fullLayout[key]._scene.getCamera();
        var c = cam.center, e = cam.eye;
        return Math.sqrt(Math.pow(c.x - e.x, 2) + Math.pow(c.y - e.y, 2) +
                         Math.pow(c.z - e.z, 2));
      }

      // Sets the camera's distance so that the drawn scene reaches 96% of
      // the way to the frame's edge on its tightest side. The camera only
      // moves along its line of sight: panning it to centre the drawing
      // would show the cube from another angle under perspective, so the
      // drawing stays wherever on screen it sat, off-centre or not, and the
      // crop centres it. Under perspective the zoom is not exact, so each
      // step is measured again. Anything reaching the edge of the frame may be cut
      // off there, so the distance is bracketed between the closest one known
      // to fit and the farthest one known to reach the edge: a step never
      // goes back past either, which is what keeps the search from swinging
      // between the two, and it always ends on a distance that fits.
      function kiwiZoomToFit(div, key, round, bracket) {
        bracket = bracket || { fit: Infinity, clip: 0 };
        var box = kiwiSceneContentBox(div, key);
        if (!box) return Promise.resolve(null);
        var f = box.frame;
        var fw = f.right - f.left, fh = f.bottom - f.top;
        var d = kiwiCameraDistance(div, key);
        var touches = box.left <= f.left + 1 || box.top <= f.top + 1 ||
                      box.right >= f.right - 1 || box.bottom >= f.bottom - 1;
        var target;
        if (touches) {
          bracket.clip = Math.max(bracket.clip, d);
          target = isFinite(bracket.fit) ? (d + bracket.fit) / 2 : d / 0.7;
        } else {
          bracket.fit = Math.min(bracket.fit, d);
          // Zooming scales the drawing about the frame's centre, so each
          // side may grow until it reaches its own edge
          var cx = (f.left + f.right) / 2, cy = (f.top + f.bottom) / 2;
          var reachX = Math.max(cx - box.left, box.right - cx, 1);
          var reachY = Math.max(cy - box.top, box.bottom - cy, 1);
          var zoomX = fw / 2 / reachX, zoomY = fh / 2 / reachY;
          // A drawing well off-centre sideways (the on-screen camera clears
          // the legend that way) runs out of width long before height. The
          // projection scales with the frame's height alone, so a wider
          // canvas leaves the drawing as it is and only adds room beside
          // it: widen it until the width no longer limits the zoom, within
          // what the WebGL canvas can take. The crop drops the extra width.
          if (zoomX < 0.98 * zoomY) {
            var full = div._fullLayout;
            bracket.maxWidth = bracket.maxWidth || Math.round(1.6 * full.width);
            var width = Math.min(bracket.maxWidth,
                                 Math.ceil(full.width + 2 * reachX * zoomY - fw));
            if (width > full.width + 1) {
              div.style.width = width + 'px';
              return Plotly.relayout(div, { width: width }).then(function() {
                return kiwiWait(300);
              }).then(function() {
                return kiwiZoomToFit(div, key, round + 1, bracket);
              });
            }
          }
          var zoom = 0.96 * Math.min(zoomX, zoomY);
          target = Math.max(d / zoom, (d + bracket.clip) / 2);
          var settled = Math.abs(target / d - 1) < 0.02;
          if (settled || round >= 10) return Promise.resolve(box);
        }
        if (round >= 10) {
          // Out of steps on a distance that reaches the edge: go back to the
          // closest one that fitted, or well clear of this one
          var safe = isFinite(bracket.fit) ? bracket.fit : d / 0.5;
          return kiwiMoveCamera(div, key, safe, 0, 0, fh).then(function() {
            return kiwiSceneContentBox(div, key);
          });
        }
        return kiwiMoveCamera(div, key, target, 0, 0, fh).then(function() {
          return kiwiZoomToFit(div, key, round + 1, bracket);
        });
      }

      // The cubic spectrum's export. The legend gets a gutter of its own at
      // the right of the canvas, the axis labels are moved clear of each
      // other, the camera is zoomed to fill what is left, and the legend is
      // then pulled in beside the drawn scene, top-aligned with it. Resolves
      // to the scene's content box (kiwiSceneContentBox).
      function kiwiFitCubic(div) {
        var key = (div._fullLayout._subplots.gl3d || [])[0];
        if (!key) return Promise.resolve(null);
        var hasLegend = div._fullLayout.showlegend !== false &&
                        !!div.querySelector('.infolayer .legend');
        var pad = kiwiLegendSafetyPad(div);
        // The legend, the gap before it, and room for kiwiFitLegendClip, on
        // top of any gutter the side tables hold already
        var gutter = hasLegend ? Math.ceil(kiwiLegendWidth(div) + 3 * pad) : 0;
        // TRIAL: the axis key goes in the same column, below the legend
        var axisKey = kiwiAxisKey(div);
        if (axisKey && axisKey.node && !kiwiHasSideTables(div._fullLayout))
          gutter = Math.max(gutter,
            Math.ceil(axisKey.node.getBoundingClientRect().width + 3 * pad));
        var start = gutter > 0 ?
          Plotly.relayout(div, {
            'margin.r': ((div._fullLayout.margin && div._fullLayout.margin.r) || 0) + gutter
          }).then(function() { return kiwiWait(300); }) :
          Promise.resolve();
        return start.then(function() {
          return kiwiSeparateSceneLabels(div, key);
        }).then(function() {
          return kiwiZoomToFit(div, key, 0);
        }).then(function(box) {
          // The projection of the axes shifts a little as the camera moves,
          // so the labels are checked again at the final view, and the fit
          // redone if any had to move - a few times over, as each fit can
          // bring two labels together again where the axes meet.
          function settle(box, round) {
            return kiwiSeparateSceneLabels(div, key).then(function(moved) {
              if (!moved || round >= 3) return box;
              return kiwiZoomToFit(div, key, 0).then(function(next) {
                return settle(next, round + 1);
              });
            });
          }
          return settle(box, 0);
        }).then(function(box) {
          if (!box || !hasLegend) return box;
          var size = div._fullLayout._size;
          return Plotly.relayout(div, {
            'legend.x': (box.right + pad - size.l) / size.w,
            'legend.xanchor': 'left',
            'legend.y': 1 - (box.top - size.t) / size.h,
            'legend.yanchor': 'top'
          }).then(function() { return box; });
        });
      }

      // TRIAL: puts the axis key beside the drawn scene, below the legend
      // and the side tables (or top-aligned with the scene without either)
      function kiwiPlaceAxisKey(div, box, pad) {
        var key = kiwiAxisKey(div);
        if (!box || !key) return Promise.resolve();
        var page = div.getBoundingClientRect();
        var top = box.top;
        var nodes = [div.querySelector('.infolayer .legend .scrollbox')];
        var anns = div._fullLayout.annotations || [];
        Array.prototype.forEach.call(
          div.querySelectorAll('.infolayer g.annotation[data-index]'),
          function(node) {
            if (kiwiIsSideTable(anns[+node.getAttribute('data-index')])) nodes.push(node);
          });
        nodes.forEach(function(node) {
          if (!node) return;
          var b = node.getBoundingClientRect();
          if (b.width && b.height) top = Math.max(top, b.bottom - page.top + 2 * pad);
        });
        var size = div._fullLayout._size;
        var update = {};
        update['annotations[' + key.index + '].x'] = (box.right + pad - size.l) / size.w;
        update['annotations[' + key.index + '].xanchor'] = 'left';
        update['annotations[' + key.index + '].y'] = 1 - (top - size.t) / size.h;
        update['annotations[' + key.index + '].yanchor'] = 'top';
        return Plotly.relayout(div, update);
      }

      // The side tables of the cubic spectrum are anchored at the right edge
      // of the plot area, in the gutter the export keeps for them. The fitted
      // cube rarely reaches that edge, so the tables are moved in to start
      // their own gap past the drawn scene, top-aligned with it where they
      // still fit the canvas that way.
      function kiwiPlaceSideTables(div, box) {
        var full = div._fullLayout;
        if (!box || !kiwiHasSideTables(full)) return Promise.resolve();
        var size = full._size;
        var x = Math.min(1, (box.right - size.l) / size.w);
        var extent = 0;
        (full.shapes || []).forEach(function(s) {
          if (kiwiIsSideTable(s) && s.ysizemode === 'pixel')
            extent = Math.max(extent, -Math.min(s.y0, s.y1));
        });
        var y = box.top + extent + 8 <= full.height ?
          Math.min(1, 1 - (box.top - size.t) / size.h) : 1;
        var update = {};
        (full.annotations || []).forEach(function(a, i) {
          if (!kiwiIsSideTable(a)) return;
          update['annotations[' + i + '].x'] = x;
          update['annotations[' + i + '].y'] = y;
        });
        (full.shapes || []).forEach(function(s, i) {
          if (!kiwiIsSideTable(s)) return;
          update['shapes[' + i + '].xanchor'] = x;
          update['shapes[' + i + '].yanchor'] = y;
        });
        return Plotly.relayout(div, update);
      }

      // The part of the canvas to keep: the drawn scene, the legend and the
      // side tables, with `pad` pixels all round, in the div's own pixels.
      function kiwiCubicCrop(div, box, pad) {
        var W = div._fullLayout.width, H = div._fullLayout.height;
        if (!box) return { x: 0, y: 0, w: W, h: H };
        var l = box.left, t = box.top, r = box.right, b = box.bottom;
        var page = div.getBoundingClientRect();
        function include(node) {
          var nb = node.getBoundingClientRect();
          if (!nb.width || !nb.height) return;
          l = Math.min(l, nb.left - page.left);
          t = Math.min(t, nb.top - page.top);
          r = Math.max(r, nb.right - page.left);
          b = Math.max(b, nb.bottom - page.top);
        }
        var legend = div._fullLayout.showlegend !== false &&
                     div.querySelector('.infolayer .legend .scrollbox');
        if (legend) include(legend);
        var annotations = div._fullLayout.annotations || [];
        Array.prototype.forEach.call(
          div.querySelectorAll('.infolayer g.annotation[data-index]'),
          function(node) {
            var ann = annotations[+node.getAttribute('data-index')];
            if (kiwiIsSideTable(ann) || (ann && ann.name === 'kiwims-axis-key'))
              include(node);
          });
        var x = Math.max(0, Math.floor(l - pad));
        var y = Math.max(0, Math.floor(t - pad));
        return {
          x: x, y: y,
          w: Math.min(W, Math.ceil(r + pad)) - x,
          h: Math.min(H, Math.ceil(b + pad)) - y
        };
      }

      // Cuts the serialised figure down to `crop` by moving its viewBox. The
      // 3D scene sits in it as an image placed in absolute pixels, so it is
      // cut along with everything else.
      function kiwiCropSVG(svg, crop) {
        var doc = new DOMParser().parseFromString(svg, 'image/svg+xml');
        var root = doc.documentElement;
        if (!root || root.nodeName !== 'svg') return svg;
        root.setAttribute('viewBox', [crop.x, crop.y, crop.w, crop.h].join(' '));
        root.setAttribute('width', crop.w);
        root.setAttribute('height', crop.h);
        return new XMLSerializer().serializeToString(doc);
      }

      // Plotly.downloadImage does NOT serialise the plot it is handed: it
      // clones the figure into a fresh element, re-plots it from layout/data and
      // serialises the clone. Anything written into the rendered SVG - the
      // enlarged legend key symbols, the widened legend clip - is on the
      // original node and is simply thrown away, which is why those fixes kept
      // looking correct on screen and kept coming out wrong in the file.
      // Snapshot.toSVG serialises the node it is given, so this hands it the
      // node that was actually measured and adjusted. It bakes any WebGL canvas
      // into the SVG as a raster image on the way, so 3D scenes survive too.
      function kiwiSaveImage(div, format, width, height, scale, filename, crop) {
        var svg = Plotly.Snapshot.toSVG(div, format, 1);
        if (crop) svg = kiwiCropSVG(svg, crop);
        if (format === 'svg') {
          kiwiSaveBlob(new Blob([svg], { type: 'image/svg+xml' }), filename + '.svg');
          return Promise.resolve();
        }
        return Plotly.Snapshot.svgToImg({
          format: format, width: width, height: height, scale: scale,
          svg: svg, canvas: document.createElement('canvas'), promise: true
        }).then(function(url) {
          // An export at print resolution runs to tens of megabytes, past what
          // a browser will follow as a data: URL, so it goes out as a blob.
          var parts = url.split(',');
          var bytes = atob(parts[1]);
          var buf = new Uint8Array(bytes.length);
          for (var i = 0; i < bytes.length; i++) buf[i] = bytes.charCodeAt(i);
          kiwiSaveBlob(new Blob([buf], { type: 'image/' + format }), filename + '.' + format);
        });
      }

      function kiwiSaveBlob(blob, name) {
        var url = URL.createObjectURL(blob);
        var a = document.createElement('a');
        a.href = url;
        a.download = name;
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        setTimeout(function() { URL.revokeObjectURL(url); }, 10000);
      }

      Shiny.addCustomMessageHandler('downloadPlot', function(msg) {
        var qualityMap = {
          low:    { width: 1280, height: 720,  scale: 1 },
          normal: { width: 1920, height: 1080, scale: 2 },
          high:   { width: 2560, height: 1440, scale: 4 }
        };
        var q = qualityMap[msg.quality] || qualityMap.normal;
        // Font sizes are absolute px on a logical canvas whose width is set by
        // the Quality setting, so an unadjusted size covers a bigger share of
        // the small canvas than of the large one - Quality was silently
        // changing how large the labels read. Normalise against the
        // normal-quality canvas so Label Size means the same thing at every
        // quality; normal is the reference, so it renders exactly as before.
        var qualityFontScale = q.width / 1920;
        // Every level doubled: the old ladder read far too small in an
        // exported figure, where the plot is viewed at print size rather than
        // in a card. The old top level (2.0) is now the second step down.
        var contextLevel = { small: 1.5, normal: 2.0, large: 3.0, xlarge: 4.0 }[msg.context] || 2.0;
        var contextScale = contextLevel * qualityFontScale;
        // Markers, lines, outlines and error bars grow with the labels, but
        // by the square root of the step: at the same factor a large label
        // size drew bloated markers and heavy curves that crowded the data,
        // while held fixed they read hairline beside large text. Normal is
        // the anchor, so it renders exactly as before.
        var geomScale = 2.0 * Math.sqrt(contextLevel / 2.0) * qualityFontScale;
        // Lines (curves, connectors, error bars, guides) on a steeper curve,
        // nearly that of the text: most start as 1 px hairlines, and on the
        // square root they grew too little to see beside the text.
        var lineScale = 2.0 * Math.pow(contextLevel / 2.0, 0.8) * qualityFontScale;
        // Line widths keep one decimal rather than rounding to whole pixels:
        // the spectrum's dotted connectors (1) and its peak leader lines (1.5)
        // are deliberately different weights, and integer rounding collapses
        // them onto each other at some scales.
        function roundW(v) { return Math.round(v * 10) / 10; }
        var fig = JSON.parse(JSON.stringify(msg.json));
        // The image is drawn from the SVG in isolation, where none of the web
        // fonts the page loads are available - the app loads Open Sans, the
        // first family in plotly's default list - so the browser falls back
        // to the next one, Verdana, which runs some 16% wider. Everything was
        // measured in the page's font and drawn in the wider one: the end of
        // a long legend entry ran off the canvas however much room had been
        // left for it. Dropping the page's web fonts from every family list
        // makes the export measure in the font it will be drawn in.
        var webFonts = {};
        if (document.fonts && document.fonts.forEach)
          document.fonts.forEach(function(face) {
            webFonts[String(face.family).replace(/['\"]/g, '').trim().toLowerCase()] = true;
          });
        function localFamily(family) {
          var kept = String(family).split(',').filter(function(name) {
            return !webFonts[name.replace(/['\"]/g, '').trim().toLowerCase()];
          });
          return kept.length ? kept.join(',').trim() : 'verdana, arial, sans-serif';
        }
        fig.layout.font = fig.layout.font || {};
        fig.layout.font.family = fig.layout.font.family ||
          '\"Open Sans\", verdana, arial, sans-serif';
        (function localFonts(obj) {
          if (!obj || typeof obj !== 'object') return;
          if (typeof obj.family === 'string') obj.family = localFamily(obj.family);
          Object.values(obj).forEach(localFonts);
        })({ layout: fig.layout, data: fig.data });
        if (_kiwiPendingZoomRange) {
          Object.keys(_kiwiPendingZoomRange).forEach(function(axisKey) {
            if (!fig.layout[axisKey]) return;
            fig.layout[axisKey] = Object.assign({}, fig.layout[axisKey], {
              autorange: false,
              range: _kiwiPendingZoomRange[axisKey]
            });
          });
          _kiwiPendingZoomRange = null;
        }
        // The camera goes into the export exactly as it was on screen,
        // including the sideways nudge that clears the cubic spectrum's
        // legend there (camera.center.x, spectrum_legend_camera_x in R).
        // Under perspective any change to where the camera stands - taking
        // that nudge out, or panning to centre the drawing - shows the cube
        // from a different angle than the one on screen. kiwiFitCubic only
        // moves the camera along its line of sight, and the crop centres.
        var pendingTicks = _kiwiPendingTicks || {};
        _kiwiPendingTicks = null;
        if (_kiwiPendingCamera) {
          Object.keys(_kiwiPendingCamera).forEach(function(sceneKey) {
            if (!fig.layout[sceneKey]) return;
            fig.layout[sceneKey].camera = _kiwiPendingCamera[sceneKey];
          });
          _kiwiPendingCamera = null;
        }
        // Every plot builder draws on a transparent background so the card
        // shows through in the app. An empty string means the export keeps
        // that; otherwise the transparency switch is off and this is the solid
        // colour that goes with the chosen theme. 3D scenes are covered too -
        // their axes set showbackground false, so the paper is what shows.
        if (msg.background) {
          fig.layout.paper_bgcolor = msg.background;
          fig.layout.plot_bgcolor = msg.background;
        }
        // Snapshot the 3D scene axis fonts before the generic walk below
        // scales every size in the layout, so the scene sizes can be set from
        // the figure's own values instead of being unwound back out of an
        // already-scaled number.
        var sceneAxes = [];
        // TRIAL (KIWIMS_AXIS_TITLES=annot): axis titles drawn as scene
        // annotations, sized below like the plotly-drawn titles
        var sceneTitles = [];
        Object.keys(fig.layout).forEach(function(key) {
          if (!/^scene[0-9]*$/.test(key)) return;
          ((fig.layout[key] && fig.layout[key].annotations) || []).forEach(function(anno) {
            if (anno.name !== 'kiwims-axis-title') return;
            sceneTitles.push({
              anno: anno,
              size: (anno.font && anno.font.size) || 14,
              xshift: anno.xshift || 0,
              yshift: anno.yshift || 0
            });
          });
          ['xaxis', 'yaxis', 'zaxis'].forEach(function(ax) {
            var axis = fig.layout[key] && fig.layout[key][ax];
            if (!axis) return;
            sceneAxes.push({
              axis: axis,
              screenTicks: pendingTicks[key] && pendingTicks[key][ax],
              tick: axis.tickfont && axis.tickfont.size,
              title: (axis.titlefont && axis.titlefont.size) ||
                     (axis.title && axis.title.font && axis.title.font.size)
            });
          });
        });
        if (contextScale !== 1.0) {
          (function scaleFonts(obj) {
            if (!obj || typeof obj !== 'object') return;
            if (typeof obj.size === 'number') obj.size = Math.round(obj.size * contextScale);
            Object.values(obj).forEach(scaleFonts);
          })(fig.layout);
          // A size or width is a number, or one per point (I() in R)
          function scaleVal(v, f, round) {
            if (typeof v === 'number') return round(v * f);
            if (Array.isArray(v))
              return v.map(function(x) { return typeof x === 'number' ? round(x * f) : x; });
            return v;
          }
          fig.data.forEach(function(trace) {
            var mode = typeof trace.mode === 'string' ? trace.mode : '';
            var scatter = !trace.type || /^scatter/.test(trace.type);
            // Plotly's defaults (marker 6, line 2) carry no number to scale,
            // so a trace left on them stayed at its on-screen size while every
            // label around it grew - the single-sample spectrum's line, a
            // plotly-R trace without a marker size. Fill them in first.
            if (scatter && mode.indexOf('markers') !== -1) {
              trace.marker = trace.marker || {};
              if (trace.marker.size === undefined) trace.marker.size = 6;
            }
            if (scatter && mode.indexOf('lines') !== -1) {
              trace.line = trace.line || {};
              if (typeof trace.line.width !== 'number') trace.line.width = 2;
            }
            if (trace.marker)
              trace.marker.size = scaleVal(trace.marker.size, geomScale, Math.round);
            if (trace.line)
              trace.line.width = scaleVal(trace.line.width, lineScale, roundW);
            // Marker outlines are nested one level deeper than marker.size, so
            // they were missed as well.
            if (trace.marker && trace.marker.line)
              trace.marker.line.width = scaleVal(trace.marker.line.width, geomScale, roundW);
            ['error_x', 'error_y'].forEach(function(key) {
              var err = trace[key];
              if (!err || err.visible === false) return;
              err.thickness = (typeof err.thickness === 'number' ? err.thickness : 2) * lineScale;
              err.width = (typeof err.width === 'number' ? err.width : 4) * geomScale;
            });
            ['textfont', 'outsidetextfont', 'insidetextfont'].forEach(function(key) {
              if (trace[key] && typeof trace[key].size === 'number')
                trace[key].size = Math.round(trace[key].size * contextScale);
            });
            if (trace.legendgrouptitle && trace.legendgrouptitle.font &&
                typeof trace.legendgrouptitle.font.size === 'number')
              trace.legendgrouptitle.font.size = Math.round(trace.legendgrouptitle.font.size * contextScale);
            if (trace.colorbar) {
              if (trace.colorbar.title && trace.colorbar.title.font &&
                  typeof trace.colorbar.title.font.size === 'number')
                trace.colorbar.title.font.size = Math.round(trace.colorbar.title.font.size * contextScale);
              if (trace.colorbar.tickfont && typeof trace.colorbar.tickfont.size === 'number')
                trace.colorbar.tickfont.size = Math.round(trace.colorbar.tickfont.size * contextScale);
            }
          });
          if (fig.layout.margin && typeof fig.layout.margin === 'object') {
            ['l', 'r', 't', 'b', 'pad'].forEach(function(side) {
              if (typeof fig.layout.margin[side] === 'number')
                fig.layout.margin[side] = Math.round(fig.layout.margin[side] * contextScale);
            });
          }
          // Shapes carry a `width`, not a `size`, so the font walk above never
          // reached them: the single spectrum draws its mass-difference
          // connectors and its peak leader lines as layout shapes, and they
          // stayed hairline while their labels grew. arrowsize is deliberately
          // left alone - it is a multiplier on arrowwidth, so scaling both
          // would grow the arrowhead quadratically.
          (fig.layout.shapes || []).forEach(function(shape) {
            // Plotly's default shape outline is 2 px
            shape.line = shape.line || {};
            if (typeof shape.line.width !== 'number') shape.line.width = 2;
            // A side-table rule divides text, so it goes with the text
            shape.line.width = roundW(shape.line.width *
              (kiwiIsSideTable(shape) ? contextScale : lineScale));
            ['arrowwidth', 'standoff'].forEach(function(key) {
              if (typeof shape[key] === 'number')
                shape[key] = roundW(shape[key] * contextScale);
            });
            // A shape sized in pixels (the grid of the spectrum's side tables)
            // is placed like an annotation's xshift/yshift - a pixel offset
            // from its anchor - so it has to grow by the same factor. Left
            // alone, the table lines stayed at their on-screen size in the
            // top corner while the text they divide grew away from them.
            if (shape.xsizemode === 'pixel')
              ['x0', 'x1'].forEach(function(key) {
                if (typeof shape[key] === 'number')
                  shape[key] = Math.round(shape[key] * contextScale);
              });
            if (shape.ysizemode === 'pixel')
              ['y0', 'y1'].forEach(function(key) {
                if (typeof shape[key] === 'number')
                  shape[key] = Math.round(shape[key] * contextScale);
              });
          });
          // xshift/yshift are the pixel gaps that hold a label clear of what it
          // labels - the mass-difference text sitting above its connector, for
          // one - so they have to grow with the text or it lands back on it.
          (fig.layout.annotations || []).forEach(function(anno) {
            ['arrowwidth', 'standoff', 'xshift', 'yshift'].forEach(function(key) {
              if (typeof anno[key] === 'number')
                anno[key] = Math.round(anno[key] * contextScale);
            });
          });
        }
        var isCubicSpectra = fig.data.some(function(t) { return t.type === 'scatter3d'; });
        // 3D scene labels get their own, much shallower ladder rather than the
        // 2D contextScale above. Two things make the same pixel size read far
        // bigger inside a scene: Plotly puts a scene axis title at a fixed
        // offset that does NOT grow with its tick labels, so scaling the ticks
        // up walks them straight over the title; and the scene only gets the
        // slice of the canvas the legend leaves it, so it is drawn much
        // smaller than the figure it sits in. These factors are relative to
        // the figure's own sizes, not multiplied onto contextScale.
        var scene3DScale = ({ small: 1.0, normal: 1.25, large: 1.5, xlarge: 1.75 }[msg.context] || 1.25)
          * qualityFontScale;
        if (isCubicSpectra) {
          sceneAxes.forEach(function(rec) {
            var axis = rec.axis;
            var scale = scene3DScale;
            // The cubic spectrum's sample axis is a category axis carrying one
            // tick per sample, all packed along a single receding edge, so its
            // labels crowd long before the numeric mass and intensity ticks do.
            // multiple_spectra() only turns these labels on by itself up to 8
            // samples — past that they already fill the axis at their
            // on-screen size, so hold them there rather than letting the
            // label-size setting push them into one another.
            var ticks = Array.isArray(axis.tickvals) ? axis.tickvals.length : 0;
            if (axis.type === 'category' && ticks > 0) {
              // Quality-normalised like scene3DScale: the ceiling is a share
              // of the axis, not a pixel count, so it moves with the canvas.
              scale = Math.min(scale, Math.max(1.0, 8 / ticks) * qualityFontScale);
            }
            if (typeof rec.tick === 'number')
              axis.tickfont.size = Math.max(1, Math.round(rec.tick * scale));
            // plotly.js draws a 3D tick label at its font size squared over
            // 12 (gl-axes3d builds the glyphs at fontSize / 12 and scales them
            // by the font size once more) but an axis title at its plain
            // size. At the 12 px of the screen the two agree; scaled by the
            // same factor the ticks grew with its square and the titles
            // only with the factor, ending up half the size of their ticks
            // and less. So the title gets the square too, which keeps it to
            // its drawn ticks as it is on screen.
            if (typeof rec.title === 'number') {
              var tickFactor = typeof rec.tick === 'number' && rec.tick > 0 ?
                axis.tickfont.size / rec.tick : scale;
              var titleSize = Math.max(1, Math.round(rec.title * tickFactor * tickFactor));
              if (axis.titlefont) axis.titlefont.size = titleSize;
              if (axis.title && axis.title.font) axis.title.font.size = titleSize;
            }
            // Thin the numeric axes out as well: at the export's label sizes
            // the on-screen spacing (20k / 20.5k / 21k … on the mass axis)
            // runs together along the receding edge. The values kept are
            // the ones shown on screen (kiwiThinTicks); without them,
            // plotly is left to pick about five.
            var thinned = kiwiThinTicks(rec.screenTicks, axis.type === 'log');
            if (thinned) {
              axis.tickmode = 'array';
              axis.tickvals = thinned;
              delete axis.nticks;
              delete axis.dtick;
              delete axis.tick0;
            } else if (axis.type !== 'category' && axis.tickmode !== 'array' &&
                       typeof axis.nticks !== 'number') {
              axis.nticks = 5;
            }
          });
          // TRIAL: annotation titles stand to the drawn ticks as the
          // plotly-drawn titles above do (the square of the tick factor),
          // and so does their pixel offset from the axis
          var noteFactor = scene3DScale * scene3DScale;
          sceneTitles.forEach(function(rec) {
            rec.anno.font = Object.assign({}, rec.anno.font,
              { size: Math.max(1, Math.round(rec.size * noteFactor)) });
            rec.anno.xshift = Math.round(rec.xshift * noteFactor);
            rec.anno.yshift = Math.round(rec.yshift * noteFactor);
          });
          // How much of the scene's box the projected cube fills depends on
          // the camera, so no fixed margin fits: Plotly's defaults left the
          // spectrum floating in empty space, or its edge labels clipped
          // mid-glyph once they were scaled up. kiwiFitCubic zooms the
          // camera to the scene's box and the image is cropped to what was
          // drawn, so the scene gets the whole canvas here - including the
          // margins plotly's R package fills in by default. Nor may plotly
          // grow them itself: moving a legend taller than the canvas made it
          // push the bottom margin out, which shrank the scene after it had
          // been fitted.
          // The exception is the side tables' gutter (add_side_tables() in
          // R, 'Show All' with metrics or parameters on): they live in
          // margin.r, already scaled with their text above, and the canvas
          // grows by it below. The scene then has the plot area to itself,
          // without the on-screen domain that kept it clear of the tables.
          // The tables were scaled with the 2D labels above, which drew them
          // large beside the scene's much smaller axis labels. Bring them,
          // their grid and their gutter (which holds nothing else here) to
          // the scene's factor instead.
          if (kiwiHasSideTables(fig.layout) && contextScale > 0) {
            var tableScale = scene3DScale / contextScale;
            (fig.layout.annotations || []).forEach(function(anno) {
              if (!kiwiIsSideTable(anno)) return;
              if (anno.font && typeof anno.font.size === 'number')
                anno.font.size = Math.max(1, Math.round(anno.font.size * tableScale));
              ['xshift', 'yshift'].forEach(function(key) {
                if (typeof anno[key] === 'number')
                  anno[key] = Math.round(anno[key] * tableScale);
              });
            });
            (fig.layout.shapes || []).forEach(function(shape) {
              if (!kiwiIsSideTable(shape)) return;
              if (shape.line && typeof shape.line.width === 'number')
                shape.line.width = roundW(shape.line.width * tableScale);
              ['x0', 'x1', 'y0', 'y1'].forEach(function(key) {
                if (typeof shape[key] === 'number')
                  shape[key] = Math.round(shape[key] * tableScale);
              });
            });
            if (fig.layout.margin && typeof fig.layout.margin.r === 'number')
              fig.layout.margin.r = Math.round(fig.layout.margin.r * tableScale);
          }
          var tableGutter = kiwiHasSideTables(fig.layout) ?
            ((fig.layout.margin && fig.layout.margin.r) || 0) : 0;
          fig.layout.margin = { l: 0, r: tableGutter, t: 0, b: 0, pad: 0, autoexpand: false };
          if (tableGutter > 0) {
            Object.keys(fig.layout).forEach(function(key) {
              if (/^scene[0-9]*$/.test(key) && fig.layout[key])
                fig.layout[key].domain = { x: [0, 1], y: [0, 1] };
            });
          }
          // The scene reaches the file as a raster of its WebGL canvas, which
          // is drawn at the screen's pixel ratio - upscaled, and soft, in an
          // export at twice that. Draw it at the export's own scale instead,
          // capped where the canvas grows past what WebGL reliably allocates.
          fig.config = Object.assign({}, fig.config, {
            plotGlPixelRatio: Math.max(window.devicePixelRatio || 1, Math.min(q.scale, 2))
          });
        }

        // Plotly hard-clamps a legend key symbol to 16px whatever the trace's
        // marker size is - legend/style.js does
        //   y('marker.size', mean, [2, 16], 12)
        // and that helper clamps to the range on both branches of itemsizing,
        // so there is no figure-level setting that makes the symbols follow
        // the label size. They get rescaled in the rendered SVG instead (see
        // kiwiScaleLegendSymbols, and kiwiSaveImage for why that rescaling now
        // survives into the file). What has to happen here, before the legend
        // is laid out, is reserving the wider horizontal slot they will need.
        var legendSymbolScale = 1;
        if (fig.layout.showlegend !== false) {
          var legend = fig.layout.legend = fig.layout.legend || {};
          var legendFont = (legend.font && legend.font.size) ||
                           (fig.layout.font && fig.layout.font.size) || 12;
          var LEGEND_MARKER_MAX = 16;
          // On screen a key symbol and its label are the same size. The key
          // stands for the markers in the plot, so past normal it grows the
          // way they do (geomScale), more slowly than its label.
          legendSymbolScale = Math.max(
            1, legendFont / LEGEND_MARKER_MAX * geomScale / contextScale);
          // 2.2x rather than a snug fit: the symbol is drawn centred in this
          // slot, so the slack is what keeps an enlarged key clear of the text
          // beside it.
          if (typeof legend.itemwidth !== 'number')
            legend.itemwidth = Math.max(
              30, Math.round(LEGEND_MARKER_MAX * legendSymbolScale * 2.2));
        }
        // The spectrum's side tables live in margin.r, which grew with the
        // labels above - at the larger label sizes to well over half the
        // canvas, leaving the spectrum a sliver. Append that gutter to the
        // canvas instead, the way kiwiFitLegend does for a legend, so the plot
        // keeps the size it has without tables.
        var exportWidth = q.width, exportHeight = q.height;
        if (kiwiHasSideTables(fig.layout))
          exportWidth += (fig.layout.margin && fig.layout.margin.r) || 0;
        document.body.style.cursor = 'progress';
        var div = document.createElement('div');
        div.style.width  = exportWidth + 'px';
        div.style.height = q.height + 'px';
        if (isCubicSpectra) {
          // WebGL (scatter3d) requires the element to be in the visible viewport —
          // browsers skip WebGL rendering for off-screen elements, producing a blank canvas.
          // Position in-viewport but invisible to the user.
          div.style.position = 'fixed';
          div.style.top = '0';
          div.style.left = '0';
          div.style.zIndex = '99999';
          div.style.opacity = '0.001';
          div.style.pointerEvents = 'none';
        } else {
          div.className = 'plotly-dl-offscreen';
        }
        document.body.appendChild(div);
        var outScale = msg.format === 'svg' ? 1 : q.scale;
        Plotly.newPlot(div, fig.data, fig.layout, fig.config || {}).then(function() {
          // For WebGL/3D, wait for the GPU to finish rendering before screenshotting.
          return new Promise(function(resolve) { setTimeout(resolve, isCubicSpectra ? 800 : 0); });
        }).then(function() {
          if (isCubicSpectra) {
            var sceneBox;
            // Tables taller than the canvas grow it first, so the scene is
            // fitted to the final height
            return kiwiFitSideTables(div, q.height).then(function() {
              return kiwiFitCubic(div);
            }).then(function(box) {
              sceneBox = box;
              return kiwiPlaceSideTables(div, box);
            }).then(function() {
              return kiwiPlaceAxisKey(div, sceneBox, kiwiLegendSafetyPad(div));
            }).then(function() {
              kiwiScaleLegendSymbols(div, legendSymbolScale);
              kiwiFitLegendClip(div);
              // A margin of 3% of the canvas height all round what was drawn
              var crop = kiwiCubicCrop(div, sceneBox, Math.round(0.03 * q.height));
              return kiwiSaveImage(
                div, msg.format, crop.w, crop.h, outScale, msg.filename, crop);
            });
          }
          return kiwiFitPaper(div).then(function() {
            return kiwiFitSideTables(div, q.height);
          }).then(function(tablesHeight) {
            return kiwiFitLegendHeight(div, tablesHeight);
          }).then(function(finalHeight) {
            exportHeight = finalHeight;
            return kiwiFitLegend(div, exportWidth);
          }).then(function(finalWidth) {
            kiwiScaleLegendSymbols(div, legendSymbolScale);
            // After the symbols, so the clip is fitted to the final contents.
            kiwiFitLegendClip(div);
            return kiwiSaveImage(
              div, msg.format, finalWidth, exportHeight, outScale, msg.filename);
          });
        }).catch(function(err) {
          // Without this a failed export leaves the busy cursor up for good and
          // the offscreen figure attached to the page, with nothing said.
          console.error('KiwiMS plot export failed:', err);
        }).then(function() {
          // Gives the WebGL contexts back (static/js/webgl.js)
          Plotly.purge(div);
          if (div.parentNode) document.body.removeChild(div);
          document.body.style.cursor = '';
        });
      });

      // Reads the plot's current on-screen view out of the live Plotly node so
      // the export can reproduce it.
      //
      // Timing matters here. bslib::popover() keeps its content in a
      // <template> and Bootstrap instantiates it into a popover attached to
      // document.body, so by the time an export button is clicked that button
      // is no longer inside the card and closest('.card') finds nothing. (Same
      // reason applyExportState() has to re-run on shown.bs.popover and search
      // for its buttons by id across the whole document.) The trigger IS still
      // in the card while the popover is opening, so that is when the view
      // gets captured; the click is only a fallback for a button reached some
      // other way.
      function kiwiCaptureView(fromEl) {
        var card = fromEl && fromEl.closest && fromEl.closest('.card');
        var gd = card && card.querySelector('.js-plotly-plot');
        if (!gd || !gd._fullLayout) return false;

        // 2D: a box zoom or pan leaves the axis on a fixed range.
        var ranges = {};
        Object.keys(gd._fullLayout).forEach(function(key) {
          if (!/^[xy]axis[0-9]*$/.test(key)) return;
          var axis = gd._fullLayout[key];
          if (axis && axis.autorange === false && Array.isArray(axis.range)) {
            ranges[key] = axis.range.slice();
          }
        });

        // 3D (the cubic spectrum): dragging rotates and scroll-zooms the scene
        // camera - the axis ranges never move, so the 2D branch above sees
        // nothing to carry over. getCamera() is the live value; _fullLayout
        // .camera only holds what the plot was last laid out with.
        var cameras = {};
        Object.keys(gd._fullLayout).forEach(function(key) {
          if (!/^scene[0-9]*$/.test(key)) return;
          var sc = gd._fullLayout[key];
          if (!sc) return;
          var cam = (sc._scene && sc._scene.getCamera && sc._scene.getCamera()) ||
                    (gd.layout && gd.layout[key] && gd.layout[key].camera) ||
                    sc.camera;
          if (cam) cameras[key] = JSON.parse(JSON.stringify(cam));
        });

        // The tick values the scene's numeric axes drew, read off the gl
        // axes: their positions are in the scene's scaled units (dataScale),
        // and on a log axis in log10 of the value.
        var ticks = {};
        Object.keys(gd._fullLayout).forEach(function(key) {
          if (!/^scene[0-9]*$/.test(key)) return;
          var sc = gd._fullLayout[key];
          var scene = sc && sc._scene;
          var drawn = scene && scene.glplot && scene.glplot.axes && scene.glplot.axes.ticks;
          if (!drawn || !scene.dataScale) return;
          ['xaxis', 'yaxis', 'zaxis'].forEach(function(ax, i) {
            var axis = sc[ax];
            if (!axis || axis.type === 'category' || axis.type === 'date' ||
                axis.tickmode === 'array' || !Array.isArray(drawn[i])) return;
            var vals = drawn[i].map(function(t) {
              var v = t.x / scene.dataScale[i];
              if (axis.type === 'log') v = Math.pow(10, v);
              return +v.toPrecision(12);
            });
            if (vals.length < 2) return;
            ticks[key] = ticks[key] || {};
            ticks[key][ax] = vals;
          });
        });

        _kiwiPendingZoomRange = Object.keys(ranges).length ? ranges : null;
        _kiwiPendingCamera = Object.keys(cameras).length ? cameras : null;
        _kiwiPendingTicks = Object.keys(ticks).length ? ticks : null;

        // Traces hidden or isolated in the legend (click, double-click). The
        // export is rebuilt in R, which never sees those clicks, so every
        // trace's visibility goes to the server, keyed by the plot's output
        // id; setup_plot_dl() applies it to the export, HTML included.
        if (gd.id && Array.isArray(gd.data) && window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('kiwims_export_traces', JSON.stringify({
            plot: gd.id,
            traces: gd.data.map(function(t) {
              return {
                type: String(t.type || 'scatter'),
                name: t.name == null ? '' : String(t.name),
                legendgroup: t.legendgroup == null ? '' : String(t.legendgroup),
                visible: t.visible === undefined ? 'true' : String(t.visible)
              };
            })
          }), { priority: 'event' });
        }
        return true;
      }

      // Opening any popover on a plot card re-reads that card's view, which
      // also drops whatever a previous card left behind.
      $(document).on('shown.bs.popover', function(e) {
        if (e && e.target) kiwiCaptureView(e.target);
      });

      // Set loading cursor immediately on plot export button click.
      $(document).on('click', '.plot-dl-buttons button, .plot-dl-buttons a', function() {
        document.body.style.cursor = 'progress';
        // Only overwrites when the button can still see its card; otherwise the
        // capture taken as the popover opened is the one that stands.
        kiwiCaptureView(this);
      });
      $(window).on('focus', function() {
        if (document.body.style.cursor === 'progress')
          setTimeout(function() { document.body.style.cursor = ''; }, 300);
      });
    "
    )),
    shiny$tags$script(shiny$HTML(
      "
      var _exportStates = {};
      Shiny.addCustomMessageHandler('setExportState', function(msg) {
        _exportStates[msg.prefix] = msg.enabled;
        applyExportState(msg.prefix);
      });
      function applyExportState(prefix) {
        var btns = $('[id$=\"_' + prefix + '_html\"],[id$=\"_' + prefix + '_png\"],[id$=\"_' + prefix + '_svg\"]');
        if (_exportStates[prefix] === false) {
          btns.prop('disabled', true).addClass('disabled').css('pointer-events', 'none').css('opacity', '0.5');
        } else {
          btns.prop('disabled', false).removeClass('disabled').css('pointer-events', '').css('opacity', '');
        }
      }
      $(document).on('shown.bs.popover', function() {
        Object.keys(_exportStates).forEach(applyExportState);
      });
    "
    )),
    # Hover hints written into HTML strings (table cells, value cards) carry
    # a title attribute. Marked with data-bs-toggle="tooltip" they get the same
    # Bootstrap tooltip as every bslib::tooltip() instead of the browser's own.
    # Delegated, so content rendered later is covered too.
    shiny$tags$script(shiny$HTML(
      "
      document.addEventListener('DOMContentLoaded', function() {
        new bootstrap.Tooltip(document.body, {
          selector: '[data-bs-toggle=\"tooltip\"]',
          container: 'body'
        });
      });
    "
    )),
    useWaiter(),
    waiterShowOnLoad(
      html = shiny$tags$div(
        style = "text-align: center;",
        shiny$tags$img(
          src = "static/logo_animated.svg",
          width = "400px",
          height = "400px"
        ),
        shiny$tags$div(
          style = paste0(
            "font-family: monospace; font-size: 50px; color: blac",
            "k; opacity: 0; animation: fadeIn 1s ease-in forwards",
            "; animation-delay: 1s;"
          ),
          "KiwiMS"
        )
      )
    ),
    useShinyjs(),
    bslib$page_navbar(
      id = ns("tabs"),
      title = shiny$tags$div(
        shiny$tags$img(
          src = "static/logo.svg",
          height = "42rem",
          style = "margin-right: 5px; margin-top: -2px"
        ),
        shiny$tags$span(
          "KiwiMS",
          style = "font-size: 21px; font-family: monospace;"
        )
      ),
      window_title = paste("KiwiMS", get_kiwims_version()["version"]),
      navbar_options = bslib$navbar_options(underline = TRUE),
      bslib$nav_panel(
        title = "Deconvolution",
        bslib$page_sidebar(
          sidebar = deconvolution_sidebar$ui(
            ns("deconvolution_pars")
          ),
          deconvolution_main$ui(
            ns("deconvolution_main")
          )
        )
      ),
      bslib$nav_panel(
        title = "Conversion",
        bslib$page_sidebar(
          sidebar = conversion_sidebar$ui(ns("conversion_sidebar")),
          conversion_main$ui(ns("conversion_main"))
        )
      ),
      bslib$nav_panel(
        title = "Logs",
        icon = shiny::icon("list-check"),
        bslib$page_sidebar(
          sidebar = log_sidebar$ui(ns("log_sidebar")),
          # A tab per log file of the session (log_view.R)
          log_view$ui(ns("logs"))
        )
      ),
      bslib$nav_spacer(),
      bslib$nav_item(
        shiny::actionButton(
          ns("settings"),
          "Settings",
          icon = shiny::icon("gear"),
          class = "nav-link navbar-button"
        )
      ),
      bslib$nav_item(
        shiny::actionButton(
          ns("help"),
          "Help",
          icon = shiny::icon("circle-question"),
          class = "nav-link navbar-button"
        )
      ),
      bslib$nav_item(
        shiny::actionButton(
          ns("licence"),
          "License",
          icon = shiny::icon("info"),
          class = "nav-link navbar-button"
        )
      ),
      bslib$nav_item(shiny::uiOutput(
        ns("update_button"),
        class = "nav-link",
        style = "cursor: pointer;",
        onclick = "Shiny.setInputValue('app-open_update_modal', Math.random());"
      )),
      bslib$nav_item(
        shiny::tags$a(
          id = "unidec-tag",
          style = "cursor: pointer;",
          onclick = "Shiny.setInputValue('app-unidec_click', Math.random());",
          shiny::tags$img(
            src = "static/UniDec.png",
            width = "auto",
            style = "    top: -1px;
    position: relative;",
            height = "18px"
          ),
          "UniDec"
        )
      )
      # bslib$nav_menu(
      #   title = "Links",
      #   align = "right",
      #   icon = shiny$icon("link"),
      #   bslib$nav_item(
      #     shiny$tags$a(
      #       shiny$tags$span(
      #         shiny$tags$i(class = "fa-brands fa-github me-1"),
      #         "KiwiMS GitHub"
      #       ),
      #       href = "https://github.com/infinity-a11y/MSFlow",
      #       target = "_blank",
      #       class = "nav-link"
      #     )
      #   ),
      #   bslib$nav_item(
      #     shiny$tags$a(
      #       shiny$tags$span(
      #         shiny$tags$i(class = "fa-brands fa-github me-1"),
      #         "UniDec GitHub"
      #       ),
      #       href = "https://github.com/michaelmarty/UniDec",
      #       target = "_blank",
      #       class = "nav-link"
      #     )
      #   ),
      #   bslib$nav_item(
      #     shiny$tags$a(
      #       shiny$tags$span(
      #         shiny$tags$img(
      #           src = "static/liora_logo.png",
      #           style = "height: 1em; margin-right: 5px;"
      #         ),
      #         "Liora Bioinformatics"
      #       ),
      #       href = "https://www.liora-bioinformatics.com",
      #       target = "_blank",
      #       class = "nav-link"
      #     )
      #   )
      # )
    )
  )
}

#' @export
server <- function(id) {
  shiny$moduleServer(id, function(input, output, session) {
    Sys.setenv(CONDA_DLL_SEARCH_MODIFICATION_ENABLE = "1")
    ns <- session$ns

    # Stop the server once the page is closed, not when the connection drops
    # (see connections above)
    cancel_pending_stop()
    set_open_connections(connections$open + 1L)
    # Set once the modules are up (below)
    token <- NULL
    restored <- NULL
    live_handle <- list(retired = TRUE)
    session_started <- Sys.time()
    session$onSessionEnded(function() {
      set_open_connections(connections$open - 1L)
      # An error in an observer ends the session (see log_app_errors())
      crashed <- last_app_error_age() < 5
      # The work of the page, for the one its tab opens next - a reload after
      # a dropped connection, or F5 (session_restore.R). Not when a newer page
      # of the tab has taken it already.
      if (isFALSE(live_handle$retired)) {
        state <- tryCatch(park_all(), error = function(e) {
          write_log(
            paste("Session state not kept:", conditionMessage(e)),
            level = "ERROR"
          )
          NULL
        })
        # A session an error ended must not bring the page back to where it
        # failed, or the reload fails again: its state is kept without the
        # place in the app. A page restored that way failing again soon after
        # starts afresh - the state itself is what fails.
        if (crashed && !is.null(state)) {
          again <- isTRUE(restored$crashed) &&
            difftime(Sys.time(), session_started, units = "secs") < 120
          if (again) {
            write_log(
              "Session state dropped: the page restored after an error failed again",
              level = "WARN"
            )
            state <- NULL
          } else {
            write_log(
              "Session state kept without the place in the app, as an error ended the session",
              level = "WARN"
            )
            state <- without_place(state)
          }
        }
        park_state(token, state)
      }
      unregister_live(token, live_handle)
      page_closed <- !is.null(shiny$isolate(
        session$rootScope()$input$kiwims_page_closing
      ))
      if (!page_closed) {
        if (crashed) {
          write_log("Session ended by the error above", level = "ERROR")
        } else {
          write_log("Session disconnected - server kept running for a reconnect")
        }
        return()
      }
      write_log("Session closed")
      if (connections$open > 0L) {
        return()
      }
      cancel_pending_stop()
      connections$cancel_stop <- later::later(
        function() {
          connections$cancel_stop <- NULL
          if (connections$open == 0L) {
            # Runs outlive their page (deconvolution_main.R), not KiwiMS
            deconvolution_main$stop_active_runs()
            shiny$stopApp()
          }
        },
        delay = close_grace
      )
    })

    shiny::observeEvent(input$quit_kiwims, {
      deconvolution_main$stop_active_runs()
      shiny::stopApp() # This signals the mother process that the app is done
    })

    # Initiate logging, once per process: log_open() starts the file anew, so
    # a page reloaded after a dropped connection would wipe the log of the
    # work before it
    if (!isTRUE(connections$logging)) {
      start_logging()
      connections$logging <- TRUE
      log_app_errors()
      watch_r_pauses()
    }
    write_log("Session started")

    # The work of this browser tab from before a dropped connection, if any
    # (session_restore.R); handed to the modules below
    token <- tab_token(session)
    # The only page open may take the work of a tab that was lost
    restored <- take_state(token, orphan = connections$open == 1L)
    if (!is.null(restored)) {
      write_log("Session state restored after the page reloaded")
    }
    # After an error ended the last session: say so, and where to turn
    if (isTRUE(restored$crashed)) {
      shiny$showNotification(
        paste(
          "KiwiMS reloaded after an error. Your analysis was kept; the view",
          "you were on was not reopened. If this happens again, please send",
          "a support package (Help in the navigation bar)."
        ),
        type = "warning",
        duration = 20
      )
    }

    # Traffic on the connection every 30 s: software between browser and
    # server (a virus scanner's web filter, a proxy) may cut one that is idle.
    # The page answers and notes gaps for the connection report below.
    shiny$observe({
      shiny$invalidateLater(30000)
      session$sendCustomMessage("kiwims_heartbeat", list())
    })

    # What the page noted about a dropped connection (connection.js): sent
    # once it is back, so the log tells why it dropped
    shiny$observeEvent(
      session$rootScope()$input$kiwims_connection_report,
      {
        write_log(paste0(
          "Connection report of the page:\n",
          session$rootScope()$input$kiwims_connection_report
        ))
      }
    )

    # Log view server
    active_tab_reactive <- shiny$reactive({
      input$tabs
    })
    log_buttons <- log_sidebar$server("log_sidebar")
    log_view$server("logs", active_tab_reactive, log_buttons)

    # For testing how KiwiMS recovers from an unexpected error: opening the
    # tab named in KIWIMS_TEST_CRASH_TAB (e.g. "Logs") fails in an observer,
    # as a bug would. Unset, nothing happens.
    crash_tab <- Sys.getenv("KIWIMS_TEST_CRASH_TAB")
    if (nzchar(crash_tab)) {
      shiny$observe({
        if (identical(input$tabs, crash_tab)) {
          stop("Simulated error on opening ", crash_tab, " (KIWIMS_TEST_CRASH_TAB)")
        }
      })
    }

    # The browser, once per page (connection.js): a dropped connection or a
    # display problem often depends on it
    shiny$observeEvent(
      session$rootScope()$input$kiwims_browser,
      write_log(paste(
        "Browser:",
        session$rootScope()$input$kiwims_browser$userAgent
      )),
      once = TRUE
    )

    # The state of a module (its park(), NULL without), for the page the tab
    # opens next (park_all() below)
    park_of <- function(vars) {
      park <- shiny$isolate(vars$park)
      if (is.function(park)) park()
    }

    # Help and support package ----
    # The Help entry of the navigation bar: where help is found in the app,
    # and the support package to send with a problem - the logs of one
    # session, versions and settings, no analysis data (support_bundle.R)
    shiny$observeEvent(
      input$help,
      {
        sessions <- tryCatch(list_log_sessions(), error = function(e) NULL)
        shiny$showModal(help_modal(
          "Help",
          help_section(
            "Help in KiwiMS",
            shiny$p(
              "Every card and setting has a",
              shiny$icon("circle-question"),
              "button: it explains what the card shows and how to read it.",
              "Hovering over a column header or a plot shows more."
            )
          ),
          help_section(
            "Report a problem",
            shiny$p(
              "Describe what you did and what happened, and send the support",
              "package along: one ZIP file, made on this computer and sent by",
              "nobody but you."
            ),
            shiny$selectInput(
              ns("support_session"),
              "Session",
              choices = if (!is.null(sessions) && nrow(sessions)) {
                session_choices(sessions)
              } else {
                c("Current session" = "")
              },
              width = "100%"
            ),
            shiny$p(
              "The current session is preselected. If KiwiMS crashed or was",
              "closed while the problem happened, start it again and choose",
              "the session it happened in: its logs are complete only once",
              "that session has ended. Each start of KiwiMS is a session;",
              "sessions that logged errors are marked."
            ),
            shiny$p("The package contains:"),
            shiny$tags$ul(
              shiny$tags$li(
                "the logs of the session, the launcher and the last",
                "installation. They name files, folders with their full path,",
                "and samples, and can name proteins and compounds"
              ),
              shiny$tags$li(
                "the versions of KiwiMS, Windows, R and its packages, the",
                "browser, the time zone and the installation folder"
              ),
              shiny$tags$li(
                "the KiwiMS settings of every profile, with default folders,",
                "and the base UniDec configuration if one is set"
              )
            ),
            help_note(
              "Your Windows account name, computer name and domain are replaced",
              "by placeholders, and the author name for reports is left out. A",
              "name within another word is not recognised, so look through the",
              "files before you send them: all are plain text. No analysis data",
              "is included: no declaration tables, results or measurements."
            )
          ),
          footer = shiny$tagList(
            shiny$modalButton("Dismiss"),
            shiny$downloadButton(
              ns("support_download"),
              "Support Package",
              icon = shiny$icon("download")
            )
          )
        ))
      },
      ignoreInit = TRUE
    )

    output$support_download <- shiny$downloadHandler(
      filename = function() {
        paste0(
          "KiwiMS_support_",
          format(Sys.time(), "%Y-%m-%d_%H%M"),
          ".zip"
        )
      },
      content = function(file) {
        # Only a session listed: the value comes from the browser
        chosen <- input$support_session
        listed <- tryCatch(list_log_sessions()$path, error = function(e) NULL)
        target <- if (length(chosen) == 1 && chosen %in% listed) {
          chosen
        } else {
          get_session_dir()
        }
        write_log(paste("Support package created for", basename(target)))
        write_support_bundle(
          file,
          session = target,
          client = session$rootScope()$input$kiwims_browser
        )
        shiny$removeModal()
      },
      contentType = "application/zip"
    )

    reset_button <- shiny$reactiveVal(0)
    configfile <- shiny$reactiveVal(restored$main$configfile)
    pending_config <- shiny$reactiveVal(NULL)
    # Kept beside the pending table: the file input that carried it is part of
    # the modal body and can be re-created before Confirm is clicked, which
    # would leave input$experiment_config empty (KIWI-130)
    pending_config_name <- shiny$reactiveVal(NULL)
    config_modal_state <- shiny$reactiveVal("upload")
    config_filename <- shiny$reactiveVal(restored$main$config_filename)
    # Modal opened from the Conversion module — offers applying the
    # config to the samples table on top of activating it
    config_modal_from_conversion <- shiny$reactiveVal(FALSE)
    config_apply_trigger <- shiny$reactiveVal(0L)

    # User settings persistence
    settings_dir <- file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings")
    dest_settings_file <- file.path(settings_dir, "default_dest_path.rds")
    dest_settings <- shiny$reactiveVal(
      # A damaged file must not keep KiwiMS from starting
      tryCatch(
        {
          stored <- readRDS(dest_settings_file)
          stopifnot(is.character(stored$path), length(stored$path) == 1L)
          list(path = stored$path, enabled = isTRUE(stored$enabled))
        },
        condition = function(e) list(path = "", enabled = FALSE)
      )
    )

    # Reusable function to open the settings modal
    # initial_path: pre-fill dest folder from caller (e.g. currently active path)
    # A settings label with an on-hover explanation, styled like every other
    # hover tooltip in the app instead of a bespoke CSS-only popup
    settings_label_tooltip <- function(label, text) {
      bslib$tooltip(
        shiny$span(class = "settings-label-tooltip", label),
        text,
        placement = "top"
      )
    }

    # Kinetics fitting thresholds. One spec drives the modal rows, their
    # feedback and the save, because the seven fields differ only in their
    # bounds. strict_min/strict_max mark bounds the value must stay inside
    # (an alpha of 0 or 1 decides nothing).
    kinetics_fields <- list(
      list(
        key = "kinetics_curvature_alpha",
        label = "Curvature significance level",
        tip = "Significance level of the F-test that prefers the curved (hyperbolic) global model over the straight line. Below it, kinact and KI are told apart; above it only kinact/KI is reported.",
        min = 0,
        max = 1,
        step = 0.01,
        strict_min = TRUE,
        strict_max = TRUE,
        integer = FALSE
      ),
      list(
        key = "kinetics_plateau_min_reached",
        label = "Own plateau from [fraction reached]",
        tip = "Fraction of its plateau a concentration's curve must reach within the measured time to get a plateau of its own in the global fit. Curves still rising share one plateau.",
        min = 0,
        max = 1,
        step = 0.05,
        strict_min = TRUE,
        strict_max = TRUE,
        integer = FALSE
      ),
      list(
        key = "kinetics_plateau_max_spread",
        label = "Max. plateau spread [% points]",
        tip = "Spread between the fitted plateaus above which the 'Plateaus differ' warning is raised. The kinetic model assumes one maximum occupancy.",
        min = 0,
        max = 100,
        step = 1,
        strict_min = TRUE,
        strict_max = FALSE,
        integer = FALSE
      ),
      list(
        key = "kinetics_ki_max_rel_se",
        label = "Max. relative SE of KI",
        tip = "Largest relative standard error of KI at which kinact and KI are still reported separately. 0.5 means ±50 %.",
        min = 0,
        max = 5,
        step = 0.05,
        strict_min = TRUE,
        strict_max = FALSE,
        integer = FALSE
      ),
      list(
        key = "kinetics_ki_max_over_conc",
        label = "Max. KI / highest concentration",
        tip = "How far above the highest tested concentration KI may lie and still be reported separately. Beyond it KI is an extrapolation.",
        min = 0,
        max = 100,
        step = 0.5,
        strict_min = TRUE,
        strict_max = FALSE,
        integer = FALSE
      ),
      list(
        key = "kinetics_bootstrap_n",
        label = "Bootstrap refits",
        tip = "Residual-bootstrap refits behind the 95 % confidence intervals. 999 makes the interval ends whole order statistics; more refits cost fit time.",
        min = 99,
        max = 9999,
        step = 100,
        strict_min = FALSE,
        strict_max = FALSE,
        integer = TRUE
      ),
      list(
        key = "kinetics_bootstrap_min_success",
        label = "Min. converged refits [fraction]",
        tip = "Fraction of the bootstrap refits that must converge before a confidence interval is reported at all.",
        min = 0,
        max = 1,
        step = 0.05,
        strict_min = TRUE,
        strict_max = FALSE,
        integer = FALSE
      )
    )

    kinetics_input_id <- function(f) paste0("settings_", f$key)

    kinetics_value_ok <- function(f, v) {
      !is.null(v) &&
        length(v) == 1L &&
        !is.na(v) &&
        (if (f$strict_min) v > f$min else v >= f$min) &&
        (if (f$strict_max) v < f$max else v <= f$max) &&
        (!f$integer || v == floor(v))
    }

    kinetics_range_msg <- function(f) {
      sprintf(
        "Must be %s %s and %s %s",
        if (f$strict_min) "greater than" else "at least",
        f$min,
        if (f$strict_max) "below" else "at most",
        f$max
      )
    }

    open_settings_modal <- function(initial_path = NULL, open_section = NULL) {
      s <- dest_settings()
      base <- if (length(initial_path) == 1L && nzchar(initial_path)) {
        initial_path
      } else {
        s$path
      }
      us <- read_user_settings()
      # The modal opens on the selected profile, whatever was left half typed
      profile_edit(NULL)

      shiny$showModal(
        shiny$div(
          class = "unidec-modal settings-modal",
          shiny$modalDialog(
            title = "Settings",
            size = "l",
            easyClose = TRUE,
            shiny$div(
              class = "settings-modal-body",

              # --- Profile ---
              # Always visible: it says which settings the sections below show
              shiny$tags$table(
                class = "table table-sm table-bordered settings-table",
                shiny$tags$tbody(
                  shiny$tags$tr(
                    shiny$tags$td(
                      class = "settings-table-label",
                      settings_label_tooltip(
                        "Profile",
                        "A named set of settings. Picking one loads its saved values and drops unsaved changes. \"Add new\u2026\" at the end of the list saves the fields below as a new profile. Save writes them to the selected profile."
                      )
                    ),
                    shiny$tags$td(
                      shiny$div(
                        class = "settings-select",
                        shiny$selectInput(
                          ns("settings_profile"),
                          label = NULL,
                          choices = settings_profile_choices(),
                          selected = active_settings_profile(),
                          width = "200px"
                        )
                      )
                    ),
                    shiny$tags$td(
                      shiny$uiOutput(ns("settings_profile_actions"))
                    )
                  )
                )
              ),

              # --- General ---
              shiny$div(
                class = "settings-collapse-header",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0("#", ns("settings_general_body")),
                "General",
                shiny$icon("chevron-down", class = "settings-collapse-icon")
              ),
              shiny$div(
                id = ns("settings_general_body"),
                class = if (identical(open_section, "general")) {
                  "collapse show"
                } else {
                  "collapse"
                },
                shiny$tags$table(
                  class = "table table-sm table-bordered settings-table",
                  shiny$tags$tbody(
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Input Path"
                      ),
                      shiny$tags$td(
                        shiny$textInput(
                          ns("settings_input_path"),
                          label = NULL,
                          value = us$deconv_input_dir,
                          placeholder = "Absolute folder path",
                          width = "100%"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_input_path_display"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Output Path"
                      ),
                      shiny$tags$td(
                        shiny$textInput(
                          ns("settings_dest_path"),
                          label = NULL,
                          value = base,
                          placeholder = "Absolute folder path",
                          width = "100%"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_dest_path_display"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        settings_label_tooltip(
                          "Keep UniDec output files",
                          "Keeps the UniDec working files of every sample (<sample>_rawdata.txt and the <sample>_rawdata_unidecfiles folder) in the output folder. Off, the results are kept in the analysis database only."
                        )
                      ),
                      shiny$tags$td(
                        shiny$checkboxInput(
                          ns("settings_keep_raw_output"),
                          label = "Enable",
                          value = isTRUE(us$deconv_keep_raw_output)
                        )
                      ),
                      shiny$tags$td(class = "settings-table-feedback")
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(class = "settings-table-label"),
                      shiny$tags$td(
                        colspan = "2",
                        shiny$actionButton(
                          ns("reset_general"),
                          "Reset Section",
                          icon = shiny$icon("rotate-left"),
                          width = "100%"
                        )
                      )
                    )
                  )
                )
              ),

              # --- Deconvolution Input Values ---
              shiny$div(
                class = "settings-collapse-header",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0("#", ns("settings_deconv_body")),
                "Deconvolution Input Values",
                shiny$icon("chevron-down", class = "settings-collapse-icon")
              ),
              shiny$div(
                id = ns("settings_deconv_body"),
                class = if (identical(open_section, "deconv")) {
                  "collapse show"
                } else {
                  "collapse"
                },
                shiny$tags$table(
                  class = "table table-sm table-bordered settings-table",
                  shiny$tags$tbody(
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Min. charge state [z]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_startz"),
                          label = NULL,
                          min = 1,
                          max = 200,
                          value = us$deconv_startz,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_startz_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Max. charge state [z]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_endz"),
                          label = NULL,
                          min = 1,
                          max = 200,
                          value = us$deconv_endz,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_endz_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Lower deconvolution range [m/z]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_minmz"),
                          label = NULL,
                          min = 1,
                          max = 100000,
                          value = us$deconv_minmz,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_minmz_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Upper deconvolution range [m/z]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_maxmz"),
                          label = NULL,
                          min = 1,
                          max = 100000,
                          value = us$deconv_maxmz,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_maxmz_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Lower mass range [Da]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_masslb"),
                          label = NULL,
                          min = 1,
                          max = 2000000,
                          value = us$deconv_masslb,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_masslb_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Upper mass range [Da]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_massub"),
                          label = NULL,
                          min = 1,
                          max = 2000000,
                          value = us$deconv_massub,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_massub_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        settings_label_tooltip(
                          "Elution start time [min]",
                          "Default start of the retention time window that is summed for deconvolution. Leave blank to read from the first scan."
                        )
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_time_start"),
                          label = NULL,
                          min = 0,
                          max = 100,
                          value = us$deconv_time_start,
                          step = 0.05,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_time_start_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        settings_label_tooltip(
                          "Elution end time [min]",
                          "Default end of the retention time window that is summed for deconvolution. Leave blank to read to the last scan."
                        )
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_time_end"),
                          label = NULL,
                          min = 0,
                          max = 100,
                          value = us$deconv_time_end,
                          step = 0.05,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_time_end_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Detection window"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_peakwindow"),
                          label = NULL,
                          min = 1,
                          max = 500,
                          value = us$deconv_peakwindow,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_peakwindow_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Peak normalization"
                      ),
                      shiny$tags$td(
                        shiny$div(
                          class = "settings-peaknorm",
                          shiny$selectInput(
                            ns("settings_peaknorm"),
                            label = NULL,
                            choices = c(
                              "No normalization" = 0,
                              "Max Normalization" = 1,
                              "Normalization to Sum" = 2
                            ),
                            selected = us$deconv_peaknorm,
                            width = "200px"
                          )
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_peaknorm_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Peak threshold"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_peakthresh"),
                          label = NULL,
                          min = 0,
                          max = 1,
                          value = us$deconv_peakthresh,
                          step = 0.01,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_peakthresh_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Sample rate"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_massbins"),
                          label = NULL,
                          min = 0.1,
                          max = 10,
                          value = us$deconv_massbins,
                          step = 0.1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_massbins_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        settings_label_tooltip(
                          "Base configuration",
                          "Optional UniDec _conf.dat, as UniDec writes it next to its results. Every UniDec parameter not listed above is taken from it; the ones listed above are set on top of it. Applied as soon as it is uploaded."
                        )
                      ),
                      shiny$tags$td(
                        shiny$div(
                          class = "settings-conf-file",
                          shiny$fileInput(
                            ns("settings_conf_file"),
                            label = NULL,
                            accept = c(".dat", ".txt"),
                            buttonLabel = "Upload",
                            placeholder = "No file",
                            width = "100%"
                          )
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_conf_file_display"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(class = "settings-table-label"),
                      shiny$tags$td(
                        colspan = "2",
                        shiny$actionButton(
                          ns("reset_deconv"),
                          "Reset Section",
                          icon = shiny$icon("rotate-left"),
                          width = "100%"
                        )
                      )
                    )
                  )
                )
              ),

              # --- Conversion Input Values ---
              shiny$div(
                class = "settings-collapse-header",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0("#", ns("settings_conv_body")),
                "Conversion Input Values",
                shiny$icon("chevron-down", class = "settings-collapse-icon")
              ),
              shiny$div(
                id = ns("settings_conv_body"),
                class = if (identical(open_section, "conv")) {
                  "collapse show"
                } else {
                  "collapse"
                },
                shiny$tags$table(
                  class = "table table-sm table-bordered settings-table",
                  shiny$tags$tbody(
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Peak Tolerance [Da]"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_peak_tol"),
                          label = NULL,
                          value = us$peak_tolerance,
                          min = 0,
                          max = 20,
                          step = 0.1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_peak_tol_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Max. Stoichiometry"
                      ),
                      shiny$tags$td(
                        shiny$numericInput(
                          ns("settings_max_mult"),
                          label = NULL,
                          value = us$max_multiples,
                          min = 1,
                          max = 20,
                          step = 1,
                          width = "200px"
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_max_mult_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(
                        class = "settings-table-label",
                        "Preferred Assignment"
                      ),
                      shiny$tags$td(
                        shiny$div(
                          class = "settings-select",
                          shiny$selectInput(
                            ns("settings_hit_pref"),
                            label = NULL,
                            choices = hit_preference_choices(),
                            selected = hit_preference_rule(us$hit_preference),
                            width = "200px"
                          )
                        )
                      ),
                      shiny$tags$td(
                        class = "settings-table-feedback",
                        shiny$uiOutput(ns("settings_hit_pref_feedback"))
                      )
                    ),
                    shiny$tags$tr(
                      shiny$tags$td(class = "settings-table-label"),
                      shiny$tags$td(
                        colspan = "2",
                        shiny$actionButton(
                          ns("reset_conv"),
                          "Reset Section",
                          icon = shiny$icon("rotate-left"),
                          width = "100%"
                        )
                      )
                    )
                  )
                )
              ),

              # --- Kinetics ---
              shiny$div(
                class = "settings-collapse-header",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0("#", ns("settings_kinetics_body")),
                "Kinetics",
                shiny$icon("chevron-down", class = "settings-collapse-icon")
              ),
              shiny$div(
                id = ns("settings_kinetics_body"),
                class = if (identical(open_section, "kinetics")) {
                  "collapse show"
                } else {
                  "collapse"
                },
                shiny$tags$table(
                  class = "table table-sm table-bordered settings-table",
                  shiny$tags$tbody(
                    lapply(kinetics_fields, function(f) {
                      id <- kinetics_input_id(f)
                      shiny$tags$tr(
                        shiny$tags$td(
                          class = "settings-table-label",
                          settings_label_tooltip(f$label, f$tip)
                        ),
                        shiny$tags$td(
                          shiny$numericInput(
                            ns(id),
                            label = NULL,
                            value = us[[f$key]],
                            min = f$min,
                            max = f$max,
                            step = f$step,
                            width = "200px"
                          )
                        ),
                        shiny$tags$td(
                          class = "settings-table-feedback",
                          shiny$uiOutput(ns(paste0(id, "_feedback")))
                        )
                      )
                    }),
                    shiny$tags$tr(
                      shiny$tags$td(class = "settings-table-label"),
                      shiny$tags$td(
                        colspan = "2",
                        shiny$actionButton(
                          ns("reset_kinetics"),
                          "Reset Section",
                          icon = shiny$icon("rotate-left"),
                          width = "100%"
                        )
                      )
                    )
                  )
                )
              ),

              # --- Reset All ---
              shiny$div(
                class = "settings-reset-all",
                shiny$actionButton(
                  ns("reset_default"),
                  "Reset All Settings",
                  icon = shiny$icon("rotate-left"),
                  width = "100%"
                )
              )
            ),
            footer = shiny$tagList(
              shiny$modalButton("Dismiss"),
              shiny$actionButton(
                ns("save_settings"),
                "Save",
                icon = shiny$icon("floppy-disk"),
                class = "load-db"
              ),
            )
          )
        )
      )
    }

    d <- get_default_user_settings()

    do_reset_general <- function() {
      shiny::updateTextInput(
        session,
        "settings_input_path",
        value = d$deconv_input_dir
      )
      shiny::updateTextInput(session, "settings_dest_path", value = "")
      shiny::updateCheckboxInput(
        session,
        "settings_keep_raw_output",
        value = d$deconv_keep_raw_output
      )
    }

    do_reset_deconv <- function() {
      shiny::updateNumericInput(
        session,
        "settings_startz",
        value = d$deconv_startz
      )
      shiny::updateNumericInput(session, "settings_endz", value = d$deconv_endz)
      shiny::updateNumericInput(
        session,
        "settings_minmz",
        value = d$deconv_minmz
      )
      shiny::updateNumericInput(
        session,
        "settings_maxmz",
        value = d$deconv_maxmz
      )
      shiny::updateNumericInput(
        session,
        "settings_masslb",
        value = d$deconv_masslb
      )
      shiny::updateNumericInput(
        session,
        "settings_massub",
        value = d$deconv_massub
      )
      shiny::updateNumericInput(
        session,
        "settings_time_start",
        value = d$deconv_time_start
      )
      shiny::updateNumericInput(
        session,
        "settings_time_end",
        value = d$deconv_time_end
      )
      shiny::updateNumericInput(
        session,
        "settings_peakwindow",
        value = d$deconv_peakwindow
      )
      shiny::updateSelectInput(
        session,
        "settings_peaknorm",
        selected = d$deconv_peaknorm
      )
      shiny::updateNumericInput(
        session,
        "settings_peakthresh",
        value = d$deconv_peakthresh
      )
      shiny::updateNumericInput(
        session,
        "settings_massbins",
        value = d$deconv_massbins
      )
      # The base configuration lives in this section too, so resetting it has
      # to drop the uploaded file as well -- otherwise it keeps applying to
      # every run after the operator has reset back to UniDec's defaults.
      clear_unidec_conf()
      conf_changed(conf_changed() + 1L)
    }

    do_reset_conv <- function() {
      shiny::updateNumericInput(
        session,
        "settings_peak_tol",
        value = d$peak_tolerance
      )
      shiny::updateNumericInput(
        session,
        "settings_max_mult",
        value = d$max_multiples
      )
      shiny::updateSelectInput(
        session,
        "settings_hit_pref",
        selected = d$hit_preference
      )
    }

    do_reset_kinetics <- function() {
      for (f in kinetics_fields) {
        shiny::updateNumericInput(
          session,
          kinetics_input_id(f),
          value = d[[f$key]]
        )
      }
    }

    shiny$observeEvent(input$reset_general, do_reset_general())
    shiny$observeEvent(input$reset_deconv, do_reset_deconv())
    shiny$observeEvent(input$reset_conv, do_reset_conv())
    shiny$observeEvent(input$reset_kinetics, do_reset_kinetics())
    shiny$observeEvent(input$reset_default, {
      do_reset_general()
      do_reset_deconv()
      do_reset_conv()
      do_reset_kinetics()
    })

    # --- Settings profiles ---
    # What the profile row is asking for beside the list: NULL (nothing, it
    # shows Rename and Delete), "add", "rename" or "delete"
    profile_edit <- shiny$reactiveVal(NULL)

    # Puts the list back on the active profile. The sections are not touched,
    # so edits not saved yet stay in them.
    show_active_profile <- function() {
      profile_edit(NULL)
      shiny$updateSelectInput(
        session,
        "settings_profile",
        choices = settings_profile_choices(),
        selected = active_settings_profile()
      )
      # The focused button goes away; without focus in it, the modal would no
      # longer close on Escape
      runjs("$('#shiny-modal').trigger('focus');")
    }

    settings_profile_problem <- function() {
      settings_profile_name_problem(
        input$settings_profile_name,
        renaming = if (identical(profile_edit(), "rename")) {
          active_settings_profile()
        }
      )
    }

    output$settings_profile_actions <- shiny$renderUI({
      active_settings_profile_changed()
      active <- active_settings_profile()
      edit <- profile_edit()

      if (is.null(edit)) {
        fixed <- identical(active, DEFAULT_SETTINGS_PROFILE)
        buttons <- shiny$div(
          class = "settings-profile-buttons",
          shiny$actionButton(
            ns("settings_profile_rename"),
            "Rename",
            icon = shiny$icon("pen"),
            disabled = fixed
          ),
          shiny$actionButton(
            ns("settings_profile_delete"),
            "Delete",
            icon = shiny$icon("trash"),
            disabled = fixed
          )
        )
        if (!fixed) {
          return(buttons)
        }
        return(bslib$tooltip(
          buttons,
          paste0(
            "The ",
            DEFAULT_SETTINGS_PROFILE,
            " profile cannot be renamed or deleted."
          ),
          placement = "top"
        ))
      }

      ok_id <- ns("settings_profile_ok")
      cancel_id <- ns("settings_profile_cancel")
      shiny$div(
        # Enter confirms (blur first, so the typed name is sent before the
        # click) and Escape cancels, instead of closing the whole modal
        onkeydown = sprintf(
          "if (event.key === 'Enter' && event.target.tagName === 'INPUT') {
             event.preventDefault();
             event.target.blur();
             document.getElementById('%s').click();
           } else if (event.key === 'Escape') {
             event.stopPropagation();
             document.getElementById('%s').click();
           }",
          ok_id,
          cancel_id
        ),
        if (edit == "delete") {
          shiny$p(
            class = "settings-profile-question",
            paste0("Delete profile \"", active, "\"?")
          )
        } else {
          shiny$tagList(
            shiny$textInput(
              ns("settings_profile_name"),
              label = NULL,
              value = if (edit == "rename") active else "",
              placeholder = "Profile name",
              width = "100%"
            ),
            shiny$uiOutput(ns("settings_profile_name_feedback"))
          )
        },
        shiny$div(
          class = "settings-profile-buttons",
          shiny$actionButton(
            ok_id,
            c(add = "Create", rename = "Rename", delete = "Delete")[[edit]]
          ),
          shiny$actionButton(cancel_id, "Cancel")
        ),
        shiny$tags$script(shiny$HTML(sprintf(
          "$(document.getElementById('%s')).trigger('focus').filter('input').trigger('select');",
          if (edit == "delete") cancel_id else ns("settings_profile_name")
        )))
      )
    })

    output$settings_profile_name_feedback <- shiny$renderUI({
      problem <- settings_profile_problem()
      if (nzchar(problem)) settings_err_tag(problem) else settings_ok_tag()
    })

    # Switching reopens the modal on the picked profile's stored values, so
    # unsaved edits are dropped just as dismissing the modal drops them.
    shiny$observeEvent(
      input$settings_profile,
      {
        name <- input$settings_profile
        if (identical(name, ADD_SETTINGS_PROFILE)) {
          profile_edit("add")
        } else if (identical(name, active_settings_profile())) {
          # Picked back while a new profile was being named
          if (identical(profile_edit(), "add")) {
            profile_edit(NULL)
          }
        } else if (length(name) == 1L && nzchar(name)) {
          set_active_settings_profile(name)
          open_settings_modal()
        }
      },
      ignoreInit = TRUE
    )

    shiny$observeEvent(input$settings_profile_rename, profile_edit("rename"))
    shiny$observeEvent(input$settings_profile_delete, profile_edit("delete"))
    shiny$observeEvent(input$settings_profile_cancel, show_active_profile())

    shiny$observeEvent(input$settings_profile_ok, {
      edit <- profile_edit()
      if (identical(edit, "delete")) {
        # The fields belonged to the deleted profile: load the default's
        delete_settings_profile(active_settings_profile())
        open_settings_modal()
      } else if (!is.null(edit) && !nzchar(settings_profile_problem())) {
        if (edit == "add") {
          save_settings_fields(input$settings_profile_name)
        } else {
          rename_settings_profile(
            active_settings_profile(),
            input$settings_profile_name
          )
        }
        show_active_profile()
      }
    })

    # Resolve typed/pasted path from the text input
    settings_dest_picked <- shiny$reactive({
      p <- input$settings_dest_path
      trimws(if (!is.null(p)) p else dest_settings()$path)
    })

    settings_input_path_picked <- shiny$reactive({
      p <- input$settings_input_path
      trimws(if (!is.null(p)) p else read_user_settings()$deconv_input_dir)
    })

    # Settings opened from nav button
    shiny$observeEvent(input$settings, {
      open_settings_modal()
    })

    # Live feedback for output path inside modal
    output$settings_dest_path_display <- shiny$renderUI({
      path <- settings_dest_picked()
      if (!nzchar(path)) {
        return(shiny$div(
          class = "settings-dest-feedback",
          shiny$icon("circle-minus"),
          " No default set"
        ))
      }
      if (dir.exists(path)) {
        shiny$div(
          class = "settings-dest-feedback settings-dest-feedback--valid",
          shiny$icon("circle-check"),
          " Folder exists"
        )
      } else {
        shiny$div(
          class = "settings-dest-feedback settings-dest-feedback--invalid",
          shiny$icon("triangle-exclamation"),
          " Folder not found"
        )
      }
    })

    # Live feedback for input folder path inside modal
    output$settings_input_path_display <- shiny$renderUI({
      path <- settings_input_path_picked()
      if (!nzchar(path)) {
        return(shiny$div(
          class = "settings-dest-feedback",
          shiny$icon("circle-minus"),
          " No default set"
        ))
      }
      if (has_ms_extension(path)) {
        shiny$div(
          class = "settings-dest-feedback settings-dest-feedback--invalid",
          shiny$icon("triangle-exclamation"),
          " Cannot use a sample as default input; pick the folder holding it"
        )
      } else if (dir.exists(path)) {
        shiny$div(
          class = "settings-dest-feedback settings-dest-feedback--valid",
          shiny$icon("circle-check"),
          " Folder exists"
        )
      } else {
        shiny$div(
          class = "settings-dest-feedback settings-dest-feedback--invalid",
          shiny$icon("triangle-exclamation"),
          " Folder not found"
        )
      }
    })

    # Helper tags for settings validation feedback
    settings_ok_tag <- function(msg = "Valid") {
      shiny$div(
        class = "settings-feedback settings-feedback--valid",
        shiny$icon("circle-check"),
        paste0(" ", msg)
      )
    }
    settings_err_tag <- function(msg) {
      shiny$div(
        class = "settings-feedback settings-feedback--invalid",
        shiny$icon("triangle-exclamation"),
        paste0(" ", msg)
      )
    }

    # Base UniDec configuration. Upload and clear take effect at once rather
    # than on Save, because the file lives beside the settings list, not in it
    # (user_settings.R); conf_changed() is what redraws this cell.
    conf_changed <- shiny$reactiveVal(0L)

    output$settings_conf_file_display <- shiny$renderUI({
      conf_changed()
      active <- unidec_conf_file()
      if (!nzchar(active)) {
        return(shiny$div(class = "settings-feedback", "UniDec defaults"))
      }
      shiny$div(
        class = "d-flex align-items-baseline gap-3",
        settings_ok_tag(basename(active)),
        shiny$actionLink(
          ns("clear_conf_file"),
          "Clear",
          class = "flex-shrink-0"
        )
      )
    })

    shiny$observeEvent(input$settings_conf_file, {
      upload <- input$settings_conf_file
      stored <- save_unidec_conf(upload$datapath, upload$name)
      conf_changed(conf_changed() + 1L)
      if (!nzchar(stored)) {
        show_toast(
          title = "No UniDec parameters found in that file; it was not applied.",
          text = NULL,
          type = "error",
          timer = 4000,
          timerProgressBar = TRUE
        )
      } else {
        show_toast(
          title = paste0(
            "Base configuration applied (",
            length(readLines(stored, warn = FALSE)),
            " parameters)."
          ),
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      }
    })

    shiny$observeEvent(input$clear_conf_file, {
      clear_unidec_conf()
      conf_changed(conf_changed() + 1L)
    })

    # Peak Tolerance [Da] — min 0, max 20
    output$settings_peak_tol_feedback <- shiny$renderUI({
      val <- input$settings_peak_tol
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 0 || val > 20) {
        return(settings_err_tag("Must be between 0 and 20 Da"))
      }
      settings_ok_tag("Valid")
    })

    # Max. Stoichiometry — min 1, max 20, integer
    output$settings_max_mult_feedback <- shiny$renderUI({
      val <- input$settings_max_mult
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1 || val > 20) {
        return(settings_err_tag("Must be between 1 and 20"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      settings_ok_tag("Valid")
    })

    # Kinetics thresholds — bounds come from kinetics_fields
    for (f in kinetics_fields) {
      local({
        fld <- f
        id <- kinetics_input_id(fld)
        output[[paste0(id, "_feedback")]] <- shiny$renderUI({
          val <- input[[id]]
          if (is.null(val) || is.na(val)) {
            return(settings_err_tag("Enter a valid number"))
          }
          if (fld$integer && val != floor(val)) {
            return(settings_err_tag("Must be a whole number"))
          }
          if (!kinetics_value_ok(fld, val)) {
            return(settings_err_tag(kinetics_range_msg(fld)))
          }
          settings_ok_tag("Valid")
        })
      })
    }

    # Preferred Assignment — always valid (fixed choices)
    output$settings_hit_pref_feedback <- shiny$renderUI({
      settings_ok_tag("Valid")
    })

    # Min. charge state [z] — min 1, integer, < endz
    output$settings_startz_feedback <- shiny$renderUI({
      val <- input$settings_startz
      endz <- input$settings_endz
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(endz) && !is.na(endz) && val >= endz) {
        return(settings_err_tag("Must be less than max. charge state"))
      }
      settings_ok_tag("Valid")
    })

    # Max. charge state [z] — min 1, integer, > startz
    output$settings_endz_feedback <- shiny$renderUI({
      val <- input$settings_endz
      startz <- input$settings_startz
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(startz) && !is.na(startz) && val <= startz) {
        return(settings_err_tag("Must be greater than min. charge state"))
      }
      settings_ok_tag("Valid")
    })

    # Lower deconvolution range [m/z] — min 1, max 100000, integer, < maxmz
    output$settings_minmz_feedback <- shiny$renderUI({
      val <- input$settings_minmz
      maxmz <- input$settings_maxmz
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(maxmz) && !is.na(maxmz) && val >= maxmz) {
        return(settings_err_tag("Must be less than upper m/z"))
      }
      settings_ok_tag("Valid")
    })

    # Upper deconvolution range [m/z] — min 1, max 100000, integer, > minmz
    output$settings_maxmz_feedback <- shiny$renderUI({
      val <- input$settings_maxmz
      minmz <- input$settings_minmz
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(minmz) && !is.na(minmz) && val <= minmz) {
        return(settings_err_tag("Must be greater than lower m/z"))
      }
      settings_ok_tag("Valid")
    })

    # Lower mass range [Da] — min 1, max 2000000, integer, < massub
    output$settings_masslb_feedback <- shiny$renderUI({
      val <- input$settings_masslb
      massub <- input$settings_massub
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1 Da"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(massub) && !is.na(massub) && val >= massub) {
        return(settings_err_tag("Must be less than upper mass"))
      }
      settings_ok_tag("Valid")
    })

    # Upper mass range [Da] — min 1, max 2000000, integer, > masslb
    output$settings_massub_feedback <- shiny$renderUI({
      val <- input$settings_massub
      masslb <- input$settings_masslb
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1) {
        return(settings_err_tag("Must be at least 1 Da"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      if (!is.null(masslb) && !is.na(masslb) && val <= masslb) {
        return(settings_err_tag("Must be greater than lower mass"))
      }
      settings_ok_tag("Valid")
    })

    # Elution start time [min] — blank = first scan, else 0-100, < time_end
    output$settings_time_start_feedback <- shiny$renderUI({
      val <- input$settings_time_start
      time_end <- input$settings_time_end
      if (is.null(val) || is.na(val)) {
        return(settings_ok_tag("Valid"))
      }
      if (val < 0 || val > 100) {
        return(settings_err_tag("Must be between 0 and 100 min"))
      }
      if (!is.null(time_end) && !is.na(time_end) && val >= time_end) {
        return(settings_err_tag("Must be earlier than end time"))
      }
      settings_ok_tag("Valid")
    })

    # Elution end time [min] — blank = last scan, else 0-100, > time_start
    output$settings_time_end_feedback <- shiny$renderUI({
      val <- input$settings_time_end
      time_start <- input$settings_time_start
      if (is.null(val) || is.na(val)) {
        return(settings_ok_tag("Valid"))
      }
      if (val < 0 || val > 100) {
        return(settings_err_tag("Must be between 0 and 100 min"))
      }
      if (!is.null(time_start) && !is.na(time_start) && val <= time_start) {
        return(settings_err_tag("Must be later than start time"))
      }
      settings_ok_tag("Valid")
    })

    # Detection window [Da] — min 1, max 500, integer
    output$settings_peakwindow_feedback <- shiny$renderUI({
      val <- input$settings_peakwindow
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 1 || val > 500) {
        return(settings_err_tag("Must be between 1 and 500 Da"))
      }
      if (val != floor(val)) {
        return(settings_err_tag("Must be a whole number"))
      }
      settings_ok_tag("Valid")
    })

    # Peak normalization — always valid (fixed choices)
    output$settings_peaknorm_feedback <- shiny$renderUI({
      settings_ok_tag("Valid")
    })

    # Peak threshold — min 0, max 1
    output$settings_peakthresh_feedback <- shiny$renderUI({
      val <- input$settings_peakthresh
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 0 || val > 1) {
        return(settings_err_tag("Must be between 0 and 1"))
      }
      settings_ok_tag("Valid")
    })

    # Sample rate (mass bin size) — same bounds as the deconvolution sidebar
    output$settings_massbins_feedback <- shiny$renderUI({
      val <- input$settings_massbins
      if (is.null(val) || is.na(val)) {
        return(settings_err_tag("Enter a valid number"))
      }
      if (val < 0.1 || val > 10) {
        return(settings_err_tag("Must be between 0.1 and 10 Da"))
      }
      settings_ok_tag("Valid")
    })

    # Stores the modal's fields in a profile, NULL being the selected one. A
    # name not in use yet creates that profile and selects it.
    save_settings_fields <- function(profile = NULL) {
      # --- Output path ---
      path <- settings_dest_picked()
      if (!dir.exists(settings_dir)) {
        dir.create(settings_dir, recursive = TRUE)
      }
      new_dest <- list(path = path, enabled = nzchar(path))
      saveRDS(new_dest, dest_settings_file)
      dest_settings(new_dest)

      # --- Numeric defaults — only overwrite keys whose input passes validation.
      # Empty/invalid fields are left at their stored value (or built-in default).
      # Note: is.numeric(NA) is FALSE in R, so we use is.na() directly.
      current <- read_user_settings() # already NA-sanitised; contains stored or defaults
      ok <- function(v) !is.null(v) && !is.na(v)
      int_ok <- function(v) ok(v) && v == floor(v)

      pt <- input$settings_peak_tol
      if (ok(pt) && pt >= 0 && pt <= 20) {
        current$peak_tolerance <- pt
      }

      mm <- input$settings_max_mult
      if (int_ok(mm) && mm >= 1 && mm <= 20) {
        current$max_multiples <- mm
      }

      current$hit_preference <- hit_preference_rule(input$settings_hit_pref)

      pw <- input$settings_peakwindow
      if (int_ok(pw) && pw >= 1 && pw <= 500) {
        current$deconv_peakwindow <- pw
      }

      current$deconv_peaknorm <- as.numeric(input$settings_peaknorm)

      p2 <- input$settings_peakthresh
      if (ok(p2) && p2 >= 0 && p2 <= 1) {
        current$deconv_peakthresh <- p2
      }

      mb <- input$settings_massbins
      if (ok(mb) && mb >= 0.1 && mb <= 10) {
        current$deconv_massbins <- mb
      }

      # Paired fields: save the pair only when both individually valid AND ordered;
      # save each side independently when its counterpart is absent/invalid.
      sz <- input$settings_startz
      sz_ok <- int_ok(sz) && sz >= 1
      ez <- input$settings_endz
      ez_ok <- int_ok(ez) && ez >= 1
      if (sz_ok && ez_ok) {
        if (sz < ez) {
          current$deconv_startz <- sz
          current$deconv_endz <- ez
        }
      } else {
        if (sz_ok) {
          current$deconv_startz <- sz
        }
        if (ez_ok) current$deconv_endz <- ez
      }

      mn <- input$settings_minmz
      mn_ok <- int_ok(mn) && mn >= 1
      mx <- input$settings_maxmz
      mx_ok <- int_ok(mx) && mx >= 1
      if (mn_ok && mx_ok) {
        if (mn < mx) {
          current$deconv_minmz <- mn
          current$deconv_maxmz <- mx
        }
      } else {
        if (mn_ok) {
          current$deconv_minmz <- mn
        }
        if (mx_ok) current$deconv_maxmz <- mx
      }

      lb <- input$settings_masslb
      lb_ok <- int_ok(lb) && lb >= 1
      ub <- input$settings_massub
      ub_ok <- int_ok(ub) && ub >= 1
      if (lb_ok && ub_ok) {
        if (lb < ub) {
          current$deconv_masslb <- lb
          current$deconv_massub <- ub
        }
      } else {
        if (lb_ok) {
          current$deconv_masslb <- lb
        }
        if (ub_ok) current$deconv_massub <- ub
      }

      # A blank elution bound is a valid choice (open window), so it is saved as
      # NA rather than skipped -- otherwise a stored bound could never be cleared.
      ts <- input$settings_time_start
      te <- input$settings_time_end
      if (!ok(ts)) {
        ts <- NA_real_
      }
      if (!ok(te)) {
        te <- NA_real_
      }
      ts_ok <- is.na(ts) || (ts >= 0 && ts <= 100)
      te_ok <- is.na(te) || (te >= 0 && te <= 100)
      if (ts_ok && te_ok) {
        if (is.na(ts) || is.na(te) || ts < te) {
          current$deconv_time_start <- ts
          current$deconv_time_end <- te
        }
      } else {
        if (ts_ok) {
          current$deconv_time_start <- ts
        }
        if (te_ok) current$deconv_time_end <- te
      }

      current$deconv_keep_raw_output <- isTRUE(input$settings_keep_raw_output)

      inp <- trimws(
        if (!is.null(input$settings_input_path)) {
          input$settings_input_path
        } else {
          ""
        }
      )
      current$deconv_input_dir <- inp

      for (f in kinetics_fields) {
        kv <- input[[kinetics_input_id(f)]]
        if (kinetics_value_ok(f, kv)) {
          current[[f$key]] <- kv
        }
      }

      save_user_settings(current, profile)
    }

    shiny$observeEvent(input$save_settings, {
      # Saving now would write to the old profile while a new name is typed
      if (!is.null(profile_edit())) {
        show_toast(
          title = "Finish or cancel the change in the Profile row first.",
          text = NULL,
          type = "warning",
          timer = 4000,
          timerProgressBar = TRUE
        )
        return()
      }
      save_settings_fields()

      shiny$removeModal()
      shinyWidgets::show_toast(
        # Shown as HTML
        paste0(
          "Settings saved to profile ",
          htmltools::htmlEscape(active_settings_profile()),
          "."
        ),
        text = NULL,
        type = "success",
        timer = 3000,
        timerProgressBar = TRUE
      )
    })

    # Deconvolution sidebar server
    deconvolution_sidebar_vars <- deconvolution_sidebar$server(
      "deconvolution_pars",
      reset_button = reset_button,
      config_file = configfile,
      config_filename = config_filename,
      default_dest_path = shiny$reactive({
        s <- dest_settings()
        if (nzchar(s$path) && dir.exists(s$path)) s$path else NULL
      }),
      default_input_path = shiny$reactive({
        p <- read_user_settings()$deconv_input_dir
        if (length(p) == 1L && nzchar(p) && dir.exists(p)) p else NULL
      }),
      restore = restored$decon_sidebar
    )

    # Save default input folder when floppy button next to Input is clicked
    shiny$observeEvent(
      deconvolution_sidebar_vars$save_input_dir_clicked(),
      {
        p <- deconvolution_sidebar_vars$dir()
        if (
          length(p) == 1L &&
            nzchar(p) &&
            has_ms_extension(p)
        ) {
          shinyWidgets::show_toast(
            title = "Cannot save a sample as default input; pick the folder holding it.",
            text = NULL,
            type = "error",
            timer = 3000,
            timerProgressBar = TRUE
          )
        } else if (length(p) == 1L && nzchar(p) && dir.exists(p)) {
          update_user_setting("deconv_input_dir", p)
          shinyWidgets::show_toast(
            title = "Default input folder saved.",
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    # Settings opened from sidebar gear button — pre-fill with currently active path
    shiny$observeEvent(
      deconvolution_sidebar_vars$open_settings_clicked(),
      {
        open_settings_modal(
          initial_path = deconvolution_sidebar_vars$targetpath(),
          open_section = "general"
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    # Deconvolution process server
    deconvolution_main_vars <- deconvolution_main$server(
      "deconvolution_main",
      deconvolution_sidebar_vars,
      conversion_main_vars,
      reset_button = reset_button,
      config_file = configfile,
      restore = restored$decon_main
    )

    # Conversion sidebar server
    conversion_sidebar_vars <- conversion_sidebar$server(
      "conversion_sidebar",
      conversion_main_vars,
      deconvolution_main_vars,
      config_file = configfile,
      config_filename = config_filename,
      restore = restored$conv_sidebar
    )

    # Conversion main server
    conversion_main_vars <- conversion_main$server(
      "conversion_main",
      conversion_sidebar_vars,
      deconvolution_main_vars,
      config_file = configfile,
      config_apply_trigger = config_apply_trigger,
      restore = restored$conv_main
    )

    # State of the page for the one its tab opens next (session_restore.R)
    park_all <- function() {
      list(
        main = shiny$isolate(list(
          configfile = configfile(),
          config_filename = config_filename(),
          tab = input$tabs
        )),
        decon_sidebar = park_of(deconvolution_sidebar_vars),
        decon_main = park_of(deconvolution_main_vars),
        conv_sidebar = park_of(conversion_sidebar_vars),
        conv_main = park_of(conversion_main_vars)
      )
    }
    live_handle <- register_live(token, session, park_all)

    # Back on the main tab the page was on
    if (!is.null(restored$main$tab)) {
      bslib::nav_select("tabs", session = session, selected = restored$main$tab)
    }

    # Check update availability
    version_info <- get_kiwims_version()

    local_version <- unname(version_info["version"])
    release <- unname(version_info["date"])
    # No update known until GitHub answered, which the page does not wait for
    update <- shiny$reactiveVal(update_state(local_version))
    fetch_remote_version(function(remote) {
      # The page may be gone by now (a reload). Its reactives with it: touching
      # one would be an error outside any session, which stops KiwiMS.
      if (session$isClosed()) {
        return()
      }
      state <- update_state(local_version, remote)
      write_log(paste("KiwiMS version", local_version, "-", state$message))
      update(state)
    })

    output$update_button <- shiny$renderUI({
      shiny::tags$a(
        shiny$icon(update()$icon),
        update()$label
      )

      # shiny$actionButton(
      #   inputId = ns("open_update_modal"),
      #   label = label,
      #   icon = icon,
      #   class = "nav-link"
      # )
    })

    # Switch to the Conversion tab when user forwards
    shiny$observeEvent(deconvolution_main_vars$forward_deconvolution(), {
      bslib::nav_select(
        "tabs",
        session = session,
        "Conversion"
      )
    })

    # Switch back to Deconvolution module when user forwards
    shiny$observeEvent(conversion_main_vars$cancel_continuation(), {
      bslib::nav_select(
        "tabs",
        session = session,
        "Deconvolution"
      )
    })

    # Config Modal Window ----

    # Download handlers for the example config file, as .csv and as a
    # ready-formatted workbook (see write_example_config_xlsx)
    output$download_example_config <- shiny$downloadHandler(
      filename = "example_config.csv",
      content = function(file) {
        utils::write.csv2(example_config(), file, row.names = FALSE)
      }
    )

    output$download_example_config_xlsx <- shiny$downloadHandler(
      filename = "example_config.xlsx",
      content = function(file) {
        write_example_config_xlsx(file)
      }
    )

    # Modal body — three pages: "upload", "preview", "confirmed"
    output$config_modal_body <- shiny$renderUI({
      state <- config_modal_state()

      if (state == "upload") {
        shiny$div(
          class = "config-modal-body",
          shiny$tags$p(
            "Upload a semicolon- or comma-separated ",
            shiny$tags$b(".csv"),
            " or ",
            shiny$tags$b(".xlsx"),
            " file that maps your sample files to experimental metadata."
          ),
          shiny$tags$table(
            class = "config-ref-table",
            shiny$tags$thead(
              shiny$tags$tr(
                shiny$tags$th("Column"),
                shiny$tags$th("Required"),
                shiny$tags$th("Format / Notes")
              )
            ),
            shiny$tags$tbody(
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Sample")),
                shiny$tags$td(class = "config-col-required", "Yes"),
                shiny$tags$td("Unique identifier per row, no duplicates")
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Replicate")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Replicate series, e.g. R1, R2 \u00b7 at most 4 \u00b7 partial fill allowed"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Protein")),
                shiny$tags$td(class = "config-col-required", "Yes"),
                shiny$tags$td("Protein name, no empty values")
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Well")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Valid well plate ID up to 384-well format (A1\u2013P24) \u00b7 all filled or all empty"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Compound_Concentration")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Numeric, or a number with its unit (\u201c10 \u03bcM\u201d, \u201c10 uM\u201d) \u00b7 all filled or all empty \u00b7 displayed as \u201cConcentration\u201d"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Concentration_Unit")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "M \u00b7 mM \u00b7 \u03bcM (or uM) \u00b7 nM \u00b7 pM \u00b7 same value in every row \u00b7 preselects the Conc. Unit picker \u00b7 may be left out when the values carry their unit"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Incubation_Time")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Numeric, or a number with its unit (\u201c5 min\u201d, \u201c0.5 h\u201d) \u00b7 all filled or all empty \u00b7 displayed as \u201cTime\u201d"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Time_Unit")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "s \u00b7 min \u00b7 same value in every row \u00b7 preselects the Time Unit picker \u00b7 may be left out when the values carry their unit"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Compound_1 \u2013 Compound_5")),
                shiny$tags$td(class = "config-col-required", "Min. 1"),
                shiny$tags$td(
                  "Compound names \u00b7 no duplicates within a row"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(shiny$tags$code("Protein_Mass")),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Protein mass in Da \u00b7 several proteoforms separated by /"
                )
              ),
              shiny$tags$tr(
                shiny$tags$td(
                  shiny$tags$code("Compound_1_Mass \u2013 Compound_5_Mass")
                ),
                shiny$tags$td(class = "config-col-optional", "Optional"),
                shiny$tags$td(
                  "Mass shift in Da of the compound in the matching column \u00b7 several separated by /"
                )
              )
            )
          ),
          shiny$div(
            class = "config-upload-row",
            shiny$fileInput(
              ns("experiment_config"),
              label = NULL,
              placeholder = "Select .csv or .xlsx",
              accept = c(".csv", ".xlsx")
            ),
            shiny$downloadButton(
              ns("download_example_config_xlsx"),
              "Example .xlsx",
              class = "btn-sm btn-default"
            ),
            shiny$downloadButton(
              ns("download_example_config"),
              "Example .csv",
              class = "btn-sm btn-default"
            )
          ),
          shiny$uiOutput(ns("config_check"))
        )
      } else if (state == "preview") {
        df <- pending_config()
        n_compounds <- length(grep("^Compound_\\d+$", names(df)))
        shiny$div(
          class = "config-modal-body",
          shiny$tags$p(
            class = "config-preview-intro",
            "Please verify the table below matches your experiment layout.",
            " Confirm to activate this config across all modules."
          ),
          config_badge(
            "ok",
            "Valid",
            paste0(
              nrow(df),
              " samples \u00b7 ",
              n_compounds,
              " compound column(s)"
            )
          ),
          shiny$hr(class = "config-section-hr"),
          shiny$div(
            class = "config-table-scroll",
            shinycssloaders::withSpinner(
              shiny$tableOutput(ns("config_table")),
              type = 1,
              color = "#7777f9"
            )
          )
        )
      } else {
        df <- configfile()
        n_compounds <- length(grep("^Compound_\\d+$", names(df)))
        shiny$div(
          class = "config-modal-body",
          shiny$tags$p("A configuration file is currently active."),
          config_badge(
            "ok",
            "Active",
            paste0(
              nrow(df),
              " samples \u00b7 ",
              n_compounds,
              " compound column(s)"
            )
          ),
          shiny$tags$p(
            class = "config-filename-label",
            shiny$icon("file"),
            shiny$tags$span(class = "config-filename-text", config_filename())
          ),
          shiny$hr(class = "config-section-hr"),
          shiny$div(
            class = "config-table-scroll",
            shiny$tableOutput(ns("confirmed_config_table"))
          )
        )
      }
    })

    # "Apply to samples" footer button — only offered when the modal was opened
    # from the Conversion module. Follows the same sample table states
    # as the use_config button there; disabled with the reason as tooltip.
    config_apply_button <- function(id, label) {
      if (!isTRUE(config_modal_from_conversion())) {
        return(NULL)
      }
      block <- conversion_main_vars$config_apply_block()
      btn <- shiny$actionButton(
        ns(id),
        label,
        icon = config_icon(apply = TRUE),
        class = "btn btn-default config-apply-btn"
      )
      if (is.null(block)) {
        return(btn)
      }
      bslib$tooltip(
        shiny$div(class = "config-apply-btn-wrapper", shinyjs::disabled(btn)),
        block,
        placement = "top"
      )
    }

    # Modal footer — three states (always includes Dismiss)
    output$config_modal_footer <- shiny$renderUI({
      state <- config_modal_state()
      if (state == "upload") {
        shiny$modalButton("Dismiss")
      } else if (state == "preview") {
        shiny$tagList(
          shiny$actionButton(
            ns("confirm_config"),
            "Confirm",
            class = "btn btn-default"
          ),
          config_apply_button(
            "confirm_apply_config",
            "Confirm & Apply to Samples"
          ),
          shiny$modalButton("Dismiss")
        )
      } else {
        shiny$tagList(
          config_apply_button("apply_config", "Apply to Samples"),
          shiny$actionButton(
            ns("remove_config"),
            "Remove Config",
            class = "btn btn-default"
          ),
          shiny$modalButton("Dismiss")
        )
      }
    })

    # Preloaded modal bodies (defined here, referenced via uiOutput in showModal)
    output$licence_modal_body <- shiny$renderUI(licence_modal_body())
    output$unidec_modal_body <- shiny$renderUI(unidec_modal_body())
    output$update_modal_body <- shiny$renderUI({
      shiny$req(local_version, release)
      state <- update()
      update_modal_body(
        local_version,
        release,
        state$message,
        state$link,
        state$hint
      )
    })

    # Eagerly render all modal outputs even before the modal is opened
    shiny$outputOptions(output, "config_modal_body", suspendWhenHidden = FALSE)
    shiny$outputOptions(
      output,
      "config_modal_footer",
      suspendWhenHidden = FALSE
    )
    shiny$outputOptions(output, "licence_modal_body", suspendWhenHidden = FALSE)
    shiny$outputOptions(output, "unidec_modal_body", suspendWhenHidden = FALSE)
    shiny$outputOptions(output, "update_modal_body", suspendWhenHidden = FALSE)

    # Prepare config data frame for display: convert numeric cols to character
    # to prevent xtable rounding, drop all-empty columns, and rename display headers.
    config_table_df <- function(df) {
      for (col in intersect(
        c("Compound_Concentration", "Incubation_Time"),
        names(df)
      )) {
        if (is.numeric(df[[col]])) df[[col]] <- as.character(df[[col]])
      }
      empty_cols <- names(df)[sapply(names(df), function(col) {
        all(is.na(df[[col]]) | trimws(as.character(df[[col]])) == "")
      })]
      df <- df[, setdiff(names(df), empty_cols), drop = FALSE]
      names(df)[names(df) == "Compound_Concentration"] <- "Concentration"
      names(df)[names(df) == "Concentration_Unit"] <- "Conc. Unit"
      names(df)[names(df) == "Incubation_Time"] <- "Time"
      names(df)[names(df) == "Time_Unit"] <- "Time Unit"
      df
    }

    # Pending config table
    output$config_table <- shiny$renderTable(
      {
        shiny$req(pending_config())
        config_table_df(pending_config())
      },
      striped = TRUE,
      hover = FALSE,
      bordered = TRUE,
      spacing = "xs",
      na = ""
    )

    # Confirmed config table (no spinner needed)
    output$confirmed_config_table <- shiny$renderTable(
      {
        shiny$req(configfile())
        config_table_df(configfile())
      },
      striped = TRUE,
      hover = FALSE,
      bordered = TRUE,
      spacing = "xs",
      na = ""
    )

    # Validate on upload, then show the preview page
    shiny$observeEvent(input$experiment_config, {
      shiny$req(input$experiment_config)

      path <- input$experiment_config$datapath
      ext <- tolower(tools::file_ext(input$experiment_config$name))
      df <- tryCatch(read_config_file(path, ext), error = function(e) NULL)

      if (is.null(df)) {
        output$config_check <- shiny$renderUI(config_badge(
          "err",
          "Error",
          "Failed to read file."
        ))
        return()
      }
      if (nrow(df) == 0) {
        output$config_check <- shiny$renderUI(config_badge(
          "err",
          "Error",
          "File is empty."
        ))
        return()
      }

      df <- normalize_colnames(df)
      df <- normalize_config_units(df)
      issues <- validate_config(df)

      if (length(issues) > 0) {
        output$config_check <- shiny$renderUI(
          config_badge("err", paste(length(issues), "issue(s)"), issues)
        )
        return()
      }

      # Clear pending first, switch UI (flush 1 → DOM element created with spinner),
      # then set data in the next flush so the spinner is visible.
      pending_config(NULL)
      pending_config_name(input$experiment_config$name)
      config_modal_state("preview")
      df_captured <- df
      session$onFlushed(
        function() {
          pending_config(df_captured)
        },
        once = TRUE
      )
    })

    # Confirm — write to configfile, store filename, close modal, toast
    commit_pending_config <- function() {
      configfile(pending_config())
      config_filename(pending_config_name())
      pending_config(NULL)
      pending_config_name(NULL)
      shiny$removeModal()
    }

    shiny$observeEvent(input$confirm_config, {
      commit_pending_config()
      show_toast(
        "Config saved!",
        text = NULL,
        type = "success",
        timer = 2000,
        timerProgressBar = TRUE
      )
    })

    # Confirm & Apply — as Confirm, then autofill the samples table exactly as
    # the use_config button of the Conversion module does
    shiny$observeEvent(input$confirm_apply_config, {
      shiny$req(is.null(conversion_main_vars$config_apply_block()))
      commit_pending_config()
      config_apply_trigger(config_apply_trigger() + 1L)
      show_toast(
        "Config saved and applied to samples!",
        text = NULL,
        type = "success",
        timer = 2000,
        timerProgressBar = TRUE
      )
    })

    # Apply — autofill the samples table from the already active config
    shiny$observeEvent(input$apply_config, {
      shiny$req(!is.null(configfile()))
      shiny$req(is.null(conversion_main_vars$config_apply_block()))
      config_apply_trigger(config_apply_trigger() + 1L)
      shiny$removeModal()
      show_toast(
        "Config applied to samples!",
        text = NULL,
        type = "success",
        timer = 2000,
        timerProgressBar = TRUE
      )
    })

    # Cancel — discard pending, close modal
    shiny$observeEvent(input$cancel_config, {
      pending_config(NULL)
      pending_config_name(NULL)
      shiny$removeModal()
    })

    # Remove — clear confirmed config, reset check output, switch to upload page
    shiny$observeEvent(input$remove_config, {
      configfile(NULL)
      config_filename(NULL)
      pending_config(NULL)
      pending_config_name(NULL)
      output$config_check <- shiny$renderUI(NULL)
      config_modal_state("upload")
      show_toast(
        "Config removed",
        text = NULL,
        type = "warning",
        timer = 3000,
        timerProgressBar = TRUE
      )
    })

    # Shared helper — opens the config modal (used by the sidebar shortcuts)
    open_config_modal <- function(force_upload = FALSE, from_conversion = FALSE) {
      config_modal_from_conversion(from_conversion)
      pending_config(NULL)
      pending_config_name(NULL)
      output$config_check <- shiny$renderUI(NULL)
      if (!force_upload && !is.null(configfile())) {
        config_modal_state("confirmed")
      } else {
        config_modal_state("upload")
      }
      shiny$showModal(
        shiny$div(
          class = "unidec-modal help-modal config-modal",
          shiny$modalDialog(
            title = shiny$tagList(config_icon(), " Experiment Configuration"),
            size = "l",
            easyClose = TRUE,
            shiny$uiOutput(ns("config_modal_body")),
            footer = shiny$uiOutput(ns("config_modal_footer"))
          )
        )
      )
    }

    # Open modal via deconvolution sidebar shortcut
    shiny$observeEvent(
      deconvolution_sidebar_vars$open_config_clicked(),
      {
        open_config_modal()
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    # Open modal via conversion sidebar shortcut
    shiny$observeEvent(
      conversion_sidebar_vars$open_config_clicked(),
      {
        open_config_modal(from_conversion = TRUE)
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    # Licence Modal Window ----
    shiny::observeEvent(input$licence, {
      shiny$showModal(
        shiny$div(
          class = "unidec-modal",
          shiny$modalDialog(
            title = "End-User License Agreement (GPL v3)",
            size = "l",
            easyClose = TRUE,
            shiny$uiOutput(ns("licence_modal_body")),
            footer = shiny$modalButton("Dismiss")
          )
        )
      )
    })

    # Unidec Modal Window ----
    shiny::observeEvent(input$unidec_click, {
      shiny$showModal(
        shiny$div(
          class = "unidec-modal",
          shiny$modalDialog(
            title = "UniDec - Acknowledgement",
            size = "l",
            easyClose = TRUE,
            shiny$uiOutput(ns("unidec_modal_body")),
            footer = shiny$modalButton("Dismiss")
          )
        )
      )
    })

    # Update modal
    shiny$observeEvent(input$open_update_modal, {
      shiny$showModal(
        shiny$div(
          class = "start-modal",
          shiny$modalDialog(
            title = "Version and Update",
            easyClose = TRUE,
            shiny$uiOutput(ns("update_modal_body")),
            footer = shiny$modalButton("Dismiss")
          )
        )
      )
    })

    session$onFlushed(
      function() {
        waiter_hide()
      },
      once = TRUE
    )
  })
}
