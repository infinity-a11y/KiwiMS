// The 3D structure viewers of a campaign: what their colours mean, and how a
// picture gets out of them.
//
// Two jobs, both of which have to happen in the browser because that is where
// the scene exists. NGL draws into a WebGL context; R never sees a pixel of
// it, and never sees which colour NGL gave a chain either.
//
//   kiwiStructureLegend    asks what a colour scheme is doing to THIS
//                          structure and reports it back to Shiny, so the
//                          legend is read off the drawing rather than
//                          guessed from a table that goes stale.
//   kiwiStructureSnapshot  renders the current camera to a PNG in the asked
//                          theme, paints the legend onto it and downloads
//                          it, then puts the viewer back as it was.
//
// Everything here is restorative: a snapshot changes the live stage for as
// long as it takes to grab the pixels and then undoes every change, because
// the operator did not ask for their screen to change when they asked for a
// file.

(function () {
  'use strict';

  // Secondary structure: NGL's one-letter codes, collapsed to the four
  // classes anyone reads off a cartoon. 'g' and 'i' are the 3-10 and pi
  // helices, which are helices; 'b' is a lone beta bridge, which is sheet.
  var SSTRUC = {
    h: 'Helix', g: 'Helix', i: 'Helix',
    e: 'Sheet', b: 'Sheet',
    t: 'Turn', s: 'Turn',
    l: 'Coil', '': 'Coil'
  };

  // Kyte-Doolittle hydropathy. Used ONLY to order the colours NGL produced
  // into a gradient that runs the way the label says; the colours themselves
  // are still NGL's. A residue NGL colours but this does not know keeps its
  // colour and sits at the hydrophilic end.
  var HYDROPATHY = {
    ILE: 4.5, VAL: 4.2, LEU: 3.8, PHE: 2.8, CYS: 2.5, MET: 1.9, ALA: 1.8,
    GLY: -0.4, THR: -0.7, SER: -0.8, TRP: -0.9, TYR: -1.3, PRO: -1.6,
    HIS: -3.2, GLU: -3.5, GLN: -3.5, ASP: -3.5, ASN: -3.5, LYS: -3.9,
    ARG: -4.5
  };

  // How each scheme is read. 'key' turns an atom into the thing the legend
  // names; 'value' turns it into the number a gradient is ordered by.
  var SCHEMES = {
    chainname: {
      title: 'Chain', kind: 'discrete',
      key: function (ap) { return ap.chainname || '?'; },
      label: function (k) { return 'Chain ' + k; }
    },
    sstruc: {
      title: 'Secondary structure', kind: 'discrete',
      key: function (ap) { return SSTRUC[ap.sstruc] || 'Coil'; },
      label: function (k) { return k; },
      order: ['Helix', 'Sheet', 'Turn', 'Coil']
    },
    element: {
      title: 'Element', kind: 'discrete',
      key: function (ap) { return (ap.element || '?').toUpperCase(); },
      label: function (k) { return k; }
    },
    residueindex: {
      title: 'Residue', kind: 'gradient',
      value: function (ap) { return ap.residueIndex; },
      ends: function () { return ['N-terminus', 'C-terminus']; }
    },
    bfactor: {
      title: 'B-factor', kind: 'gradient',
      value: function (ap) { return ap.bfactor; },
      ends: function (lo, hi) { return [round1(lo), round1(hi)]; }
    },
    hydrophobicity: {
      title: 'Hydrophobicity', kind: 'gradient',
      value: function (ap) {
        var v = HYDROPATHY[(ap.resname || '').toUpperCase()];
        return v === undefined ? -4.5 : v;
      },
      ends: function () { return ['Hydrophilic', 'Hydrophobic']; }
    }
  };

  function round1(x) {
    return (Math.round(x * 10) / 10).toString();
  }

  function hex(int) {
    var s = (int & 0xffffff).toString(16);
    return '#' + '000000'.slice(s.length) + s;
  }

  function getStage(id) {
    var widget = window.HTMLWidgets && HTMLWidgets.find('#' + id);
    if (!widget || typeof widget.getStage !== 'function') return null;
    var stage = widget.getStage();
    return stage || null;
  }

  // The first loaded structure component. Both campaign viewers draw exactly
  // one, so there is no ambiguity to resolve.
  function getStructure(stage) {
    var comp = (stage.compList || []).filter(function (c) {
      return c && c.structure;
    })[0];
    return comp ? comp.structure : null;
  }

  // Walk at most `cap` atoms, evenly spread, asking the scheme's own
  // colormaker what colour each one got. Every structure answers in well
  // under a frame; a 100,000-atom virus would not, hence the cap.
  function sampleAtoms(structure, scheme, visit) {
    var maker;
    try {
      maker = NGL.ColormakerRegistry.getScheme({
        scheme: scheme, structure: structure
      });
    } catch (err) {
      return false;
    }
    if (!maker || typeof maker.atomColor !== 'function') return false;

    var total = structure.atomCount;
    var cap = 20000;
    var step = Math.max(1, Math.ceil(total / cap));
    var ap = structure.getAtomProxy();
    for (var i = 0; i < total; i += step) {
      ap.index = i;
      var colour;
      try {
        colour = maker.atomColor(ap);
      } catch (err) {
        continue;
      }
      visit(ap, hex(colour));
    }
    return true;
  }

  function discreteLegend(structure, scheme, spec) {
    var seen = Object.create(null);
    var ok = sampleAtoms(structure, scheme, function (ap, colour) {
      var k = spec.key(ap);
      if (seen[k] === undefined) seen[k] = colour;
    });
    if (!ok) return null;

    var keys = Object.keys(seen);
    if (spec.order) {
      keys.sort(function (a, b) {
        return spec.order.indexOf(a) - spec.order.indexOf(b);
      });
    } else {
      keys.sort();
    }
    // Past a dozen swatches a legend stops being read, and every scheme
    // that gets here has few categories in practice. Say so rather than
    // run off the bottom of the card.
    var cut = keys.length > 12;
    if (cut) keys = keys.slice(0, 12);

    var entries = keys.map(function (k) {
      return { label: spec.label(k), color: seen[k] };
    });
    if (cut) entries.push({ label: '\u2026', color: 'transparent' });
    return { title: spec.title, kind: 'discrete', entries: entries };
  }

  // A gradient is reported as a ramp of colours plus the two labels that say
  // which end is which. It used to be five swatches with the middle three
  // labelled '' -- which drew three blank rows and read as a bug, because
  // from the outside it is one. A ramp is what the scheme actually does.
  function gradientLegend(structure, scheme, spec) {
    var points = [];
    var ok = sampleAtoms(structure, scheme, function (ap, colour) {
      var v = spec.value(ap);
      if (typeof v === 'number' && isFinite(v)) points.push([v, colour]);
    });
    if (!ok || !points.length) return null;

    points.sort(function (a, b) { return a[0] - b[0]; });
    var lo = points[0][0];
    var hi = points[points.length - 1][0];
    var ends = spec.ends(lo, hi);

    // One value throughout -- every B-factor zero, say, which is what a
    // predicted or a stripped structure carries. There is no range to ramp
    // over, and a bar labelled "0" at both ends says nothing. One swatch and
    // the value it stands for is the whole truth.
    if (!(hi > lo)) {
      return {
        title: spec.title, kind: 'discrete',
        entries: [{ label: String(ends[0]), color: points[0][1] }]
      };
    }

    var steps = 32;
    var stops = [];
    for (var i = 0; i < steps; i++) {
      stops.push(points[Math.round((points.length - 1) * (i / (steps - 1)))][1]);
    }
    return {
      title: spec.title, kind: 'gradient', stops: stops,
      from: String(ends[0]), to: String(ends[1])
    };
  }

  Shiny.addCustomMessageHandler('kiwiStructureLegend', function (msg) {
    var reply = null;
    var stage = getStage(msg.id);
    var spec = SCHEMES[msg.scheme];
    if (stage && spec) {
      var structure = getStructure(stage);
      if (structure) {
        reply = spec.kind === 'discrete'
          ? discreteLegend(structure, msg.scheme, spec)
          : gradientLegend(structure, msg.scheme, spec);
      }
    }
    Shiny.setInputValue(msg.id + '_scheme_legend', reply,
                        { priority: 'event' });
  });

  // ---- The snapshot --------------------------------------------------

  function saveBlob(blob, name) {
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = name;
    document.body.appendChild(a);
    a.click();
    document.body.removeChild(a);
    setTimeout(function () { URL.revokeObjectURL(url); }, 10000);
  }

  // Draw the same legend the card shows onto the exported bitmap. It cannot
  // come from the DOM: makeImage() renders the WebGL canvas alone, and an
  // overlay is not part of it.
  function paintLegend(ctx, groups, scale, width, height) {
    if (!groups || !groups.length) return;

    var pad = 10 * scale;
    var size = 13 * scale;
    var line = size * 1.5;
    var gap = size * 0.5;
    var box = size * 0.8;

    // A gradient takes a bar and a row of end labels; a class list takes one
    // row per class. Measured the same way either way, so the panel is the
    // size of what goes in it.
    var barW = 90 * scale;

    ctx.font = '600 ' + size + 'px system-ui, sans-serif';
    var w = 0;
    var rows = 0;
    groups.forEach(function (g) {
      w = Math.max(w, ctx.measureText(g.title).width);
      rows += 1;
    });
    ctx.font = size + 'px system-ui, sans-serif';
    groups.forEach(function (g) {
      if (g.kind === 'gradient') {
        w = Math.max(w, barW, ctx.measureText(g.from).width +
                                ctx.measureText(g.to).width + gap * 2);
        rows += 2;
        return;
      }
      (g.entries || []).forEach(function (e) {
        w = Math.max(w, box + gap + ctx.measureText(e.label).width);
        rows += 1;
      });
    });

    var panelW = w + 2 * pad;
    var panelH = rows * line + 2 * pad - (line - size) + gap * groups.length;
    var x = pad;
    var y = height - panelH - pad;

    ctx.fillStyle = 'rgba(255,255,255,0.82)';
    ctx.strokeStyle = 'rgba(20,21,31,0.2)';
    ctx.lineWidth = Math.max(1, scale);
    if (typeof ctx.roundRect === 'function') {
      ctx.beginPath();
      ctx.roundRect(x, y, panelW, panelH, 5 * scale);
      ctx.fill();
      ctx.stroke();
    } else {
      ctx.fillRect(x, y, panelW, panelH);
      ctx.strokeRect(x, y, panelW, panelH);
    }

    var cursor = y + pad + size;
    ctx.textBaseline = 'alphabetic';
    groups.forEach(function (g) {
      ctx.fillStyle = '#14151f';
      ctx.font = '600 ' + size + 'px system-ui, sans-serif';
      ctx.fillText(g.title, x + pad, cursor);
      cursor += line;
      ctx.font = size + 'px system-ui, sans-serif';

      if (g.kind === 'gradient') {
        var ramp = ctx.createLinearGradient(x + pad, 0, x + pad + w, 0);
        g.stops.forEach(function (c, i) {
          ramp.addColorStop(i / (g.stops.length - 1), c);
        });
        ctx.fillStyle = ramp;
        ctx.fillRect(x + pad, cursor - box, w, box);
        ctx.strokeStyle = 'rgba(20,21,31,0.25)';
        ctx.strokeRect(x + pad, cursor - box, w, box);
        cursor += line;
        ctx.fillStyle = '#14151f';
        ctx.textAlign = 'left';
        ctx.fillText(g.from, x + pad, cursor);
        ctx.textAlign = 'right';
        ctx.fillText(g.to, x + pad + w, cursor);
        ctx.textAlign = 'left';
        cursor += line + gap;
        return;
      }

      g.entries.forEach(function (e) {
        if (e.color !== 'transparent') {
          ctx.fillStyle = e.color;
          ctx.fillRect(x + pad, cursor - box, box, box);
          ctx.strokeStyle = 'rgba(20,21,31,0.25)';
          ctx.strokeRect(x + pad, cursor - box, box, box);
        }
        ctx.fillStyle = '#14151f';
        ctx.fillText(e.label, x + pad + box + gap, cursor);
        cursor += line;
      });
      cursor += gap;
    });
  }

  Shiny.addCustomMessageHandler('kiwiStructureSnapshot', function (msg) {
    var stage = getStage(msg.id);
    if (!stage) return;

    // What has to go back afterwards. The operator's screen is not the
    // export's workspace, so everything touched here is recorded first.
    var before = { background: stage.parameters.backgroundColor.getHexString() };
    var colours = msg.colors || {};
    var names = Object.keys(colours);
    var reprBefore = {};
    names.forEach(function (name) {
      var repr = stage.getRepresentationsByName(name);
      // list[0] is the representation element; its own parameters carry the
      // colour that was set on it.
      var first = repr && repr.list && repr.list[0];
      if (first && first.repr && first.repr.getColorParams) {
        reprBefore[name] = first.repr.getColorParams().value;
      }
    });

    function restore() {
      stage.setParameters({ backgroundColor: '#' + before.background });
      names.forEach(function (name) {
        if (reprBefore[name] === undefined) return;
        stage.getRepresentationsByName(name)
          .setParameters({ color: reprBefore[name] });
      });
    }

    if (msg.background) {
      stage.setParameters({ backgroundColor: msg.background });
    }
    names.forEach(function (name) {
      stage.getRepresentationsByName(name)
        .setParameters({ color: colours[name] });
    });

    var params = {
      factor: msg.scale || 2,
      antialias: true,
      trim: false,
      transparent: !!msg.transparent
    };

    // Everything above queued work on the stage, and makeImage() waits for
    // NGL's task counter to reach zero before it renders. Called in the same
    // tick it can wait on a counter that the changes just raised and that
    // nothing will lower until the browser has painted -- the export hangs
    // with no error, which is exactly what it did. NGLVieweR's own snapShot
    // handler yields first for this reason; so does this one.
    //
    // pendingSnapshots is read by NGLVieweR's renderingDone(): without it
    // the widget reports the scene as finished while the image is still
    // being made.
    stage.pendingSnapshots = (stage.pendingSnapshots || 0) + 1;
    var done = function () {
      stage.pendingSnapshots--;
      restore();
    };

    setTimeout(function () {
    stage.makeImage(params).then(function (blob) {
      if (!msg.legend || !msg.legend.length) {
        saveBlob(blob, msg.fileName);
        return null;
      }
      return createImageBitmap(blob).then(function (bitmap) {
        var canvas = document.createElement('canvas');
        canvas.width = bitmap.width;
        canvas.height = bitmap.height;
        var ctx = canvas.getContext('2d');
        ctx.drawImage(bitmap, 0, 0);
        paintLegend(ctx, msg.legend, msg.scale || 2,
                    canvas.width, canvas.height);
        bitmap.close();
        return new Promise(function (resolve) {
          canvas.toBlob(function (out) {
            saveBlob(out || blob, msg.fileName);
            resolve(null);
          }, 'image/png');
        });
      });
    }).catch(function (err) {
      console.error('KiwiMS: structure export failed: ' +
                    (err && err.message ? err.message : err));
    }).then(done, done);
    }, 10);
  });
})();
