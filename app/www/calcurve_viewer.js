// ------------------------------------------------------------------------------------------- //
// The calibration curve of one compound (QuaNTA 4.4: app, internal report and tutorial). One plot
// with two modes:
// - "Calibration inspection": all calibration points (also Cal0, out of range, above the ULOQ),
//   coloured by their role, one symbol per batch;
// - "Final calibration model": the fitted curve, the calibration points it was fitted on, and the
//   QCs and study samples on it (QCs in one colour, study samples by class; values replaced by the
//   LOD/LLOQ rules as open circles).
// Both with the LOD / LLOQ (grey) and ULOQ (olive) areas, the labels of the limits and the
// parameters of the curve (chips). The data of all compounds and curves ("views": a batch, the
// global curve, ...) is given once (`calib_viewer_data()` in projlib/show.R); switching compounds,
// curves, modes or log axes is done here, without the server.
//
//   var v = QuantaCalViewer(element, data, options);
//   v.show(i); v.setMode("inspect" | "final"); v.setLog(true | false); v.setData(data); v.redraw();
//   v.toggleGlobal();
//
// The view shown is the batch's (`data.default_view`; without it, a "Batch" choice of the views,
// e.g. the internal report). The globe button (key G) shows the global curve (`data.global_view`)
// instead, at the same zoom; a new batch turns it off again. An "IS" badge after the name gives the
// compound's `is` text on hover (the IS of Closest RT, the RT range of the IS for LOESS).
//
// Options: `nav` (a search box, the compound list and previous / next buttons: the internal report
// and the tutorial; in the app, table 4.1 chooses the compound), `keys` (left / right: the mode;
// with `nav` also up / down: the compound), `height` (of the plot, in pixels).
// ------------------------------------------------------------------------------------------- //
(function (global) {
  "use strict";

  var OKABE = { orange: "#E69F00", green: "#009E73", blue: "#0072B2", vermillion: "#D55E00" };
  // The role of a calibration point (inspection mode), in the order of the legend
  var TYPE_COLORS = {
    "Within limits": OKABE.green, "Above the ULOQ": "#999933", "LOD = LLOQ": OKABE.orange,
    "Out-of-range": "gray", "Cal0": OKABE.vermillion, "LOD": OKABE.blue
  };
  // The labels and lines of the limits
  var LIMIT = { lod: "#0072B2", lloq: "#AA3377", lod_lloq: "#E69F00", uloq: "#7A7A1F" };
  var SYMBOLS = ["circle", "triangle-up", "square", "diamond", "star", "cross", "x", "hexagon",
                 "triangle-down", "pentagon", "hourglass", "bowtie"];
  var MODES = { inspect: "Calibration inspection", final: "Final calibration model" };

  // The look of the controls, the same in the app, the report and the tutorial
  var CSS = [
    ".qcv { font-family: Lato, 'Segoe UI', sans-serif; }",
    ".qcv-nav { display: flex; gap: 6px; align-items: center; flex-wrap: wrap; margin: 0 0 8px; }",
    ".qcv-nav input, .qcv-nav select, .qcv-view select { font: inherit; padding: 3px 6px; border: 1px solid #D0D5DD; border-radius: 6px; background: #fff; }",
    ".qcv-nav select { max-width: 360px; }",
    ".qcv-nav button { font: inherit; border: 1px solid #D0D5DD; background: #fff; border-radius: 6px; padding: 2px 8px; cursor: pointer; }",
    ".qcv-bar { display: flex; gap: 14px; flex-wrap: wrap; align-items: center; margin-bottom: 4px; }",
    ".qcv-group { display: inline-flex; border: 1px solid #D0D5DD; border-radius: 8px; overflow: hidden; }",
    ".qcv-group button { font: inherit; font-size: .9rem; border: 0; background: #fff; padding: 5px 12px; cursor: pointer; color: #1F2A44; }",
    ".qcv-group button + button { border-left: 1px solid #D0D5DD; }",
    ".qcv-group button.on { background: #1A0DF2; color: #fff; }",
    ".qcv-log { cursor: pointer; user-select: none; margin: 0; font-weight: normal; } .qcv-log input { vertical-align: middle; margin: 0 4px 0 0; }",
    ".qcv-view { margin: 0; font-weight: normal; }",
    ".qcv-chips { margin: 8px 0 0; font-size: .9rem; min-height: 1.6em; }",
    ".qcv-chip { display: inline-block; background: #EEF4FE; border-radius: 4px; padding: 1px 7px; margin: 0 6px 3px 0; }",
    ".qcv-chip.warn { background: #FDECEA; color: #c23636; font-weight: 600; }",
    ".qcv-chip.kept { background: #FFF1D6; color: #8A5300; font-weight: 600; }",
    ".qcv-params { min-height: 1.6em; }",
    ".qcv-notes { margin-top: 2px; }",
    // A key shown next to a control, as the app's `.q-key-hint` (e.g. [N] on page 4)
    ".qcv-key { display: inline-block; margin-left: 6px; padding: 0 5px; border: 1px solid #D0D5DD; border-bottom-width: 2px; border-radius: 4px; font-size: .75em; font-weight: 600; color: #667085; line-height: 1.4; vertical-align: 1px; }",
    ".qcv-msg { color: #667085; padding: 40px 0; text-align: center; font-size: 1.1rem; }",
    // The globe button (global curve): blue ring when on, grey when not available
    ".qcv-gwrap { display: inline-flex; align-items: center; }",
    // Pressed and held (www: pointer events): only the blue ring, never the browser's focus outline
    ".qcv-global { border: 0; background: none; padding: 0; line-height: 0; border-radius: 50%; cursor: pointer; outline: none; touch-action: none; -webkit-tap-highlight-color: transparent; }",
    ".qcv-global:focus, .qcv-global:focus-visible, .qcv-global:active { outline: none; box-shadow: none; }",
    ".qcv-global.on, .qcv-global.on:focus, .qcv-global.on:focus-visible, .qcv-global:focus-visible:not(:disabled) { box-shadow: 0 0 0 3px #1A0DF2; }",
    ".qcv-global:disabled { opacity: .35; filter: grayscale(1); cursor: default; }",
    // The plot with the IS badge on it, right after the title
    ".qcv-plotwrap { position: relative; }",
    ".qcv-is { position: absolute; z-index: 2; display: none; align-items: center; justify-content: center; width: 20px; height: 20px; border-radius: 50%; border: 1.5px solid #1A0DF2; color: #1A0DF2; background: #fff; font: 700 9px/1 Lato, sans-serif; cursor: help; box-sizing: border-box; }",
    // Its box: below the badge, about as wide as high; the RTs in a small table, side by side
    ".qcv-is-tip { display: none; position: absolute; top: 24px; left: -10px; width: max-content; max-width: 240px; padding: 8px 10px; background: #fff; color: #0D121C; border: 1px solid #C9CEDA; border-radius: 6px; box-shadow: 0 4px 14px rgba(13, 18, 28, .15); font: 400 12.5px/1.4 Lato, sans-serif; text-align: left; cursor: default; }",
    ".qcv-is:hover .qcv-is-tip, .qcv-is:focus .qcv-is-tip { display: block; }",
    ".qcv-is-tip b { display: block; margin-bottom: 4px; overflow-wrap: anywhere; }",
    ".qcv-is-tip table { border-collapse: collapse; margin: 0 0 4px; }",
    ".qcv-is-tip td { padding: 1px 10px 1px 0; white-space: nowrap; }",
    ".qcv-is-tip td + td { text-align: right; font-variant-numeric: tabular-nums; }",
    ".qcv-is-tip tr:first-child td { color: #667085; font-size: 11px; }",
    ".qcv-is-tip div { color: #475467; }"
  ].join("\n");
  // The globe of the global curve (as the note icon of table 4.1), 36 px
  var GLOBE = '<svg xmlns="http://www.w3.org/2000/svg" width="36" height="36" viewBox="0 0 24 24" aria-hidden="true">' +
    '<circle cx="12" cy="12" r="11" fill="#0072B2"/><g fill="none" stroke="#fff" stroke-width="1.6"><circle cx="12" cy="12" r="6.5"/>' +
    '<ellipse cx="12" cy="12" rx="2.8" ry="6.5"/><path d="M5.5 12h13"/></g></svg>';
  function addStyle() {
    if (document.getElementById("qcv-style")) return;
    var s = document.createElement("style");
    s.id = "qcv-style";
    s.textContent = CSS;
    document.head.appendChild(s);
  }

  function num(x) {
    if (x === null || x === undefined || !isFinite(x)) return "–";
    var a = Math.abs(x);
    return (a !== 0 && (a >= 1e5 || a < 1e-3)) ? x.toExponential(3).replace("e+", "E+").replace("e-", "E-")
                                              : String(+x.toPrecision(4));
  }
  function finite(x) { return x !== null && x !== undefined && isFinite(x); }
  function idx(n) { var o = []; for (var i = 0; i < n; i++) o.push(i); return o; }
  function pick(arr, k) { return k.map(function (j) { return arr[j]; }); }
  function esc(s) { return String(s).replace(/[&<>"]/g, function (c) { return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]; }); }

  // Grey areas below the LLOQ and below the LOD (darker). Shapes are placed by the concentration
  // also on log axes (plotly.js 2.11; log10 values are misplaced there)
  function lloxShapes(lod, lloq, xs, log) {
    var pos = xs.filter(function (x) { return finite(x) && x > 0; });
    var from = log ? Math.min.apply(null, pos.concat([lod, lloq].filter(finite))) / 10 : 0;
    var shade = function (x1) {
      return { type: "rect", xref: "x", yref: "paper", x0: from, x1: x1, y0: 0, y1: 1, layer: "below",
               fillcolor: "rgba(64,64,64,0.25)", line: { width: 0 } };
    };
    var out = [];
    if (finite(lloq) && isFinite(from)) out.push(shade(lloq));
    if (finite(lod) && isFinite(from)) out.push(shade(lod));
    return out;
  }
  // The olive area above the ULOQ, to the highest concentration shown, and a dashed line at it
  function uloqShapes(uloq, xs) {
    if (!finite(uloq)) return [];
    var xmax = Math.max.apply(null, xs.filter(finite));
    var out = [];
    if (isFinite(xmax) && xmax > uloq) {
      out.push({ type: "rect", xref: "x", yref: "paper", x0: uloq, x1: xmax, y0: 0, y1: 1, layer: "below",
                 fillcolor: "rgba(153,153,51,0.15)", line: { width: 0 } });
    }
    out.push({ type: "line", xref: "x", yref: "paper", x0: uloq, x1: uloq, y0: 0, y1: 1,
               line: { color: "#999933", width: 1.5, dash: "dash" } });
    return out;
  }
  // Dotted lines and coloured labels of the LOD and LLOQ (one when they are the same level) and
  // the label of the ULOQ. Annotations are placed by the log10 of the concentration on log axes
  function limitMarks(lod, lloq, uloq, log) {
    var ok = function (x) { return finite(x) && (!log || x > 0); };
    var shapes = [], ann = [];
    var mark = function (x, text, col, right, y, line) {
      if (line) shapes.push({ type: "line", xref: "x", yref: "paper", x0: x, x1: x, y0: 0, y1: 1,
                              line: { color: col, width: 1.2, dash: "dot" } });
      ann.push({ x: log ? Math.log10(x) : x, y: y, xref: "x", yref: "paper", text: "<b>" + text + "</b>",
                 showarrow: false, xanchor: right ? "left" : "right", yanchor: "top", xshift: right ? 3 : -3,
                 font: { color: col, size: 12 }, bgcolor: "rgba(255,255,255,0.75)", borderpad: 1 });
    };
    if (ok(lod) && ok(lloq) && lod === lloq) {
      mark(lloq, "LOD = LLOQ", LIMIT.lod_lloq, false, 0.99, true);
    } else {
      if (ok(lloq)) mark(lloq, "LLOQ", LIMIT.lloq, false, 0.99, true);
      if (ok(lod)) mark(lod, "LOD", LIMIT.lod, false, 0.91, true);
    }
    if (ok(uloq)) mark(uloq, "ULOQ", LIMIT.uloq, true, 0.99, false);
    return { shapes: shapes, annotations: ann };
  }
  // The name of the compound as the plot title, left-aligned as in the other figures (3.5, 4.5,
  // 4.6). The state of its curve (not valid, global curve used, removed) is in the chips above
  function titleBand(title) {
    return { title: { text: esc(title), x: 0.02 }, shapes: [], annotations: [] };
  }
  // The fitted curve from its coefficients (signal = b0 + b1 x (+ b2 x²); fitted in log scale
  // (`loglog`): ln(signal) = b0 + b1 ln(conc), a straight line on log axes), from the start of the
  // curve (LLOQ) to its top. `log`: log axes (points evenly spaced in log scale)
  function curvePoints(e, log, loglog) {
    var cf = e.coef, from = finite(e.lloq) ? e.lloq : e.min, to = e.top;
    if (!cf || !cf.length || !finite(from) || !finite(to) || from <= 0 && (log || loglog) || to <= from) return null;
    var xs = [], n = 120, i;
    if (log || loglog) {
      for (i = 0; i < n; i++) xs.push(Math.exp(Math.log(from) + (Math.log(to) - Math.log(from)) * i / (n - 1)));
    } else {
      // Evenly spaced, and more points at the start (the bend of a quadratic curve near the LLOQ)
      for (i = 0; i < 100; i++) xs.push(from + (to - from) * i / 99);
      var to2 = Math.min(from * 10, to);
      for (i = 1; i < 39; i++) xs.push(from + (to2 - from) * i / 39);
      xs.sort(function (a, b) { return a - b; });
    }
    var ys = xs.map(function (x) {
      var xx = loglog ? Math.log(x) : x;
      var y = cf[0] + cf[1] * xx + (cf.length > 2 ? cf[2] * xx * xx : 0);
      return loglog ? Math.exp(y) : y;
    });
    return { x: xs, y: ys };
  }

  function QuantaCalViewer(el, data, opts) {
    opts = opts || {};
    addStyle();
    // `batchView`: the view of the batch shown; `global`: the global curve shown instead (globe)
    var state = { i: 0, mode: opts.mode || "inspect", log: !!data.log_scale, view: null,
                  batchView: data.default_view || null, global: false };
    var pendingZoom = null;   // The axis ranges kept for the next drawing (globe on / off)
    el.innerHTML = "";
    el.classList.add("qcv");
    var bar = document.createElement("div");
    bar.className = "qcv-bar";
    var chips = document.createElement("div");
    chips.className = "qcv-chips";
    var plotWrap = document.createElement("div");
    plotWrap.className = "qcv-plotwrap";
    var plot = document.createElement("div");
    plot.className = "qcv-plot";
    var isBadge = document.createElement("span");
    isBadge.className = "qcv-is";
    isBadge.textContent = "IS";
    isBadge.tabIndex = 0;
    // Its box on hover (or focus): a small table, `compounds[].is` (HTML, show.R `is_badge_text()`)
    var isTip = document.createElement("div");
    isTip.className = "qcv-is-tip";
    isBadge.appendChild(isTip);
    plotWrap.appendChild(plot);
    plotWrap.appendChild(isBadge);
    el.appendChild(bar);
    el.appendChild(chips);
    el.appendChild(plotWrap);

    // The modes as a button group, the curve (when there are several) and log axes
    var modeGroup = document.createElement("div");
    modeGroup.className = "qcv-group";
    Object.keys(MODES).forEach(function (k) {
      var b = document.createElement("button");
      b.type = "button";
      b.textContent = MODES[k];
      b.dataset.key = k;
      b.title = k === "inspect" ? "Calibration inspection (←)" : "Final calibration model (→)";
      b.addEventListener("click", function () { api.setMode(k); });
      modeGroup.appendChild(b);
    });
    var logLabel = document.createElement("label");
    logLabel.className = "qcv-log";
    logLabel.innerHTML = '<input type="checkbox">Log';
    var logBox = logLabel.querySelector("input");
    logBox.addEventListener("change", function () { api.setLog(logBox.checked); });
    // The global curve on / off (key G)
    var gWrap = document.createElement("span");
    gWrap.className = "qcv-gwrap";
    gWrap.innerHTML = '<button type="button" class="qcv-global">' + GLOBE + "</button>" +
      (opts.keys ? ' <span class="qcv-key" title="Hold the key G: the global curve while held">G</span>' : "");
    var globalBtn = gWrap.querySelector("button");
    // Held down (mouse, touch, or Space / Enter when focused): the global curve, at the same zoom;
    // released or left: back to the batch (as the key G)
    globalBtn.addEventListener("pointerdown", function (e) {
      if (e.button !== 0) return;
      e.preventDefault();
      if (globalBtn.setPointerCapture) globalBtn.setPointerCapture(e.pointerId);
      api.setGlobal(true);
    });
    ["pointerup", "pointercancel", "lostpointercapture"].forEach(function (t) {
      globalBtn.addEventListener(t, function () { api.setGlobal(false); });
    });
    globalBtn.addEventListener("keydown", function (e) {
      if (e.key !== " " && e.key !== "Enter") return;
      e.preventDefault();
      if (!e.repeat) api.setGlobal(true);
    });
    globalBtn.addEventListener("keyup", function (e) {
      if (e.key === " " || e.key === "Enter") { e.preventDefault(); api.setGlobal(false); }
    });
    globalBtn.addEventListener("blur", function () { api.setGlobal(false); });
    globalBtn.addEventListener("click", function (e) { e.preventDefault(); });   // No toggle
    // The batch (only without `data.default_view`, e.g. the internal report): its view
    var batchLabel = document.createElement("label");
    batchLabel.className = "qcv-view";
    batchLabel.innerHTML = "Batch <select></select>";
    var batchSel = batchLabel.querySelector("select");
    batchSel.addEventListener("change", function () { state.batchView = batchSel.value; state.global = false; draw(); });
    bar.appendChild(modeGroup);
    bar.appendChild(batchLabel);
    bar.appendChild(logLabel);
    bar.appendChild(gWrap);
    // The views of the batches (all but the global curve); the batch shown, and its choice
    function fillBatches() {
      var names = data.views.map(function (v) { return v.label; }).filter(function (l) { return l !== data.global_view; });
      if (data.default_view) state.batchView = data.default_view;
      else if (names.indexOf(state.batchView) < 0) state.batchView = names[0] || null;
      batchLabel.style.display = !data.default_view && names.length > 1 ? "" : "none";
      batchSel.innerHTML = names.map(function (n) { return "<option>" + esc(n) + "</option>"; }).join("");
      if (state.batchView) batchSel.value = state.batchView;
    }
    fillBatches();

    // Navigation (`opts.nav`): a search box keeping the compounds whose name contains the text,
    // the compound list, and the previous / next compound
    var nav = null, sel = null, search = null;
    function fill(q) {
      var cur = sel.value;
      sel.innerHTML = "";
      data.compounds.forEach(function (c, i) {
        if (q && c.name.toLowerCase().indexOf(q) < 0) return;
        var o = document.createElement("option");
        o.value = i;
        o.textContent = c.name;
        sel.appendChild(o);
      });
      if (Array.prototype.some.call(sel.options, function (o) { return o.value === cur; })) sel.value = cur;
    }
    if (opts.nav) {
      nav = document.createElement("div");
      nav.className = "qcv-nav";
      nav.innerHTML = '<input type="search" placeholder="Search…" size="16">' +
        '<button type="button" title="Previous (↑)">&#9664;</button><select></select>' +
        '<button type="button" title="Next (↓)">&#9654;</button>';
      el.insertBefore(nav, bar);
      search = nav.querySelector("input");
      sel = nav.querySelector("select");
      var btns = nav.querySelectorAll("button");
      search.addEventListener("input", function () {
        fill(search.value.trim().toLowerCase());
        if (sel.options.length && +sel.value !== state.i) api.show(+sel.value);
      });
      sel.addEventListener("change", function () { api.show(+sel.value); });
      btns[0].addEventListener("click", function () { api.step(-1); });
      btns[1].addEventListener("click", function () { api.step(1); });
      fill("");
    }

    // Keys (`opts.keys`): left / right the mode; with `nav` up / down the compound. In a page with
    // `QuantaActive` (the internal report), only when the viewer was clicked last (outlined), as
    // the other viewers of the page. Otherwise (the app, the tutorial) anywhere on the page: not
    // while typing in a field (but up / down in the search box go through its matches), nor when
    // the viewer is hidden (e.g. on another page of the app)
    if (opts.keys && global.QuantaActive) {
      el._qG = function (on) { return api.setGlobal(on); };   // Key G held (QuantaActive of the report)
      global.QuantaActive.register(el, function (key) {
        if (key === "ArrowLeft" || key === "ArrowRight") {
          api.setMode(key === "ArrowLeft" ? "inspect" : "final");
          return true;
        }
        if (!nav) return false;
        api.step(key === "ArrowDown" ? 1 : -1);
        return true;
      });
    } else if (opts.keys) {
      document.addEventListener("keydown", function (e) {
        if (!document.body.contains(el) || el.offsetParent === null) return;
        if (e.ctrlKey || e.altKey || e.metaKey) return;
        var t = e.target, typing = t && t.matches && t.matches("input, textarea, select, [contenteditable]");
        var inSearch = search && t === search;
        // Another figure of the page has the keys (the app: clicked, outlined `.q-key-area`, e.g. 4.6)
        var other = document.querySelector(".q-key-area.q-active");
        if (other && !other.contains(el) && (e.key === "ArrowLeft" || e.key === "ArrowRight")) return;
        // G: the global curve while the key is held down (its key repeat ignored)
        if ((e.key === "g" || e.key === "G") && !typing) {
          if (e.repeat || api.setGlobal(true)) e.preventDefault();
          return;
        }
        if ((e.key === "ArrowLeft" || e.key === "ArrowRight") && !typing) {
          e.preventDefault();
          api.setMode(e.key === "ArrowLeft" ? "inspect" : "final");
        } else if ((e.key === "ArrowUp" || e.key === "ArrowDown") && nav && (!typing || inSearch)) {
          e.preventDefault();
          api.step(e.key === "ArrowDown" ? 1 : -1);
        }
      });
      // G released, or the window left while it is held: back to the batch
      document.addEventListener("keyup", function (e) {
        if (e.key === "g" || e.key === "G") api.setGlobal(false);
      });
      window.addEventListener("blur", function () { api.setGlobal(false); });
    }

    var unit = function () { return data.unit ? " [" + data.unit + "]" : ""; };

    // The curves (views) with data for compound `id`, and the entry of a view
    function entryOf(view, id) {
      for (var p = 0; p < view.parts.length; p++) {
        var e = view.parts[p].c[id];
        if (e) return { e: e, part: view.parts[p] };
      }
      return null;
    }
    function viewsOf(id) {
      return data.views.filter(function (v) { return entryOf(v, id) !== null; });
    }

    // The calibration points and samples of an entry, with the information shared by the compounds
    // of the same part of a view
    function calOf(x) {
      var ci = x.part.cal_info, c = x.e.cal;
      return { x: ci.x, y: c.y, used: c.used, batch: ci.batch, inj: ci.inj, name: ci.name,
               type: c.type.map(function (t) { return t === null ? null : data.types[t]; }) };
    }
    function smpOf(x) {
      var si = x.part.smp_info, s = x.e.smp;
      if (!si || !s) return null;
      return { x: s.x, y: s.y, kind: s.kind, x0: s.x0, grp: si.grp, cls: si.cls, batch: si.batch, inj: si.inj, name: si.name };
    }

    // The Cal0 points without a signal (0 or less), and on log axes their mark: a red triangle on
    // the bottom edge, where the Cal0 line would be (a quarter of the lowest concentration), with
    // the number of such points on hover
    function cal0Zero(cal) {
      return idx(cal.x.length).filter(function (j) { return cal.type[j] === "Cal0" && finite(cal.y[j]) && cal.y[j] <= 0; });
    }
    function cal0ZeroMark(x) {
      var cal = calOf(x), k = cal0Zero(cal);
      var pos = cal.x.filter(function (v, j) { return v > 0 && finite(cal.y[j]); });
      if (!k.length || !pos.length) return [];
      var cal0X = Math.min.apply(null, pos) / 4;
      return [{ x: Math.log10(cal0X), y: 0, xref: "x", yref: "paper", yanchor: "bottom", showarrow: false,
                text: "▼", font: { color: TYPE_COLORS.Cal0, size: 18 },
                hovertext: k.length + " Cal0 point" + (k.length > 1 ? "s" : "") + " with signal 0: cannot be shown on a log axis",
                hoverlabel: { bgcolor: "#fff" } }];
    }

    function inspectTraces(x) {
      var cal = calOf(x), traces = [];
      var batches = [];
      cal.batch.forEach(function (b) { if (batches.indexOf(b) < 0) batches.push(b); });
      batches.sort(function (a, b) { return String(a).localeCompare(String(b), undefined, { numeric: true }); });
      var sym = {};
      batches.forEach(function (b, i) { sym[b] = SYMBOLS[i % SYMBOLS.length]; });
      // On log axes, a concentration of 0 (Cal0) has no place: a short horizontal line at the left
      // edge, at its signal
      var pos = cal.x.filter(function (v, j) { return v > 0 && finite(cal.y[j]); });
      var cal0X = pos.length ? Math.min.apply(null, pos) / 4 : null;
      Object.keys(TYPE_COLORS).forEach(function (ty) {
        var atEdge = state.log && ty === "Cal0";
        var k = idx(cal.x.length).filter(function (j) {
          return cal.type[j] === ty && finite(cal.y[j]) &&
                 (!state.log || (cal.y[j] > 0 && (cal.x[j] > 0 || (atEdge && cal0X !== null))));
        });
        if (!k.length) return;
        traces.push({
          type: "scatter", mode: "markers", name: atEdge ? "Cal0 (conc. 0, at the left edge)" : ty, legendgroup: ty,
          x: k.map(function (j) { return atEdge ? cal0X : cal.x[j]; }), y: pick(cal.y, k),
          marker: atEdge ? { color: TYPE_COLORS[ty], size: 16, symbol: "line-ew-open", line: { width: 3, color: TYPE_COLORS[ty] } }
                         : { color: TYPE_COLORS[ty], size: 8, symbol: k.map(function (j) { return sym[cal.batch[j]]; }) },
          text: k.map(function (j) {
            return "<b>" + esc(cal.name[j]) + "</b><br>batch " + esc(cal.batch[j]) + " · inj. " + cal.inj[j] +
                   "<br>conc: " + num(cal.x[j]) + (atEdge ? " (drawn at the left edge)" : "") + "<br>signal: " + num(cal.y[j]);
          }),
          hoverinfo: "text"
        });
      });
      // A Cal0 signal of 0 (or less) has no place on a log y axis either: a red triangle on the
      // bottom edge, at the place of the Cal0 line (`cal0ZeroMark()`), here only in the legend
      if (state.log && cal0Zero(cal).length && cal0X !== null) {
        traces.push({ type: "scatter", mode: "markers", x: [null], y: [null], name: "Cal0 signal 0 (▼ at the bottom)",
                      legendgroup: "Cal0", marker: { color: TYPE_COLORS.Cal0, size: 10, symbol: "triangle-down" }, hoverinfo: "skip" });
      }
      // The batches (symbols) in the legend, without points of their own
      if (batches.length > 1) {
        batches.forEach(function (b) {
          traces.push({ type: "scatter", mode: "markers", x: [null], y: [null], name: "Batch " + b, legendgroup: "batch",
                        marker: { color: "black", size: 8, symbol: sym[b] }, hoverinfo: "skip" });
        });
      }
      return traces;
    }
    function finalTraces(x) {
      var traces = [];
      var cv = curvePoints(x.e, state.log, !!data.log_scale);
      if (cv) {
        traces.push({ type: "scatter", mode: "lines", name: "Calibration curve", x: cv.x, y: cv.y,
                      hoverinfo: "skip", line: { color: "rgba(95,158,160,0.8)", width: 2 } });
      }
      var cal = calOf(x);
      var k = idx(cal.x.length).filter(function (j) { return cal.used[j] && finite(cal.y[j]); });
      traces.push({
        type: "scatter", mode: "markers", name: "Calibration points", x: pick(cal.x, k), y: pick(cal.y, k),
        marker: { color: "black", size: 6 },
        text: k.map(function (j) {
          return "<b>" + esc(cal.name[j]) + "</b><br>batch " + esc(cal.batch[j]) + " · inj. " + cal.inj[j] +
                 "<br>conc: " + num(cal.x[j]) + "<br>signal: " + num(cal.y[j]);
        }),
        hoverinfo: "text"
      });
      var s = smpOf(x);
      if (s) {
        // QCs in one colour (the QC group in the hover text), study samples by class. Values
        // replaced by the LOD/LLOQ rules (or without a value) as open circles
        var groups = Object.keys(data.group_colors).filter(function (g) { return s.grp.indexOf(g) >= 0; });
        s.grp.forEach(function (g) { if (groups.indexOf(g) < 0) groups.push(g); });
        var anyReplaced = false;
        groups.forEach(function (g) {
          var col = data.group_colors[g] || "grey";
          var has = idx(s.x.length).some(function (j) { return s.grp[j] === g && finite(s.x[j]) && finite(s.y[j]); });
          if (!has) return;
          // One legend entry per group, always with the filled symbol; a click on it hides or
          // shows all points of the group (`legendgroup`)
          traces.push({ type: "scatter", mode: "markers", x: [null], y: [null], name: g, legendgroup: g,
                        marker: { color: col, size: 7, opacity: 0.85 }, hoverinfo: "skip" });
          [false, true].forEach(function (replaced) {
            var kk = idx(s.x.length).filter(function (j) {
              return s.grp[j] === g && finite(s.x[j]) && finite(s.y[j]) && (s.kind[j] > 0) === replaced;
            });
            if (!kk.length) return;
            if (replaced) anyReplaced = true;
            traces.push({
              type: "scatter", mode: "markers", name: g, legendgroup: g, showlegend: false,
              x: pick(s.x, kk), y: pick(s.y, kk),
              // Open symbols take the marker colour as their line colour
              marker: replaced ? { color: col, size: 8, symbol: "circle-open", line: { width: 1.5 } }
                               : { color: col, size: 7, opacity: 0.85 },
              text: kk.map(function (j) {
                var kind = data.kinds[s.kind[j]] || "";
                var noValue = /no value/.test(kind);
                return "<b>" + esc(s.name[j]) + "</b><br>" + (g === "QC" ? "QC group: " : "class: ") + esc(s.cls[j]) +
                       " · batch " + esc(s.batch[j]) + " · inj. " + s.inj[j] +
                       "<br>conc: " + (noValue ? kind.replace(" (no value)", "") + " (no value; calculated " + num(s.x[j]) + ")" : num(s.x[j])) +
                       (replaced && !noValue ? "<br>replaced by the LOD/LLOQ rules: " + kind + " (calculated " + num(s.x0[j]) + ")" : "") +
                       "<br>signal: " + num(s.y[j]);
              }),
              hoverinfo: "text"
            });
          });
        });
        // What the open circles mean, in the legend
        if (anyReplaced) {
          traces.push({ type: "scatter", mode: "markers", x: [null], y: [null], name: "Replaced (LOD/LLOQ rules)",
                        marker: { color: "#555", size: 8, symbol: "circle-open", line: { width: 1.5 } }, hoverinfo: "skip" });
        }
      }
      return traces;
    }

    // The parameters of the curve as chips, and its notes
    function drawChips(x, view) {
      var e = x.e, u = data.unit ? " " + esc(data.unit) : "";
      var chip = function (label, value, cls) {
        return '<span class="qcv-chip' + (cls ? " " + cls : "") + '">' + label + (value === undefined ? "" : " <b>" + value + "</b>") + "</span>";
      };
      // The parameters on the first row, always in the same place; the state and notes of the curve
      // (red / yellow / the global curve) on their own row below them, only when there are any
      var html = [], notes = [];
      if (e.why) notes.push(chip(esc(e.why), undefined, e.valid ? "kept" : "warn"));
      if (e.valid && e.src === "Global" && view.info) notes.push(chip(esc(view.info), undefined, view.info_warn ? "warn" : undefined));
      if (e.nq) notes.push(chip(esc(e.nq), undefined, "kept"));
      // Curves fitted in log scale: a straight line in log-log scale, with the R² of that fit
      if (e.model) html.push(chip("Model", data.log_scale ? "Linear in log-log scale" : esc(e.model)));
      if (finite(e.r2)) html.push(chip(data.log_scale ? "R² (log-log)" : "R²", (+e.r2).toFixed(3)));
      if (finite(e.lod) || finite(e.lloq)) {
        html.push(chip("LOD", finite(e.lod) ? num(e.lod) + u : "–"));
        html.push(chip("LLOQ", finite(e.lloq) ? num(e.lloq) + u : "–"));
      }
      if (e.valid) {
        html.push(chip("ULOQ", finite(e.uloq) ? num(e.uloq) + u : "–"));
        html.push(chip("Highest cal. conc.", num(e.top) + u));
      }
      if (e.src && view.parts.length) html.push(chip("Curve", esc(e.src)));
      chips.innerHTML = '<div class="qcv-params">' + html.join("") + "</div>" +
        (notes.length ? '<div class="qcv-notes">' + notes.join("") + "</div>" : "");
    }
    function message(text) {
      chips.innerHTML = "";
      isBadge.style.display = "none";
      globalBtn.disabled = true;
      globalBtn.classList.remove("on");
      if (typeof Plotly !== "undefined") Plotly.purge(plot);
      plot.innerHTML = '<div class="qcv-msg">' + esc(text) + "</div>";
    }

    // `canGlobal`: the compound has a global curve and the batch shown is not the global curve itself
    function markControls(canGlobal) {
      modeGroup.querySelectorAll("button").forEach(function (b) { b.classList.toggle("on", b.dataset.key === state.mode); });
      logBox.checked = state.log;
      globalBtn.disabled = !canGlobal;
      globalBtn.classList.toggle("on", canGlobal && state.global);
      globalBtn.title = !canGlobal ? "Global curve: not available here" :
        "Hold down: the global curve" + (opts.keys ? " (or hold G)" : "");
    }
    // The "IS" badge right after the title of the plot, with the compound's box on hover
    function placeBadge(text) {
      var t = text ? plot.querySelector(".gtitle") : null;
      if (!t) { isBadge.style.display = "none"; return; }
      var pr = plotWrap.getBoundingClientRect(), tr = t.getBoundingClientRect();
      isTip.innerHTML = text;
      isBadge.style.left = Math.round(tr.right - pr.left + 8) + "px";
      isBadge.style.top = Math.round(tr.top - pr.top + tr.height / 2 - 10) + "px";
      isBadge.style.display = "inline-flex";
    }
    // The zoom of the plot (axis ranges set by the user), to keep it in the next drawing
    function keepZoom() {
      var L = plot.layout, z = {};
      if (!L) return;
      if (L.xaxis && L.xaxis.autorange === false && L.xaxis.range) z.x = L.xaxis.range.slice();
      if (L.yaxis && L.yaxis.autorange === false && L.yaxis.range) z.y = L.yaxis.range.slice();
      pendingZoom = z.x || z.y ? z : null;
    }

    var waiting = false;
    function draw() {
      // plotly.js can load after the data arrives (in the app): draw when it is there
      if (typeof Plotly === "undefined") {
        if (!waiting) {
          waiting = true;
          var t = setInterval(function () {
            if (typeof Plotly !== "undefined") { clearInterval(t); waiting = false; draw(); }
          }, 100);
        }
        return;
      }
      var c = data.compounds[state.i];
      if (!c) { message("No compound selected."); return; }
      var views = viewsOf(c.id);
      if (!views.length) { message("No calibration data for " + c.name + "."); return; }
      // The batch's view (also for a compound quantified with the global curve: the batch's points
      // only), or the global curve (globe); otherwise the compound's first view of a batch
      var has = function (l) { return views.some(function (v) { return v.label === l; }); };
      var gv = data.global_view;
      var canGlobal = !!gv && has(gv) && state.batchView !== gv;
      var batchOwn = views.filter(function (v) { return v.label !== gv; })[0] || views[0];
      state.view = canGlobal && state.global ? gv : state.batchView && has(state.batchView) ? state.batchView : batchOwn.label;
      var view = views.filter(function (v) { return v.label === state.view; })[0];
      var x = entryOf(view, c.id), e = x.e;
      markControls(canGlobal);
      var zoom = pendingZoom;
      pendingZoom = null;
      if (plot.querySelector(".qcv-msg")) plot.innerHTML = "";
      drawChips(x, view);
      var band = titleBand(c.name);
      var badge = function () { placeBadge(c.is); };
      var log = state.log, axisType = log ? "log" : "linear";
      var layout = {
        font: { family: "Lato" }, hovermode: "closest", height: opts.height || 480, title: band.title,
        legend: { orientation: "v", x: 1.02, y: 1, xanchor: "left", tracegroupgap: 10 },
        margin: { t: 60, b: 60, l: 70, r: 170 },
        xaxis: { title: { text: (state.mode === "inspect" ? "Calibrant concentration" : "Concentration") + unit() },
                 type: axisType, exponentformat: "E" },
        yaxis: { title: { text: data.y_title }, type: axisType, exponentformat: "E" }
      };
      var config = { displaylogo: false, responsive: true };
      // No valid curve: the calibration points can still be inspected, but there is no model
      if (state.mode === "final" && !e.valid) {
        layout.xaxis.visible = false;
        layout.yaxis.visible = false;
        layout.shapes = band.shapes;
        layout.annotations = band.annotations.concat([{
          text: "No valid calibration curve" + (e.why ? "<br><span style='font-size:15px'>" + esc(e.why) + "</span>" : ""),
          x: 0.5, y: 0.5, xref: "paper", yref: "paper", showarrow: false, font: { size: 20, color: "gray" } }]);
        Plotly.react(plot, [], layout, config).then(badge);
        return;
      }
      var traces = state.mode === "inspect" ? inspectTraces(x) : finalTraces(x);
      var xs = [];
      traces.forEach(function (t) { xs = xs.concat(t.x.filter(finite)); });
      // A ULOQ above the highest point shown would stretch the axis (shapes and annotations count
      // in the autorange): not drawn then, but a label at the right edge says it is beyond the plot
      var uloq = e.valid ? e.uloq : null, uloqBeyond = [];
      var xsMax = Math.max.apply(null, xs.filter(function (v) { return finite(v) && (!log || v > 0); }));
      if (finite(uloq) && isFinite(xsMax) && uloq > xsMax) {
        uloqBeyond = [{ x: 1, y: 0.99, xref: "paper", yref: "paper", xanchor: "right", yanchor: "top",
                        showarrow: false, text: "<b>ULOQ " + num(uloq) + (data.unit ? " " + esc(data.unit) : "") + " &#9656; beyond the plot</b>",
                        font: { color: LIMIT.uloq, size: 12 }, bgcolor: "rgba(255,255,255,0.75)", borderpad: 1 }];
        uloq = null;
      }
      var marks = limitMarks(e.lod, e.lloq, uloq, log);
      layout.shapes = lloxShapes(e.lod, e.lloq, xs, log).concat(finite(uloq) ? uloqShapes(uloq, xs) : [], marks.shapes, band.shapes);
      layout.annotations = marks.annotations.concat(uloqBeyond, band.annotations, state.mode === "inspect" && log ? cal0ZeroMark(x) : []);
      // The zoom of the view before (globe on / off): the same axis ranges
      if (zoom && zoom.x) { layout.xaxis.range = zoom.x; layout.xaxis.autorange = false; }
      if (zoom && zoom.y) { layout.yaxis.range = zoom.y; layout.yaxis.autorange = false; }
      Plotly.react(plot, traces, layout, config).then(badge);
    }

    var api = {
      show: function (i) {
        if (i >= 0 && i < data.compounds.length) {
          state.i = i;
          if (sel && sel.value !== String(i)) {
            // A compound outside the search: clear the search
            if (!Array.prototype.some.call(sel.options, function (o) { return o.value === String(i); })) { search.value = ""; fill(""); }
            sel.value = String(i);
          }
          draw();
        } else {
          state.i = i;
          message(i >= data.compounds.length ? "No calibration curve: the compound was not calibrated." : "No compound selected.");
        }
      },
      // The previous / next compound (among those the search keeps)
      step: function (d) {
        if (!sel) { api.show(state.i + d); return; }
        var k = sel.selectedIndex + d;
        if (k >= 0 && k < sel.options.length) api.show(+sel.options[k].value);
      },
      setMode: function (m) { if (MODES[m] && m !== state.mode) { state.mode = m; draw(); } },
      setLog: function (on) { state.log = !!on; draw(); },
      // New data (e.g. another batch or normalization method): the compound, mode and axes stay;
      // the batch's view is shown (the global curve off again)
      setData: function (d) {
        data = d;
        state.global = false;
        fillBatches();
        if (sel) fill(search.value.trim().toLowerCase());
        api.show(state.i);
      },
      // The global curve on / off (globe button, key G), at the same zoom; `false` when not
      // available (the batch shown is the global curve, or the compound has none)
      toggleGlobal: function () { return api.setGlobal(!state.global); },
      // The global curve on or off (key G: on while held down); `false` when not available
      setGlobal: function (on) {
        if (globalBtn.disabled) return false;
        if (!!on === state.global) return true;
        keepZoom();
        state.global = !!on;
        draw();
        return true;
      },
      // The view of a batch by its label (e.g. table 4.1 of the report); the global view's label
      // turns the global curve on
      setBatch: function (name) {
        if (name === data.global_view) return api.setGlobal(true);
        if (!data.views.some(function (v) { return v.label === name; })) return false;
        state.batchView = name;
        batchSel.value = name;
        state.global = false;
        draw();
        return true;
      },
      redraw: function () {
        if (plot.data && typeof Plotly !== "undefined") Plotly.Plots.resize(plot).then(function () { placeBadge((data.compounds[state.i] || {}).is); });
      },
      state: function () { return { i: state.i, mode: state.mode, log: state.log, view: state.view }; }
    };
    api.show(0);
    return api;
  }

  global.QuantaCalViewer = QuantaCalViewer;
})(window);
