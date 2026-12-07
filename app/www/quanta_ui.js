// ------------------------------------------------------------------------------------------- //
// Two helpers for all tables and figures of the app:
//
// 1. The eye button next to the title of every table and figure (`tip_title()` in app.R): a click
//    hides everything under the title up to the next title (only the title stays), a second click
//    shows it again. Open eye: shown; closed eye: hidden.
// 2. Tables with a scroll bar can be made taller or shorter by dragging the bar under them.
// ------------------------------------------------------------------------------------------- //
(function () {
  "use strict";

  // ---- 1. Hide / show a table or figure ----
  var TITLE = "h1, h2, h3, h4, .q-section-title";
  // The elements of a title: its next siblings up to the next title (or an element with one)
  function partsOf(title) {
    var out = [], n = title.nextElementSibling;
    while (n && !n.matches(TITLE) && !n.querySelector(TITLE)) {
      out.push(n);
      n = n.nextElementSibling;
    }
    return out;
  }
  document.addEventListener("click", function (e) {
    var eye = e.target.closest ? e.target.closest(".q-eye") : null;
    if (!eye) return;
    e.preventDefault();
    e.stopPropagation();
    var title = eye.closest(TITLE);
    if (!title) return;
    var hide = !title.classList.contains("q-collapsed");
    title.classList.toggle("q-collapsed", hide);
    eye.setAttribute("title", hide ? "Show" : "Hide");
    eye.setAttribute("aria-pressed", hide ? "true" : "false");
    partsOf(title).forEach(function (n) { n.classList.toggle("q-eye-hidden", hide); });
    // Plots and tables drawn while hidden: fit them to their width again
    if (!hide) {
      setTimeout(function () {
        window.dispatchEvent(new Event("resize"));
        if (window.jQuery && jQuery.fn.dataTable) jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      }, 30);
    }
  }, true);
  // The eye must not open the tooltip of the info icon or select text
  document.addEventListener("mousedown", function (e) {
    if (e.target.closest && e.target.closest(".q-eye")) e.preventDefault();
  }, true);

  // ---- Batch steppers (`batch_stepper()` in app.R): the arrows choose the previous / next option
  // of their select (the select itself opens its list when clicked) ----
  window.quantaStepSelect = function (sel, d) {
    var i = sel.selectedIndex + d;
    if (i < 0 || i >= sel.options.length) return;
    sel.selectedIndex = i;
    if (window.jQuery) jQuery(sel).trigger("change"); else sel.dispatchEvent(new Event("change", { bubbles: true }));
  };
  document.addEventListener("click", function (e) {
    var b = e.target.closest ? e.target.closest(".q-bstep") : null;
    if (!b) return;
    var sel = document.getElementById(b.getAttribute("data-target"));
    if (sel) window.quantaStepSelect(sel, b.classList.contains("q-bstep-next") ? 1 : -1);
  });

  // ---- Progress bar above the reading and processing logs (`run_progress_ui()`, R/runScript.R):
  // updated in place (no redraw), so that the fill slides and the stripes keep moving ----
  function runbar(m) {
    var bar = document.getElementById(m.id);
    if (!bar) return;
    if (!m.state) { bar.style.display = "none"; return; }
    var fill = bar.querySelector(".q-runbar-fill"), texts = bar.querySelectorAll(".q-runbar-text");
    var on = bar.querySelector(".q-runbar-text-on");   // The white text over the fill
    var p = Math.max(0, Math.min(100, Number(m.percent) || 0));
    function set(withTransition) {
      fill.style.width = p + "%";
      if (on) on.style.clipPath = "inset(0 " + (100 - p) + "% 0 0)";
      if (!withTransition) {
        void fill.offsetWidth;   // Apply before the transition is back
        fill.style.transition = "";
        if (on) on.style.transition = "";
      }
    }
    // A new run (lower than shown): back to the start at once, not sliding backwards
    var now = parseFloat(fill.style.width) || 0;
    if (p < now) {
      fill.style.transition = "none";
      if (on) on.style.transition = "none";
      set(false);
    } else {
      set(true);
    }
    bar.classList.remove("q-runbar-running", "q-runbar-done", "q-runbar-failed");
    bar.classList.add("q-runbar-" + m.state);
    // `m.label`: a text of its own (e.g. "100%" for a report done), else by the state
    var label = m.label || (m.state === "done" ? "Finished" : m.state === "failed" ? "Stopped" : p + "%");
    texts.forEach(function (t) { t.textContent = label; });
    bar.title = m.state === "done" ? "Finished" : m.state === "failed" ? "Stopped with an error" : "Running: " + p + "%";
    bar.style.display = "";
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("quanta_runbar", runbar);

  // ---- The height of the header (logos and steps) as --q-header-h: popups are centred in the
  // area below it (quanta.css); the header gets taller when its steps wrap on narrow windows ----
  function headerHeight() {
    var nav = document.querySelector(".navbar");
    if (nav) document.documentElement.style.setProperty("--q-header-h", Math.ceil(nav.getBoundingClientRect().height) + "px");
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", headerHeight); else headerHeight();
  window.addEventListener("resize", headerHeight);

  // ---- Key N on page 4: the next normalization method (radio buttons `norm_method`, in turn) ----
  document.addEventListener("keydown", function (e) {
    if (e.key !== "n" && e.key !== "N") return;
    if (e.ctrlKey || e.altKey || e.metaKey) return;
    var t = e.target;
    if (t && t.matches && t.matches("input:not([type=radio]), textarea, select, [contenteditable]")) return;
    var box = document.getElementById("norm_method");
    if (!box || box.offsetParent === null) return;   // Only when page 4 is shown
    var r = Array.prototype.filter.call(box.querySelectorAll("input[type=radio]"), function (x) { return !x.disabled; });
    if (r.length < 2) return;
    var i = r.indexOf(r.filter(function (x) { return x.checked; })[0]);
    var next = r[(i + 1) % r.length];
    next.checked = true;
    if (window.jQuery) jQuery(next).trigger("change"); else next.dispatchEvent(new Event("change", { bubbles: true }));
    e.preventDefault();
  });

  // ---- Keys A / D on page 4: the previous / next batch (past the first / last: round to the
  // other end) ----
  document.addEventListener("keydown", function (e) {
    var k = e.key.toLowerCase();
    if (k !== "a" && k !== "d") return;
    if (e.ctrlKey || e.altKey || e.metaKey) return;
    var t = e.target;
    if (t && t.matches && t.matches("input:not([type=radio]):not([type=checkbox]), textarea, [contenteditable]")) return;
    var sel = document.getElementById("calib_batch");
    if (!sel || sel.offsetParent === null || sel.options.length < 2) return;   // Only when page 4 is shown
    e.preventDefault();
    var n = sel.options.length, i = sel.selectedIndex;
    window.quantaStepSelect(sel, k === "a" ? (i <= 0 ? n - 1 : -1) : (i >= n - 1 ? -i : 1));
  });

  // ---- Key S on page 4: figure 4.6 between signal and concentration ----
  window.quantaKeyS = true;   // Figure 4.7 shows [S] next to its buttons (www/quanta_figs.js)
  document.addEventListener("keydown", function (e) {
    if (e.key !== "s" && e.key !== "S") return;
    if (e.ctrlKey || e.altKey || e.metaKey) return;
    var t = e.target;
    if (t && t.matches && t.matches("input:not([type=radio]):not([type=checkbox]), textarea, select, [contenteditable]")) return;
    var el = document.getElementById("qc_conc_plot");
    if (!el || el.offsetParent === null || !window.QuantaFigs) return;   // Only when page 4 is shown
    if (window.QuantaFigs.qcToggleQty(el)) e.preventDefault();
  });

  // ---- 2. Resizable tables ----
  // A bar under the scrolling body of a table (DataTables with `scrollY`), or under any other
  // scrolling box of class `q-resizable` (e.g. table 3.2): dragging it sets the height of the
  // body (at least 80 px)
  function addHandle(wrapper) {
    var own = wrapper.classList.contains("q-resizable");
    var body = own ? wrapper : wrapper.querySelector(".dataTables_scrollBody");
    if (!body) return;
    if (own ? (wrapper.nextElementSibling && wrapper.nextElementSibling.classList.contains("q-table-resize"))
            : wrapper.querySelector(":scope > .q-table-resize")) return;
    var h = document.createElement("div");
    h.className = "q-table-resize";
    h.title = "Drag to make the table taller or shorter";
    if (own) wrapper.parentNode.insertBefore(h, wrapper.nextSibling); else wrapper.appendChild(h);
    h.addEventListener("mousedown", function (e) {
      e.preventDefault();
      var y0 = e.clientY, h0 = body.getBoundingClientRect().height;
      document.body.classList.add("q-resizing");
      function move(ev) {
        var hh = Math.max(80, h0 + ev.clientY - y0);
        body.style.maxHeight = hh + "px";
        body.style.height = hh + "px";
        // A box drawn again (e.g. table 3.2 for another IS) keeps this height
        if (own && wrapper.parentNode) wrapper.parentNode._qHeight = hh;
      }
      function up() {
        document.removeEventListener("mousemove", move);
        document.removeEventListener("mouseup", up);
        document.body.classList.remove("q-resizing");
        if (window.jQuery && jQuery.fn.dataTable) jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      }
      document.addEventListener("mousemove", move);
      document.addEventListener("mouseup", up);
    });
  }
  function scan() {
    document.querySelectorAll(".dataTables_wrapper, .q-resizable").forEach(addHandle);
  }
  // For boxes drawn by other scripts (www/quanta_figs.js calls it after drawing table 3.2)
  window.QuantaUI = { scan: scan };
  if (window.jQuery) {
    jQuery(document).on("init.dt draw.dt", function () { setTimeout(scan, 0); });
  }
  document.addEventListener("DOMContentLoaded", scan);

  // ---- 3. A plotly figure already drawn gets new data and layout (`plotly_react()` in app.R):
  // the figure is updated in place instead of being drawn again ----
  if (window.jQuery) {
    jQuery(document).on("shiny:connected", function () {
      Shiny.addCustomMessageHandler("plotly_react", function (m) {
        var el = document.getElementById(m.id);
        if (!el || !window.Plotly || !el.data) return;   // Not drawn yet: its own render draws it
        var fig = JSON.parse(m.fig);
        Plotly.react(el, fig.data, fig.layout, fig.config);
      });
    });
  }

  // ---- A checkbox that ticks / unticks all options of a dropdown (`.q-crt-all`, its dropdown
  // in `data-target`; the Closest RT IS groups popup): ticked when all are ticked, a dash when
  // some are ----
  if (window.jQuery) {
    var $ = jQuery;
    var syncAll = function (box) {
      var opts = document.querySelectorAll("#" + box.getAttribute("data-target") + " option");
      var n = 0;
      opts.forEach(function (o) { if (o.selected) n++; });
      box.checked = opts.length > 0 && n === opts.length;
      box.indeterminate = n > 0 && n < opts.length;
    };
    $(document).on("change", ".q-crt-all", function () {
      $("#" + this.getAttribute("data-target")).selectpicker(this.checked ? "selectAll" : "deselectAll");
      syncAll(this);
    });
    $(document).on("changed.bs.select change", "select", function () {
      var box = document.querySelector('.q-crt-all[data-target="' + this.id + '"]');
      if (box) syncAll(box);
    });
    $(document).on("shown.bs.modal", function () {
      document.querySelectorAll(".q-crt-all").forEach(syncAll);
      document.querySelectorAll("select[data-q-crt-label]").forEach(crtLabel);
    });
    // The button of an IS dropdown: the group and its IS, "PFAS (11 IS)", or "PFAS (9 of 11 IS)"
    // when some are unticked (after every redraw of the dropdown, which resets its text)
    var crtLabel = function (sel) {
      var n = 0, all = sel.options.length;
      Array.prototype.forEach.call(sel.options, function (o) { if (o.selected) n++; });
      var txt = sel.getAttribute("data-q-crt-label") + " (" + (n === all ? all : n + " / " + all) + " IS)";
      var wrap = sel.closest(".bootstrap-select");
      var inner = wrap && wrap.querySelector(".filter-option-inner-inner");
      if (inner) inner.textContent = txt;
    };
    $(document).on("rendered.bs.select changed.bs.select loaded.bs.select", "select[data-q-crt-label]", function () {
      crtLabel(this);
    });
  }
})();
