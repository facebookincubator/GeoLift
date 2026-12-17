/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function () {
  "use strict";
  function escHtml(s) { return s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;"); }

  // Theme + mobile nav. The new theme spreads from the button as a circle (View Transitions), or fades
  // where that isn't supported; reduced motion switches at once.
  document.querySelector(".theme-btn").addEventListener("click", function () {
    var root = document.documentElement;
    var apply = function () {
      var dark = root.classList.toggle("dark");
      try { localStorage.setItem("geolift-theme", dark ? "dark" : "light"); } catch (e) {}
    };
    if (window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches) { apply(); return; }
    if (!document.startViewTransition) {
      root.classList.add("theme-fade");
      setTimeout(function () { root.classList.remove("theme-fade"); }, 450);
      apply();
      return;
    }
    var b = this.getBoundingClientRect(), x = b.left + b.width / 2, y = b.top + b.height / 2;
    var r = Math.hypot(Math.max(x, window.innerWidth - x), Math.max(y, window.innerHeight - y));
    document.startViewTransition(apply).ready.then(function () {
      root.animate({ clipPath: ["circle(0px at " + x + "px " + y + "px)", "circle(" + r + "px at " + x + "px " + y + "px)"] },
        { duration: 600, easing: "cubic-bezier(.4, 0, .2, 1)", pseudoElement: "::view-transition-new(root)" });
    }).catch(function () {});
  });
  // Sidebar toggle: a slide-over panel on narrow windows, the home page and the blog; collapse/expand (remembered)
  // on wide pages
  var menuBtn = document.querySelector(".menu-btn");
  var asPanel = function () { var c = document.body.classList; return c.contains("home") || c.contains("blog") || window.matchMedia("(max-width: 860px)").matches; };
  var closePanel = function () { document.body.classList.remove("nav-open"); menuBtn.setAttribute("aria-expanded", "false"); };
  menuBtn.addEventListener("click", function () {
    if (asPanel()) {
      menuBtn.setAttribute("aria-expanded", String(document.body.classList.toggle("nav-open")));
    } else {
      var collapsed = document.body.classList.toggle("nav-collapsed");
      menuBtn.setAttribute("aria-expanded", String(!collapsed));
      try { localStorage.setItem("nav-collapsed", collapsed ? "1" : "0"); } catch (e) {}
    }
  });
  document.addEventListener("click", function (e) {
    if (document.body.classList.contains("nav-open") && !e.target.closest(".sidebar, .menu-btn")) closePanel();
  });
  document.addEventListener("keydown", function (e) { if (e.key === "Escape") closePanel(); });

  document.querySelectorAll("a[data-repo]").forEach(function (a) {
    if (!a.getAttribute("href")) { a.classList.add("disabled"); a.removeAttribute("href"); a.title = "Repository link not set yet"; }
  });

  // A link to a section inside a closed details (the Benchmarks studies) opens it. The one-page bundle turns
  // links into routes: "#id" on the same page, "#/page/id" across pages.
  function openSection(id) {
    var el = id && document.getElementById(decodeURIComponent(id));
    var d = el && el.closest("article details");
    if (d) d.open = true;
  }
  document.addEventListener("click", function (e) {
    var a = e.target.closest && e.target.closest("a[href^='#'], a[data-route]");
    var r = a && (a.getAttribute("href") || a.getAttribute("data-route"));
    if (r) openSection(r.indexOf("#/") === 0 ? r.slice(2).split("/").slice(1).join("/") : r.slice(1));
  });
  window.addEventListener("hashchange", function () { openSection(location.hash.slice(1)); });

  // Everything inside the page body. nav.js calls this again after it swaps in a new page.
  var tocObserver = null;
  function initPage() {
  // a new page starts with the panel closed and the sidebar as the reader last left it
  closePanel();
  try { document.body.classList.toggle("nav-collapsed", localStorage.getItem("nav-collapsed") === "1"); } catch (e) {}
  if (!asPanel()) menuBtn.setAttribute("aria-expanded", String(!document.body.classList.contains("nav-collapsed")));
  document.querySelectorAll("[data-copy]").forEach(function (b) {
    b.addEventListener("click", function () {
      var text = b.getAttribute("data-copy");
      var done = function () { b.textContent = "Copied"; setTimeout(function () { b.textContent = "Copy"; }, 1200); };
      var fallback = function () { var ta = document.createElement("textarea"); ta.value = text; document.body.appendChild(ta); ta.select(); try { document.execCommand("copy"); done(); } catch (e) {} document.body.removeChild(ta); };
      if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(text).then(done, fallback);
      else fallback();
    });
  });

  // The All simulations weighting (equal sources or equal cells) is one choice for the whole page: a switch in any
  // chart, table or ranking tells the others
  var setWeight = function (w) { document.dispatchEvent(new CustomEvent("glx-weight", { detail: w })); };
  var onWeight = function (state, render) {
    document.addEventListener("glx-weight", function (e) { if (state.weight !== e.detail) { state.weight = e.detail; render(); } });
  };
  // the dataset a pooled view reads: "allc" is All simulations with every cell weighted equally; a "g" suffix averages
  // the ratios to GeoLift-Legacy over the studies by their geometric mean, and "p" does so from per-cell ratios
  var poolDs = function (state) {
    if (state.ds !== "all") return state.ds;
    return (state.weight === "cells" ? "allc" : "all") + ({ geo: "g", cell: "p" }[state.avg] || "");
  };

  // Benchmark chart: one SVG, points animate between views
  document.querySelectorAll(".perf-chart").forEach(function (box) {
    var dataEl = box.querySelector(".perf-data"), svg = box.querySelector(".perf-canvas");
    if (!dataEl || !svg) return;
    var D = JSON.parse(dataEl.textContent), NS = "http://www.w3.org/2000/svg";
    // the home chart also carries a narrow layout (D.m) for phones, where the wide one would shrink its text out of reach
    var G = D, NARROW = 700;
    var narrowFits = function () { return !!D.m && box.clientWidth < NARROW; };
    var useLayout = function () {
      var g = narrowFits() ? D.m : D;
      if (g === G) return false;
      G = g;
      svg.setAttribute("viewBox", "0 0 " + G.W + " " + G.H);
      box.classList.toggle("narrow-chart", G === D.m);
      return true;
    };
    var reduce = window.matchMedia && matchMedia("(prefers-reduced-motion: reduce)").matches;
    var DUR = reduce ? 0 : 650;
    var mk = function (tag, attrs, parent) {
      var e = document.createElementNS(NS, tag);
      for (var k in attrs) e.setAttribute(k, attrs[k]);
      if (parent) parent.appendChild(e);
      return e;
    };
    // the enlarged hover targets sit under every point, so one point's target never covers another's dot
    var axisLayer = null, hitLayer = mk("g", { "aria-hidden": "true" }, svg), ptsLayer = mk("g", {}, svg), P = {};
    svg.insertBefore(mk("g", { "class": "perf-axes-root", "aria-hidden": "true" }), hitLayer);
    D.order.forEach(function (name) {
      var kind = D.kinds[name], href = D.links && D.links[name];
      var cls = "perf-pt" + (kind === "ours" ? " ours" : kind === "est" ? " est" : "");
      // GeoLift points are real links to their model pages, so in-page navigation follows them
      var g = href
        ? mk("a", { "class": cls + " perf-link", href: href, "aria-label": ((D.labels && D.labels[name]) || name) + ": open model details" }, ptsLayer)
        : mk("g", { "class": cls, tabindex: "0" }, ptsLayer);
      var o = { g: g, kind: kind };
      o.title = mk("title", {}, g);
      o.lead = mk("line", { "class": "perf-leader" }, g);
      o.hit = mk("circle", { "class": "perf-hit" + (href ? " link" : ""), r: kind === "est" ? 10 : 16 }, hitLayer);
      o.hitTitle = mk("title", {}, o.hit);
      o.hit.addEventListener("mouseenter", function () { g.classList.add("hover"); });
      o.hit.addEventListener("mouseleave", function () { g.classList.remove("hover"); });
      if (href) o.hit.addEventListener("click", function (e) {
        g.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, view: window, ctrlKey: e.ctrlKey, metaKey: e.metaKey, shiftKey: e.shiftKey }));
      });
      o.dot = mk("circle", { "class": kind === "est" ? "ring" : "dot", r: kind === "est" ? 6 : 7 }, g);
      o.arrow = mk("path", { "class": "dot", d: "M-6,-8 L8,0 L-6,8 Z", opacity: 0 }, g);
      o.text = mk("text", { "class": kind === "est" ? "perf-est-label" : "v-label" + (kind === "ours" ? " v-strong perf-ours-label" : "") }, g);
      o.cur = null;
      P[name] = o;
    });

    var labelLeft = function (o, lx, anchor) {
      var w = o.text.getComputedTextLength ? o.text.getComputedTextLength() : 0;
      return anchor === "start" ? lx : anchor === "end" ? lx - w : lx - w / 2;
    };
    var drawAxes = function (v) {
      var root = svg.querySelector(".perf-axes-root");
      var layer = mk("g", { "class": "perf-axis-layer" }, root);
      v.yt.forEach(function (t) {
        mk("line", { "class": t[2] ? "v-axis" : "v-grid-solid", x1: v.x0, x2: v.x1, y1: t[0], y2: t[0] }, layer);
        mk("text", { "class": "v-tick", x: v.x0 - 10, y: t[0] + 4, "text-anchor": "end" }, layer).textContent = t[1];
      });
      var base = v.yt[0][0];
      v.xt.forEach(function (t) {
        mk("text", { "class": "v-tick", x: t[0], y: base + 20, "text-anchor": "middle" }, layer).textContent = t[1];
      });
      if (v.target) {
        mk("line", { "class": "perf-target", x1: v.x0, x2: v.x1, y1: v.target[0], y2: v.target[0] }, layer);
        mk("text", { "class": "v-tick", x: v.target[2] || v.x1, y: v.target[3] || v.target[0] - 6, "text-anchor": "end" }, layer).textContent = v.target[1];
      }
      if (v.xtarget) {   // a reference line on the horizontal axis (false positive rate or coverage there)
        mk("line", { "class": "perf-target", x1: v.xtarget[0], x2: v.xtarget[0], y1: G.T, y2: base }, layer);
        var xa = v.xtarget[2] || "start";
        if (v.xtarget[1]) mk("text", { "class": "v-tick", x: v.xtarget[0] + (xa === "end" ? -6 : 6), y: v.xtarget[3] || G.T + 6, "text-anchor": xa }, layer).textContent = v.xtarget[1];
      }
      if (G === D.m) {   // the narrow layout's axis titles are page text above and below the chart, free to wrap
        box.querySelector(".perf-ytitle").textContent = v.ytitle;
        box.querySelector(".perf-xtitle").textContent = v.xtitle;
      } else {
        mk("text", { "class": "v-axis-title", x: (v.x0 + v.x1) / 2, y: G.H - 12, "text-anchor": "middle" }, layer).textContent = v.xtitle;
        mk("text", { "class": "v-axis-title", transform: "translate(16 " + ((G.T + G.H - G.B) / 2) + ") rotate(-90)", "text-anchor": "middle" }, layer).textContent = v.ytitle;
      }
      if (axisLayer && !reduce) {
        var old = axisLayer;
        layer.style.opacity = 0;
        requestAnimationFrame(function () { layer.style.opacity = 1; old.style.opacity = 0; });
        setTimeout(function () { if (old.parentNode) old.parentNode.removeChild(old); }, 450);
      } else if (axisLayer) {
        axisLayer.parentNode.removeChild(axisLayer);
      }
      axisLayer = layer;
      svg.setAttribute("aria-label", v.aria);
    };
    var place = function (o, s) {
      o.dot.setAttribute("cx", s.cx); o.dot.setAttribute("cy", s.cy);
      o.hit.setAttribute("cx", s.cx); o.hit.setAttribute("cy", s.cy);
      o.dot.style.opacity = 1 - s.off;
      o.arrow.setAttribute("transform", "translate(" + s.cx + " " + s.cy + ") rotate(" + (s.rot || 0) + ")");
      o.arrow.setAttribute("opacity", s.off);
      o.text.setAttribute("x", s.left); o.text.setAttribute("y", s.ly);
      var w = o.text.getComputedTextLength ? o.text.getComputedTextLength() : 0;
      var bx0 = s.left, bx1 = s.left + w, by0 = s.ly - 11, by1 = s.ly + 3;
      var tx = Math.min(Math.max(s.cx, bx0 + 2), bx1 - 2), ty = Math.min(Math.max(s.cy, by0 + 2), by1 - 1);
      var dx = tx - s.cx, dy = ty - s.cy, d = Math.sqrt(dx * dx + dy * dy), r = 8;
      if (s.line > 0.01 && d > r + 4) {
        o.lead.setAttribute("x1", s.cx + dx / d * r); o.lead.setAttribute("y1", s.cy + dy / d * r);
        o.lead.setAttribute("x2", tx); o.lead.setAttribute("y2", ty);
        o.lead.style.opacity = s.line;
      } else {
        o.lead.style.opacity = 0;
      }
    };
    var anim = null;
    var go = function (key, instant) {
      var t = D.views[key];
      if (!t) return;
      // a change of layout redraws at once, with no slide between the two coordinate systems
      if (useLayout()) {
        instant = true;
        if (axisLayer) { axisLayer.parentNode.removeChild(axisLayer); axisLayer = null; }
      }
      var g = G.views[key], v = {};
      for (var f in g) v[f] = g[f];
      v.xtitle = t.xtitle; v.ytitle = t.ytitle; v.aria = t.aria;
      drawAxes(v);
      var targets = {};
      Object.keys(P).forEach(function (name) {
        var o = P[name], p = g.pts[name], tp = t.pts[name];
        o.title.textContent = o.hitTitle.textContent = tp[8];
        // "" leaves a label off; a narrow view without its own text takes the wide one's, or the plain label
        o.text.textContent = p[7] === "" ? "" : (p[7] || tp[7] || (D.labels && D.labels[name]) || name);
        targets[name] = { cx: p[0], cy: p[1], left: labelLeft(o, p[2], p[4]), ly: p[3], line: p[5], off: p[6], rot: p[9] || 0 };
      });
      var starts = {};
      Object.keys(P).forEach(function (name) { starts[name] = P[name].cur || targets[name]; });
      if (anim) cancelAnimationFrame(anim);
      var t0 = null;
      var ease = function (t) { return t < 0.5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2; };
      var frame = function (ts) {
        if (t0 === null) t0 = ts;
        var k = DUR && !instant ? Math.min(1, (ts - t0) / DUR) : 1, e = ease(k);
        Object.keys(P).forEach(function (name) {
          var a = starts[name], b = targets[name], s = {};
          for (var f in b) s[f] = a[f] + (b[f] - a[f]) * e;
          s.line = k < 1 ? Math.min(a.line, b.line) * (1 - e) + b.line * e * e : b.line;
          P[name].cur = s;
          place(P[name], s);
        });
        if (k < 1) anim = requestAnimationFrame(frame);
      };
      anim = requestAnimationFrame(frame);
    };

    var firstDs = box.querySelector(".seg[data-ds]"), picks = box.querySelectorAll("select[data-axis]");
    var picked = function (axis, fallback) { var sel = box.querySelector('select[data-axis="' + axis + '"]'); return sel ? sel.value : fallback; };
    var firstView = box.querySelector(".seg[data-view]"), firstAvg = box.querySelector(".seg[data-avg]");
    var state = { view: firstView ? firstView.getAttribute("data-view") : "chart", color: "legacy", stat: "median", ds: firstDs ? firstDs.getAttribute("data-ds") : "canonical", metric: picked("metric", "alarms"), x: picked("x", "is"), weight: "sources", avg: firstAvg ? firstAvg.getAttribute("data-avg") : "arith" };
    var shownView = null;
    var render = function () {
      box.classList.toggle("table-view", state.view === "table");
      box.classList.toggle("color-legacy", state.color === "legacy");
      // the chart measures its labels, so it is drawn only while visible, and at once (no slide) when it reappears
      var ds = poolDs(state);
      // the Benchmarks chart has medians only, so it keeps them when the table shows means
      var key = function (st) { return st + "-" + ds + "-all-" + state.metric + "-" + state.x; };
      if (state.view !== "table") go(D.views[key(state.stat)] ? key(state.stat) : key("median"), shownView !== "chart");
      shownView = state.view;
      box.querySelectorAll(".perf-caption").forEach(function (p) { p.hidden = p.getAttribute("data-ds") !== ds; });
      box.querySelectorAll(".perf-ttl").forEach(function (p) { p.hidden = p.getAttribute("data-tab") !== state.ds; });
      box.querySelectorAll("[data-tab-only]").forEach(function (p) { p.hidden = p.getAttribute("data-tab-only") !== state.ds; });
      box.querySelectorAll(".perf-weight, .perf-avg").forEach(function (g) { g.hidden = state.ds !== "all"; });
      box.querySelectorAll("[data-stat-only]").forEach(function (el) { el.hidden = el.getAttribute("data-stat-only") !== state.stat; });
      box.querySelectorAll(".seg").forEach(function (b) {
        var on = b.getAttribute("data-view") === state.view || b.getAttribute("data-color") === state.color || b.getAttribute("data-stat") === state.stat || b.getAttribute("data-ds") === state.ds ||
          b.getAttribute("data-metric") === state.metric || b.getAttribute("data-x") === state.x || b.getAttribute("data-weight") === state.weight || b.getAttribute("data-avg") === state.avg;
        b.classList.toggle("on", on); b.setAttribute("aria-pressed", on);
      });
      picks.forEach(function (sel) { sel.value = state[sel.getAttribute("data-axis")]; });
      // the table under the home chart: the view for this statistic and tab, with the chart's two metrics tagged
      box.querySelectorAll(".perf-tview").forEach(function (t) {
        t.hidden = t.getAttribute("data-stat") !== state.stat || t.getAttribute("data-ds") !== ds;
      });
    };
    // two axis menus: picking the metric already on the other axis swaps them
    picks.forEach(function (sel) {
      sel.addEventListener("change", function () {
        var axis = sel.getAttribute("data-axis"), other = axis === "x" ? "metric" : "x";
        if (sel.value === state[other]) state[other] = state[axis];
        state[axis] = sel.value;
        render();
      });
    });
    box.querySelectorAll(".seg").forEach(function (b) {
      b.addEventListener("click", function () {
        ["view", "color", "stat", "ds", "metric", "x", "weight", "avg"].forEach(function (k) { if (b.hasAttribute("data-" + k)) state[k] = b.getAttribute("data-" + k); });
        render();
        if (b.hasAttribute("data-weight")) setWeight(state.weight);
      });
    });
    onWeight(state, function () { if (state.ds === "all") render(); });   // other tabs don't depend on the weighting
    // a note's "GeoX tab" button opens that study's tab in this card
    box.querySelectorAll("[data-goto-ds]").forEach(function (b) {
      b.addEventListener("click", function () {
        var tab = box.querySelector('.seg[data-ds="' + b.getAttribute("data-goto-ds") + '"]');
        if (tab) { tab.click(); tab.scrollIntoView({ block: "nearest" }); }
      });
    });
    if (D.m) window.addEventListener("resize", function () {
      if (state.view !== "table" && narrowFits() !== (G === D.m)) render();
    });
    render();
  });

  // a sortable results table (Benchmarks): a column header sorts the methods within their groups, best first, and
  // again to reverse; every view in the card follows, so the order holds when the statistic or study changes
  document.querySelectorAll(".perf-chart").forEach(function (box) {
    var tables = box.querySelectorAll("table.nums.sortable");
    if (!tables.length) return;
    tables.forEach(function (tb) { tb.querySelectorAll("tbody tr:not(.sub)").forEach(function (tr, i) { tr.setAttribute("data-i", i); }); });
    var first = tables[0].querySelector("thead th[aria-sort]");
    var cur = { m: first ? first.getAttribute("data-m") : null, dir: 1 };
    var sortAll = function () {
      tables.forEach(function (tb) {
        var body = tb.tBodies[0], seg = [], parts = [];
        // a group ends at a label row or where the next row belongs to another group (an unlabeled one, such as
        // GeoLift-Legacy on the home table)
        Array.prototype.forEach.call(body.rows, function (tr) {
          if (tr.classList.contains("sub")) { parts.push(seg, tr); seg = []; }
          else if (seg.length && seg[0].getAttribute("data-g") !== tr.getAttribute("data-g")) { parts.push(seg); seg = [tr]; }
          else seg.push(tr);
        });
        parts.push(seg);
        var key = function (tr) { var td = tr.querySelector('td[data-m="' + cur.m + '"]'); return td ? parseFloat(td.getAttribute("data-k")) : 0; };
        parts.forEach(function (p) {
          if (!Array.isArray(p)) { body.appendChild(p); return; }
          p.sort(function (a, b) { return (key(a) - key(b)) * cur.dir || a.getAttribute("data-i") - b.getAttribute("data-i"); });
          p.forEach(function (tr) { body.appendChild(tr); });
        });
        tb.querySelectorAll("thead th[data-m]").forEach(function (th) {
          if (th.getAttribute("data-m") === cur.m) th.setAttribute("aria-sort", cur.dir > 0 ? "ascending" : "descending");
          else th.removeAttribute("aria-sort");
        });
      });
    };
    box.querySelectorAll(".tsort").forEach(function (b) {
      b.addEventListener("click", function () {
        var m = b.closest("th").getAttribute("data-m");
        cur.dir = m === cur.m ? -cur.dir : 1;
        cur.m = m;
        sortAll();
      });
    });
  });

  // the Benchmarks table's collapsed group (Other tools): its label button shows or hides the group in every view
  document.querySelectorAll(".perf-chart").forEach(function (box) {
    var buttons = box.querySelectorAll(".more-btn");
    buttons.forEach(function (b) {
      b.addEventListener("click", function () {
        var closed = box.classList.toggle("others-closed");
        buttons.forEach(function (o) { o.setAttribute("aria-expanded", closed ? "false" : "true"); });
      });
    });
  });

  // the home table scrolls sideways on narrow screens: fade its right edge while columns remain off-screen,
  // and step through the columns with the arrows above it
  document.querySelectorAll(".perf-table .tscroll").forEach(function (sc) {
    var view = sc.parentNode, steps = view.querySelectorAll(".tstep");
    var smooth = !(window.matchMedia && matchMedia("(prefers-reduced-motion: reduce)").matches);
    var update = function () {
      var more = sc.scrollLeft + sc.clientWidth < sc.scrollWidth - 2, back = sc.scrollLeft > 2;
      sc.classList.toggle("more", more);
      sc.style.setProperty("--sb", (sc.offsetHeight - sc.clientHeight) + "px");
      sc.classList.toggle("scrolled", back);
      view.classList.toggle("overflows", sc.scrollWidth > sc.clientWidth + 2);
      // aria-disabled, not disabled, so a focused arrow keeps keyboard focus when it reaches the end
      steps[0].setAttribute("aria-disabled", !back); steps[1].setAttribute("aria-disabled", !more);
    };
    steps.forEach(function (b) {
      b.addEventListener("click", function () {
        if (b.getAttribute("aria-disabled") === "true") return;
        var mw = sc.querySelector("thead th.method").offsetWidth, room = sc.clientWidth - mw, x = sc.scrollLeft;
        var cols = [].map.call(sc.querySelectorAll("thead tr:last-child th[data-m]"), function (th) {
          return { left: th.offsetLeft - mw, right: th.offsetLeft - mw + th.offsetWidth };
        });
        var to, end = sc.scrollWidth - sc.clientWidth, before = cols.filter(function (c) { return c.left < x - 1; });
        if (+b.getAttribute("data-step") > 0) {   // the first column cut off on the right moves up beside the method column
          var cut = cols.filter(function (c) { return c.right > x + room + 1; })[0];
          to = cut ? (cut.left > x + 1 ? cut.left : x + room) : end;
          if (end - to < 40) to = end;            // no last step of a few pixels
        } else {                                  // back by up to a screenful, always at least one column, to a column's edge
          var back = before.filter(function (c) { return c.left >= x - room - 1; })[0] || before[before.length - 1];
          to = back ? back.left : 0;
          if (to < 40) to = 0;
        }
        sc.scrollTo({ left: Math.max(0, Math.min(to, end)), behavior: smooth ? "smooth" : "auto" });
      });
    });
    sc.addEventListener("scroll", update, { passive: true });
    if (window.ResizeObserver) new ResizeObserver(update).observe(sc); else window.addEventListener("resize", update);
    update();
  });

  // Screenshots (FAQs): click or Enter opens one full size; Escape, the close button or a click outside closes it,
  // and the arrow keys step through its group. The overlay reuses each image's own source.
  document.querySelectorAll(".ui-shots").forEach(function (group) {
    var imgs = [].slice.call(group.querySelectorAll("img")), box = null, cur = 0, opener = null;
    var close = function () {
      if (!box) return;
      box.remove(); box = null;
      document.removeEventListener("keydown", onKey);
      if (opener) opener.focus();
    };
    var show = function (i) {
      cur = (i + imgs.length) % imgs.length;
      var im = imgs[cur], cap = im.closest("figure").querySelector("figcaption");
      box.querySelector(".lb-img").src = im.currentSrc || im.src;
      box.querySelector(".lb-img").alt = im.alt;
      box.querySelector(".lb-cap").textContent = (cap ? cap.textContent : "") + "  (" + (cur + 1) + " of " + imgs.length + ")";
    };
    var onKey = function (e) {
      if (e.key === "Escape") close();
      else if (e.key === "ArrowRight") show(cur + 1);
      else if (e.key === "ArrowLeft") show(cur - 1);
    };
    var open = function (i) {
      opener = imgs[i];
      box = document.createElement("div");
      box.className = "lightbox";
      box.setAttribute("role", "dialog");
      box.setAttribute("aria-modal", "true");
      box.setAttribute("aria-label", "Screenshot");
      box.innerHTML = '<button type="button" class="lb-close" aria-label="Close">&times;</button>' +
        '<figure class="lb-fig"><img class="lb-img" alt=""><figcaption class="lb-cap"></figcaption></figure>';
      box.addEventListener("click", function (e) { if (e.target === box || e.target.classList.contains("lb-close")) close(); });
      document.body.appendChild(box);
      show(i);
      document.addEventListener("keydown", onKey);
      box.querySelector(".lb-close").focus();
    };
    imgs.forEach(function (im, i) {
      im.tabIndex = 0;
      im.setAttribute("role", "button");
      im.setAttribute("aria-label", im.alt + " (opens full size)");
      im.addEventListener("click", function () { open(i); });
      im.addEventListener("keydown", function (e) { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); open(i); } });
    });
  });

  // Keep the active sidebar link in view
  var active = document.querySelector(".sidebar a.active");
  if (active) active.scrollIntoView({ block: "center" });

  // Syntax highlighting (Python, bash, JSON): a small tokenizer with no dependencies
  var PY_KW = /^(False|None|True|and|as|assert|async|await|break|class|continue|def|del|elif|else|except|finally|for|from|global|if|import|in|is|lambda|nonlocal|not|or|pass|raise|return|try|while|with|yield)$/;
  function esc(s) { return s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;"); }
  function highlight(code, lang) {
    var rules;
    if (lang === "python") {
      rules = [
        ["tok-com", /#[^\n]*/y],
        ["tok-str", /(?:[rbfu]{0,2})("""[\s\S]*?"""|'''[\s\S]*?'''|"(?:\\.|[^"\\\n])*"|'(?:\\.|[^'\\\n])*')/y],
        ["tok-num", /\b\d[\d_]*(?:\.\d+)?(?:e[+-]?\d+)?\b/y],
        ["word", /[A-Za-z_][A-Za-z0-9_]*/y]
      ];
    } else if (lang === "bash" || lang === "shell") {
      rules = [
        ["tok-com", /#[^\n]*/y],
        ["tok-str", /"(?:\\.|[^"\\])*"|'[^']*'/y],
        ["tok-kw", /\b(?:pip|python3?|curl|git|cd|export)\b/y]
      ];
    } else if (lang === "json") {
      rules = [
        ["tok-fn", /"(?:\\.|[^"\\])*"(?=\s*:)/y],
        ["tok-str", /"(?:\\.|[^"\\])*"/y],
        ["tok-num", /-?\b\d+(?:\.\d+)?\b/y],
        ["tok-kw", /\b(?:true|false|null)\b/y]
      ];
    } else {
      return null;
    }
    var out = "", i = 0, plain = "";
    while (i < code.length) {
      var matched = false;
      for (var r = 0; r < rules.length; r++) {
        var re = rules[r][1];
        re.lastIndex = i;
        var m = re.exec(code);
        if (m && m.index === i && m[0].length) {
          out += esc(plain); plain = "";
          var cls = rules[r][0], txt = m[0];
          if (cls === "word") {
            if (PY_KW.test(txt)) cls = "tok-kw";
            else if (code.charAt(i + txt.length) === "(") cls = "tok-fn";
            else cls = null;
          }
          out += cls ? '<span class="' + cls + '">' + esc(txt) + "</span>" : esc(txt);
          i += txt.length; matched = true; break;
        }
      }
      if (!matched) { plain += code.charAt(i); i++; }
    }
    return out + esc(plain);
  }
  document.querySelectorAll("pre > code").forEach(function (el) {
    var m = /language-(\w+)/.exec(el.className);
    if (m) {
      var h = highlight(el.textContent, m[1]);
      if (h !== null) el.innerHTML = h;
    }
    if (el.closest(".code-output")) return;
    var btn = document.createElement("button");
    btn.className = "copy-btn"; btn.type = "button"; btn.textContent = "Copy";
    btn.addEventListener("click", function () {
      var done = function () { btn.textContent = "Copied"; setTimeout(function () { btn.textContent = "Copy"; }, 1200); };
      var fallback = function () {
        var ta = document.createElement("textarea"); ta.value = el.textContent; document.body.appendChild(ta);
        ta.select(); try { document.execCommand("copy"); done(); } catch (e) {} document.body.removeChild(ta);
      };
      if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(el.textContent).then(done, fallback);
      else fallback();
    });
    el.parentNode.appendChild(btn);
  });

  // Table-of-contents scroll spy
  if (tocObserver) { tocObserver.disconnect(); tocObserver = null; }
  var tocLinks = Array.prototype.slice.call(document.querySelectorAll(".toc:not(.post-rail) a"));   // the blog rail follows the scroll position below
  if (tocLinks.length && "IntersectionObserver" in window) {
    var byId = {};
    tocLinks.forEach(function (a) { byId[a.getAttribute("href").slice(1)] = a; });
    var visible = {};
    var obs = tocObserver = new IntersectionObserver(function (entries) {
      entries.forEach(function (e) { visible[e.target.id] = e.isIntersecting; });
      var heads = document.querySelectorAll("article h2[id], article h3[id]");
      for (var k = 0; k < heads.length; k++) {
        if (visible[heads[k].id]) {
          tocLinks.forEach(function (a) { a.classList.remove("active"); });
          if (byId[heads[k].id]) byId[heads[k].id].classList.add("active");
          break;
        }
      }
    }, { rootMargin: "-60px 0px -65% 0px" });
    document.querySelectorAll("article h2[id], article h3[id]").forEach(function (h) { obs.observe(h); });
  }
  // Blog posts: a reading-progress bar under the top bar, Copy link, and the narrow-screen contents list
  var progress = document.querySelector(".post-progress span"), postBody = document.querySelector("body.blog article");
  if (progress && postBody) {
    var ticking = false;
    var railLinks = Array.prototype.slice.call(document.querySelectorAll(".post-rail a"));
    var railHrefs = railLinks.map(function (a) { return a.getAttribute("href"); });
    var railHeads = railHrefs.map(function (href) { return document.getElementById(decodeURIComponent(href.slice(1))); });
    var measure = function () {
      ticking = false;
      var top = document.querySelector(".topbar").offsetHeight, y = window.scrollY, vh = window.innerHeight, r = postBody.getBoundingClientRect();
      var start = r.top + y - top, end = r.bottom + y - vh;
      progress.style.transform = "scaleX(" + (end > start ? Math.min(1, Math.max(0, (y - start) / (end - start))) : 0) + ")";
      // the current section: the last heading above a line a third of the way down the window, except that the
      // heading the address points to wins while it sits where the jump put it (or is in view at the end of the
      // page), and at the end the last heading in view wins, since the last ones may never reach the line
      var line = top + (vh - top) * 0.33, cur = -1, seen = -1, atEnd = y >= document.documentElement.scrollHeight - vh - 1;
      var tops = railHeads.map(function (h) { return h ? h.getBoundingClientRect().top : Infinity; });
      tops.forEach(function (t, i) { if (t <= line) cur = i; if (t < vh) seen = i; });
      var k = railHrefs.indexOf(location.hash);
      var jumpTop = parseFloat(getComputedStyle(document.documentElement).scrollPaddingTop) || top;
      if (k >= 0 && tops[k] >= top && tops[k] < vh && (atEnd || Math.abs(tops[k] - jumpTop) < 2)) cur = k;
      else if (atEnd && seen > cur) cur = seen;
      railLinks.forEach(function (a, i) { a.classList.toggle("active", i === cur); });
    };
    var onScroll = function () {
      if (!progress.isConnected) { window.removeEventListener("scroll", onScroll); window.removeEventListener("resize", onScroll); window.removeEventListener("hashchange", onScroll); return; }
      if (!ticking) { ticking = true; requestAnimationFrame(measure); }
    };
    window.addEventListener("scroll", onScroll, { passive: true });
    window.addEventListener("resize", onScroll);
    window.addEventListener("hashchange", onScroll);   // a jump that doesn't scroll (already at the end of the page)
    measure();
  }
  document.querySelectorAll(".post-copy").forEach(function (b) {
    if (!/^https?:$/.test(location.protocol)) {   // no address of its own to share (a single-page bundle, or opened from disk)
      var row = b.parentNode;
      b.remove();
      if (!row.querySelector(".chip")) row.remove();
      return;
    }
    var label = b.querySelector("span");
    b.addEventListener("click", function () {
      var url = location.href.split("#")[0];
      var done = function () {
        b.classList.add("done"); label.textContent = "Link copied";
        setTimeout(function () { b.classList.remove("done"); label.textContent = "Copy link"; }, 1800);
      };
      var fallback = function () {
        var ta = document.createElement("textarea"), ok = false;
        ta.value = url; ta.setAttribute("readonly", ""); ta.style.cssText = "position:fixed;top:0;left:0;opacity:0";
        document.body.appendChild(ta); ta.select();
        try { ok = document.execCommand("copy"); } catch (e) {}
        document.body.removeChild(ta);
        if (ok) done(); else window.prompt("Copy this link", url);
      };
      if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(url).then(done, fallback);
      else fallback();
    });
  });
  document.querySelectorAll(".post-toc a").forEach(function (a) {
    // read before the one-page bundle turns the href into a route; scroll again once the list has closed
    var target = document.getElementById(decodeURIComponent(a.getAttribute("href").slice(1)));
    a.addEventListener("click", function () { a.closest("details").open = false; if (target) target.scrollIntoView(); });
  });
  // LaTeX in the page (\( ... \) and \[ ... \]) becomes MathML
  if (window.XTex) window.XTex.render(document.querySelector("article"));
  openSection(location.hash.slice(1));
  }
  window.GeoLiftSite = { initPage: initPage };
  initPage();

  // Client-side search over the prebuilt index
  var input = document.getElementById("search-input");
  var box = document.getElementById("search-results");
  var index = window.SEARCH_INDEX || [];
  var sel = -1;
  function snippet(text, terms) {
    var lower = text.toLowerCase(), pos = -1;
    for (var t = 0; t < terms.length && pos < 0; t++) pos = lower.indexOf(terms[t]);
    if (pos < 0) return escHtml(text.slice(0, 140)) + "…";
    var start = Math.max(0, pos - 60), s = escHtml(text.slice(start, start + 180));
    terms.forEach(function (term) {
      s = s.replace(new RegExp("(" + term.replace(/[.*+?^${}()|[\]\\]/g, "\\$&") + ")", "ig"), "<mark>$1</mark>");
    });
    return (start ? "…" : "") + s + "…";
  }
  function search(q) {
    var terms = q.toLowerCase().split(/\s+/).filter(function (t) { return t.length > 1; });
    if (!terms.length) { box.hidden = true; return; }
    var results = [];
    index.forEach(function (p) {
      var title = p.t.toLowerCase(), body = p.x.toLowerCase(), score = 0, ok = true, anchor = "";
      terms.forEach(function (t) {
        var s = 0;
        if (title.indexOf(t) >= 0) s += 10;
        p.h.forEach(function (h) { if (h[1].toLowerCase().indexOf(t) >= 0) { s += 4; if (!anchor) anchor = h[0]; } });
        var c = body.split(t).length - 1;
        s += Math.min(c, 10);
        if (!s) ok = false;
        score += s;
      });
      if (ok) results.push({ p: p, score: score, anchor: anchor });
    });
    results.sort(function (a, b) { return b.score - a.score; });
    sel = -1;
    box.innerHTML = results.length
      ? results.slice(0, 12).map(function (r) {
          return '<a href="' + r.p.u + (r.anchor ? "#" + r.anchor : "") + '"><div class="sr-sec">' + escHtml(r.p.s) +
            '</div><div class="sr-title">' + escHtml(r.p.t) + '</div><div class="sr-snip">' + snippet(r.p.x, terms) + "</div></a>";
        }).join("")
      : '<div class="sr-empty">No results for “' + escHtml(q) + "”</div>";
    box.hidden = false;
  }
  input.addEventListener("input", function () { search(input.value); });
  input.addEventListener("keydown", function (e) {
    var links = box.querySelectorAll("a");
    if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      e.preventDefault();
      sel = Math.max(0, Math.min(links.length - 1, sel + (e.key === "ArrowDown" ? 1 : -1)));
      links.forEach(function (a, k) { a.classList.toggle("sel", k === sel); });
    } else if (e.key === "Enter" && links.length) {
      links[Math.max(sel, 0)].click();
    } else if (e.key === "Escape") {
      box.hidden = true; input.blur();
    }
  });
  document.addEventListener("click", function (e) { if (!e.target.closest(".search")) box.hidden = true; });
  document.addEventListener("keydown", function (e) {
    if (e.key === "/" && document.activeElement !== input) { e.preventDefault(); input.focus(); }
  });
})();
