/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Shared helpers for the variance and model-selection vignettes. Every fit goes through the same
// estimator code as the point-estimator walkthroughs (GL.est), on panels cut from the shared
// simulated dataset.
(function (G) {
  "use strict";
  const GL = G.GL, E = GL.est;
  const V = (GL.vg = {});
  // sel.tr(ms): a transition, or the selection itself when ms is 0, so instant updates don't wait for a frame
  if (!d3.selection.prototype.tr) d3.selection.prototype.tr = function (ms) { return ms > 0 ? this.transition().duration(ms) : this.interrupt(); };
  V.EST = [
    { key: "sc", name: "SC" },
    { key: "asc", name: "ASC" },
    { key: "sdid", name: "SDID" },
    { key: "gsdid", name: "GSDID" },
  ];
  V.NAME = { sc: "SC", asc: "ASC", sdid: "SDID", gsdid: "GSDID" };

  // A panel with the given donors and test series, start week T0 and length T. The test series is
  // the average of the test geos, as in the estimators; a geo listed twice counts twice.
  V.panel = function (donors, testSeries, T0, T) {
    const cut = (y) => y.slice(0, T);
    const treated = testSeries.map((y, i) => ({ name: "Test " + (i + 1), y: cut(y) }));
    const trY = Array.from({ length: T }, (_, t) => treated.reduce((s, u) => s + u.y[t], 0) / treated.length);
    return { T, T0, J: donors.length, donors: donors.map((d) => ({ name: d.name, y: cut(d.y) })), treated, trY };
  };

  // Fit one estimator. opt.zeta / opt.alpha freeze SDID's unit-weight penalty and GSDID's ridge penalty.
  V.fit = function (D, key, opt = {}) {
    if (key === "sc") return E.sc(D);
    if (key === "asc") return E.asc(D, E.sc(D));
    const s = E.sdid(D, opt);
    return key === "sdid" ? s : E.gsdid(D, s, opt);
  };

  V.mean = (a) => a.reduce((s, x) => s + x, 0) / a.length;
  // ---- Penalty selection modeled on the scmtools engine's defaults (grid size and spacing, 1-SE rule, zeta by 70/30 CV).
  // Unlike the scmtools engine, the GSDID ridge here has no unpenalized intercept and doesn't center the donors (components/_solvers.py, methods/sdid_model.py, methods/gsdid_model.py, utils/crossvalidation.py).
  const LA = GL.LA;
  // _generate_aug_lambdas: lambda_max * (ratio^(1/n))^k, k = 0..n-1; lambda_max = top squared singular value
  V.grid = (B, n = 20, ratio = 1e-8) => { const top = LA.topEig(B), sc = Math.pow(ratio, 1 / n); return Array.from({ length: n }, (_, k) => top * Math.pow(sc, k)); };
  // CrossValidationResult.best_lambda
  V.best = (lams, mean, se, min1se) => {
    let a = 0; mean.forEach((m, i) => { if (m < mean[a]) a = i; });
    if (!min1se) return lams[a];
    const thr = mean[a] + se[a]; let b = -Infinity;
    lams.forEach((l, i) => { if (mean[i] <= thr && l > b) b = l; });
    return b;
  };
  const meanSe = (rows, k) => { const v = rows.map((r) => r[k]), m = LA.mean(v); return [m, Math.sqrt(LA.mean(v.map((x) => (x - m) ** 2))) / Math.sqrt(v.length)]; };
  // _cross_validate_aug_lambda: leave-one-period-out, SC refit per fold, 1-SE
  V.ascLambda = (D, iters = 3000) => {
    const B = E.preMatrix(D), A = D.trY.slice(0, D.T0), lams = V.grid(B), rows = [];
    const wFull = GL.simplexLS(B, A, { iters }).w;            // each fold drops one period: start from here
    for (let h = 0; h < D.T0; h++) {
      const Bt = B.filter((_, t) => t !== h), At = A.filter((_, t) => t !== h);
      const wsc = GL.simplexLS(Bt, At, { iters: Math.round(iters / 6), w0: wFull }).w;
      rows.push(lams.map((lam) => { const w = E.ridgeAug(Bt, At, wsc, lam).map((v, j) => v + wsc[j]); return (A[h] - LA.dot(B[h], w)) ** 2; }));
    }
    const ms = lams.map((_, k) => meanSe(rows, k));
    return V.best(lams, ms.map((x) => x[0]), ms.map((x) => x[1]), true);
  };
  V.asc = (D, lam, iters = 3000) => {
    const sc = GL.simplexLS(E.preMatrix(D), D.trY.slice(0, D.T0), { iters });
    const B = E.preMatrix(D), A = D.trY.slice(0, D.T0);
    if (lam == null) lam = V.ascLambda(D, iters);
    const w = E.ridgeAug(B, A, sc.w, lam).map((v, j) => v + sc.w[j]), cf = E.path(D, w);
    return Object.assign({ lam, w, cf }, E.lift(D, D.trY, cf));
  };
  // _runCVforUnitRegularization: 20 penalties in [0, zeta], fit on first 70% of pre-period, MSE on the rest
  V.sdidZeta = (D) => {
    const T0 = D.T0, Tp = D.T - T0, Ntr = D.treated.length, diffs = [];
    D.donors.forEach((d) => { for (let t = 1; t < T0; t++) diffs.push(d.y[t] - d.y[t - 1]); });
    const md = LA.mean(diffs), sd = Math.sqrt(LA.mean(diffs.map((x) => (x - md) ** 2)));
    const zeta = Math.pow(Ntr * Tp, 0.25) * sd, Tcv = Math.floor(T0 * 0.7), B = E.preMatrix(D), y = D.trY;
    let best = 0, bestErr = Infinity;
    for (let i = 0; i < 20; i++) {
      const pen = (zeta * i) / 19;
      const f = GL.simplexLS(B.slice(0, Tcv), y.slice(0, Tcv), { intercept: true, ridge: Tcv * pen * pen, iters: 3000 });
      let e = 0; for (let t = Tcv; t < T0; t++) e += (y[t] - f.b0 - LA.dot(B[t], f.w)) ** 2;
      e /= T0 - Tcv;
      if (e < bestErr) { bestErr = e; best = pen; }
    }
    return { zeta: best, zetaDefault: zeta };
  };
  // _ridge_loo_cv_lambda(b.T, g) without its intercept: leave-one-donor-out via the hat matrix, 1-SE
  V.gsdidAlpha = (D, s) => {
    const T0 = D.T0, B = E.preMatrix(D), X = LA.transpose(B);   // J x T0, one row per donor
    const g = D.donors.map((d) => LA.mean(d.y.slice(T0)) - LA.dot(s.lam, d.y.slice(0, T0)));
    const lams = V.grid(B), gram = LA.gram(B);                  // B B^T = X^T X (T0 x T0)
    const xty = LA.tVec(X, g), mean = [], se = [];
    lams.forEach((lam) => {
      const A = gram.map((r, i) => r.map((v, j) => v + (i === j ? lam : 0)));
      const beta = LA.solve(A, xty);
      const errs = X.map((x, i) => {
        const h = LA.dot(x, LA.solve(A, x));                     // h_ii = x_i (X^T X + lam I)^-1 x_i^T
        return ((g[i] - LA.dot(x, beta)) / (1 - h)) ** 2;
      });
      const m = LA.mean(errs); mean.push(m); se.push(Math.sqrt(LA.mean(errs.map((e) => (e - m) ** 2))) / Math.sqrt(errs.length));
    });
    return V.best(lams, mean, se, true);
  };

  V.sd = (a) => { const m = V.mean(a); return Math.sqrt(a.reduce((s, x) => s + (x - m) ** 2, 0) / (a.length - 1)); };
  V.mse = (a, b, from, to) => { let s = 0; for (let t = from; t < to; t++) s += (a[t] - b[t]) ** 2; return s / (to - from); };
  V.argmin = (obj) => Object.keys(obj).reduce((a, b) => (obj[b] < obj[a] ? b : a));

  // two-sided 95% Student-t cutoffs
  const TQ = { 1: 12.706, 2: 4.303, 3: 3.182, 4: 2.776, 5: 2.571, 6: 2.447, 7: 2.365, 8: 2.306, 9: 2.262, 10: 2.228, 11: 2.201, 12: 2.179,
    13: 2.160, 14: 2.145, 15: 2.131, 16: 2.120, 17: 2.110, 18: 2.101, 19: 2.093, 20: 2.086, 21: 2.080, 22: 2.074, 23: 2.069, 24: 2.064, 25: 2.060 };
  V.t975 = (df) => TQ[df] || 1.96;

  // seeded draws. Poisson(mu) is a sum of Poisson(<=30) pieces, so the product method never underflows.
  const knuth = (r, mu) => { const L = Math.exp(-mu); let k = 0, p = r(); while (p > L) { k++; p *= r(); } return k; };
  V.poisson = (r, mu) => { let k = 0; while (mu > 30) { k += knuth(r, 30); mu -= 30; } return k + knuth(r, mu); };
  V.binom = (r, n, p) => { let x = 0; for (let i = 0; i < n; i++) if (r() < p) x++; return x; };

  // Run fn(0..n-1) in short time slices so the page stays responsive. Results fill in order;
  // upto(k) resolves once result k exists. Stops when alive() turns false (the page was left).
  V.queue = function (n, fn, alive) {
    const res = [], waiters = [];
    let i = 0;
    const api = {
      res, n, onProgress: null,
      done: () => res.length >= n,
      upto(k) { k = Math.min(k, n - 1); return res.length > k ? Promise.resolve(res) : new Promise((ok) => waiters.push([k, ok])); },
      all() { return api.upto(n - 1); },
    };
    const slice = () => {
      if (alive && !alive()) return;
      const t0 = performance.now();
      while (i < n && performance.now() - t0 < 24) res.push(fn(i++));
      const ready = waiters.filter((w) => res.length > w[0]);                     // in the order they were asked for
      ready.forEach((w) => { waiters.splice(waiters.indexOf(w), 1); w[1](res); });
      if (api.onProgress) api.onProgress(res.length);
      if (i < n) next();
    };
    // yield through a message channel: unlike setTimeout it isn't clamped in background tabs
    const ch = new MessageChannel();
    ch.port1.onmessage = slice;
    const next = () => ch.port2.postMessage(0);
    next();
    return api;
  };

  // A step that awaits computation must not draw after the reader has moved to another step.
  let token = 0;
  V.guard = () => { const id = ++token; return () => id === token; };

  V.alive = () => { const root = document.getElementById("method-root"); return () => root.isConnected; };
  V.caption = (text) => { const c = document.querySelector("#method-root .caption"); if (c) c.textContent = text; };
  V.legend = (keys) => `<p class="vg-legend">${keys.map((k) => `<span><i class="sw est-${k}"></i>${V.NAME[k]}</span>`).join("")}</p>`;

  // horizontal bars, one per estimator. Values above opt.cap are drawn to the cap with a break mark.
  V.estBars = function (sel, o = {}) {
    const W = o.width || 760, H = o.height || 170, m = { t: 26, r: 150, b: 10, l: 64 };
    const svg = d3.select(sel).append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart");
    const title = svg.append("text").attr("class", "panel-title").attr("x", m.l).attr("y", 14);
    const y = d3.scaleBand().domain(V.EST.map((e) => e.key)).range([m.t, H - m.b]).padding(0.28);
    const x = d3.scaleLinear().range([m.l, W - m.r]);
    svg.append("g").selectAll("text").data(V.EST).join("text").attr("class", "hbar-label").attr("x", m.l - 10)
      .attr("y", (e) => y(e.key) + y.bandwidth() / 2 + 4).attr("text-anchor", "end").text((e) => e.name);
    const gb = svg.append("g"), gk = svg.append("g"), gv = svg.append("g");
    const fmt = o.fmt || ((v) => v.toFixed(2));
    const api = {
      svg,
      title(t) { title.text(t); return api; },
      update(vals, dur = 0, opt = {}) {
        const data = V.EST.map((e) => ({ key: e.key, v: vals[e.key] }));
        const ok = data.filter((d) => d.v != null && isFinite(d.v)).map((d) => d.v);
        const cap = opt.cap || Infinity;
        x.domain([0, Math.max(1e-9, Math.min(cap, d3.max(ok) || 1))]);
        const w = (d) => (d.v == null || !isFinite(d.v) ? 0 : Math.max(2, x(Math.min(d.v, cap)) - m.l));
        gb.selectAll("rect").data(data, (d) => d.key).join("rect").attr("class", (d) => "est-bar est-" + d.key + (opt.best && opt.best !== d.key ? " dim" : ""))
          .attr("x", m.l).attr("y", (d) => y(d.key)).attr("height", y.bandwidth()).attr("rx", 3)
          .tr(dur).attr("width", w);
        gk.selectAll("path").data(data.filter((d) => d.v > cap), (d) => d.key).join("path").attr("class", "brk")
          .attr("d", (d) => { const xb = m.l + w(d) - 14, y0 = y(d.key) - 2, y1 = y0 + y.bandwidth() + 4; return `M${xb},${y1} L${xb + 6},${y0} M${xb + 6},${y1} L${xb + 12},${y0}`; });
        gv.selectAll("text").data(data, (d) => d.key).join("text").attr("class", (d) => "hbar-val" + (opt.best === d.key ? " best" : ""))
          .attr("y", (d) => y(d.key) + y.bandwidth() / 2 + 4)
          .tr(dur).attr("x", (d) => m.l + w(d) + 8)
          .text((d) => (d.v == null || !isFinite(d.v) ? "…" : fmt(d.v)) + (opt.best === d.key ? "   lowest" : ""));
        return api;
      },
    };
    return api;
  };

  // dots on a horizontal axis, with an optional marker and shaded interval
  V.strip = function (sel, o = {}) {
    const W = o.width || 760, H = o.height || 150, m = { t: 34, r: 24, b: 30, l: 24 };
    const svg = d3.select(sel).append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart");
    const title = svg.append("text").attr("class", "panel-title").attr("x", m.l).attr("y", 14);
    const x = d3.scaleLinear().range([m.l, W - m.r]);
    const band = svg.append("rect").attr("class", "ci-band").attr("y", m.t - 4).attr("height", H - m.b - m.t + 4).style("opacity", 0);
    const ax = svg.append("g").attr("class", "axis x").attr("transform", `translate(0,${H - m.b})`);
    const zero = svg.append("line").attr("class", "zero").attr("y1", m.t - 4).attr("y2", H - m.b);
    const gd = svg.append("g"), mk = svg.append("g");
    const yMid = (m.t + H - m.b) / 2;
    const api = {
      svg, x,
      title(t) { title.text(t); return api; },
      update(vals, dur = 0, opt = {}) {
        const all = vals.concat(opt.marker == null ? [] : [opt.marker]).concat(opt.band || []).concat(opt.domainPad || []).concat([0]);
        const ext = d3.extent(all), pad = (ext[1] - ext[0]) * 0.06 || 1;
        x.domain(opt.domain || [ext[0] - pad, ext[1] + pad]);
        ax.tr(dur).call(d3.axisBottom(x).ticks(7).tickFormat(opt.fmt || null).tickSize(4)).call((g) => g.select(".domain").remove());
        zero.tr(dur).attr("x1", x(0)).attr("x2", x(0));
        gd.selectAll("circle").data(vals.map((v, i) => ({ v, i }))).join(
          (en) => en.append("circle").attr("class", "pt vg-dot").attr("r", 5.5).attr("cx", (d) => x(d.v)).attr("cy", yMid).style("opacity", 0),
        ).classed("hi", (d) => d.i === opt.highlight)
          .tr(dur).style("opacity", 1).attr("cx", (d) => x(d.v)).attr("cy", (d) => yMid + (((d.i * 7) % 5) - 2) * 7);
        const mkd = opt.marker == null ? [] : [opt.marker];
        mk.selectAll("line").data(mkd).join("line").attr("class", "vg-marker").attr("y1", m.t - 6).attr("y2", H - m.b)
          .tr(dur).attr("x1", (d) => x(d)).attr("x2", (d) => x(d));
        mk.selectAll("text").data(mkd).join("text").attr("class", "note").attr("y", m.t - 10).attr("text-anchor", "middle")
          .tr(dur).attr("x", (d) => x(d)).text(opt.markerLabel || "");
        if (opt.band) band.tr(dur).attr("x", x(opt.band[0])).attr("width", Math.max(0, x(opt.band[1]) - x(opt.band[0]))).style("opacity", 1);
        else band.tr(dur).style("opacity", 0);
        return api;
      },
    };
    return api;
  };

  // histogram of draws on a fixed domain, with an optional marker and interval
  V.hist = function (sel, o = {}) {
    const W = o.width || 760, H = o.height || 190, m = { t: 34, r: 24, b: 30, l: 24 };
    const svg = d3.select(sel).append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart");
    const title = svg.append("text").attr("class", "panel-title").attr("x", m.l).attr("y", 14);
    const x = d3.scaleLinear().domain(o.domain).range([m.l, W - m.r]);
    const y = d3.scaleLinear().range([H - m.b, m.t]);
    const band = svg.append("rect").attr("class", "ci-band").attr("y", m.t - 4).attr("height", H - m.b - m.t + 4).style("opacity", 0);
    svg.append("g").attr("class", "axis x").attr("transform", `translate(0,${H - m.b})`)
      .call(d3.axisBottom(x).ticks(8).tickFormat(o.fmt || null).tickSize(4)).call((g) => g.select(".domain").remove());
    const gb = svg.append("g"), mk = svg.append("g");
    const bins = d3.range(o.domain[0], o.domain[1] + 1e-9, (o.domain[1] - o.domain[0]) / (o.bins || 30));
    const api = {
      svg, x,
      title(t) { title.text(t); return api; },
      update(vals, dur = 0, opt = {}) {
        const hb = d3.bin().domain(o.domain).thresholds(bins)(vals.map((v) => Math.max(o.domain[0], Math.min(o.domain[1] - 1e-9, v))));
        y.domain([0, Math.max(opt.yMax || 0, d3.max(hb, (b) => b.length) || 1)]);
        gb.selectAll("rect").data(hb).join("rect").attr("class", "vg-hbar").attr("x", (b) => x(b.x0) + 1).attr("width", (b) => Math.max(0, x(b.x1) - x(b.x0) - 2))
          .tr(dur).attr("y", (b) => y(b.length)).attr("height", (b) => y(0) - y(b.length));
        const mkd = opt.marker == null ? [] : [opt.marker];
        mk.selectAll("line").data(mkd).join("line").attr("class", "vg-marker").attr("y1", m.t - 6).attr("y2", H - m.b).attr("x1", (d) => x(d)).attr("x2", (d) => x(d));
        mk.selectAll("text").data(mkd).join("text").attr("class", "note").attr("y", m.t - 10).attr("text-anchor", "middle").attr("x", (d) => x(d)).text(opt.markerLabel || "");
        if (opt.band) band.tr(dur).attr("x", x(opt.band[0])).attr("width", Math.max(0, x(opt.band[1]) - x(opt.band[0]))).style("opacity", 1);
        else band.tr(dur).style("opacity", 0);
        return api;
      },
    };
    return api;
  };
})(typeof window !== "undefined" ? window : globalThis);
