/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function (G) {
  "use strict";
  const GL = (G.GL = G.GL || {});

  // ---------- random ----------
  GL.rng = function (seed) {
    let a = seed >>> 0;
    return function () {
      a = (a + 0x6d2b79f5) | 0;
      let t = Math.imul(a ^ (a >>> 15), 1 | a);
      t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  };
  GL.gauss = function (r) {
    let u = 0;
    while (!u) u = r();
    return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * r());
  };

  // ---------- linear algebra (arrays of rows) ----------
  const LA = (GL.LA = {});
  LA.dot = (a, b) => {
    let s = 0;
    for (let i = 0; i < a.length; i++) s += a[i] * b[i];
    return s;
  };
  LA.mean = (a) => a.reduce((s, x) => s + x, 0) / a.length;
  LA.matVec = (M, v) => M.map((row) => LA.dot(row, v));
  LA.tVec = (M, v) => {
    const out = new Array(M[0].length).fill(0);
    for (let i = 0; i < M.length; i++) for (let j = 0; j < out.length; j++) out[j] += M[i][j] * v[i];
    return out;
  };
  LA.transpose = (M) => M[0].map((_, j) => M.map((r) => r[j]));
  LA.gram = (M) => M.map((a) => M.map((b) => LA.dot(a, b)));
  LA.solve = (A, b) => {
    const n = b.length, M = A.map((r, i) => [...r, b[i]]);
    for (let c = 0; c < n; c++) {
      let p = c;
      for (let r = c + 1; r < n; r++) if (Math.abs(M[r][c]) > Math.abs(M[p][c])) p = r;
      [M[c], M[p]] = [M[p], M[c]];
      for (let r = c + 1; r < n; r++) {
        const f = M[r][c] / M[c][c];
        for (let k = c; k <= n; k++) M[r][k] -= f * M[c][k];
      }
    }
    const x = new Array(n).fill(0);
    for (let r = n - 1; r >= 0; r--) {
      let s = M[r][n];
      for (let k = r + 1; k < n; k++) s -= M[r][k] * x[k];
      x[r] = s / M[r][r];
    }
    return x;
  };
  LA.topEig = (M) => {
    // largest eigenvalue of MᵀM
    let v = new Array(M[0].length).fill(1 / Math.sqrt(M[0].length)), L = 1;
    for (let k = 0; k < 80; k++) {
      const u = LA.tVec(M, LA.matVec(M, v));
      L = Math.hypot(...u);
      v = u.map((x) => x / L);
    }
    return L;
  };
  LA.projSimplex = (v) => {
    const u = [...v].sort((a, b) => b - a);
    let css = 0, theta = 0;
    for (let i = 0; i < u.length; i++) {
      css += u[i];
      const t = (css - 1) / (i + 1);
      if (u[i] - t > 0) theta = t;
    }
    return v.map((x) => Math.max(x - theta, 0));
  };

  // Least squares on the simplex: min ‖y − b0 − Xw‖² + ridge‖w‖², w ≥ 0, Σw = 1.
  // Accelerated projected gradient; snapshots record the optimizer's path for animation.
  GL.simplexLS = function (X, y, opt = {}) {
    const n = X.length, J = X[0].length, ridge = opt.ridge || 0, iters = opt.iters || 3000;
    let Xc = X, yc = y, colMeans = new Array(J).fill(0), yMean = 0;
    if (opt.intercept) {
      X.forEach((r) => r.forEach((v, j) => (colMeans[j] += v / n)));
      yMean = LA.mean(y);
      Xc = X.map((r) => r.map((v, j) => v - colMeans[j]));
      yc = y.map((v) => v - yMean);
    }
    const step = 1 / (2 * (LA.topEig(Xc) + ridge));
    const grad = (w) => {
      const r = LA.matVec(Xc, w).map((p, i) => p - yc[i]);
      return LA.tVec(Xc, r).map((g, j) => 2 * g + 2 * ridge * w[j]);
    };
    const b0 = (w) => (opt.intercept ? yMean - LA.dot(colMeans, w) : 0);
    const snapAt = new Set();
    for (let k = 0; k < 60; k++) snapAt.add(Math.round(Math.pow(iters, k / 59)));
    let w = opt.w0 ? opt.w0.slice() : new Array(J).fill(1 / J), z = w.slice(), t = 1;
    const snaps = [{ it: 0, w: w.slice(), b0: b0(w) }];
    for (let it = 1; it <= iters; it++) {
      const g = grad(z);
      const wNew = LA.projSimplex(z.map((zj, j) => zj - step * g[j]));
      const tNew = (1 + Math.sqrt(1 + 4 * t * t)) / 2;
      z = wNew.map((x, j) => x + ((t - 1) / tNew) * (x - w[j]));
      w = wNew;
      t = tNew;
      if (snapAt.has(it)) snaps.push({ it, w: w.slice(), b0: b0(w) });
    }
    return { w, b0: b0(w), snaps };
  };

  // ---------- simulated panel ----------
  const CITIES = ["Austin", "Boise", "Charlotte", "Dayton", "El Paso", "Fresno", "Grand Rapids", "Hartford", "Indianapolis", "Jackson", "Knoxville", "Lubbock", "Madison", "Norfolk", "Omaha", "Peoria", "Reno", "Spokane", "Tulsa", "Wichita"];
  const TREATED = ["Denver", "Portland", "Tucson", "Raleigh", "Columbus", "Richmond"];

  // y_it = mu + a·trend + b·season13 + c·season26 + d·shock + e·shift + noise
  GL.makePanel = function (cfg) {
    const r = GL.rng(cfg.seed), T = cfg.T || 52, T0 = cfg.T0 || 40, J = cfg.J || 14;
    const sigma = cfg.noise == null ? 1.3 : cfg.noise;
    const shiftAt = cfg.shiftAt || 1e9;
    let w = 0;
    const F = Array.from({ length: T }, (_, t) => {
      w = 0.8 * w + 0.6 * GL.gauss(r);
      return {
        a: (t / (T - 1)) * 20,
        b: Math.sin((2 * Math.PI * t) / 13) * 7,
        c: Math.cos((2 * Math.PI * t) / 26 + 0.6) * 5,
        d: w * 4,
        e: 10 / (1 + Math.exp(-(t - shiftAt) * 1.5)),
      };
    });
    const series = (p, noiseSeed) => {
      const rr = GL.rng(noiseSeed);
      return F.map((f) => p.mu + p.a * f.a + p.b * f.b + p.c * f.c + p.d * f.d + p.e * f.e + sigma * GL.gauss(rr));
    };
    const U = (lo, hi) => lo + (hi - lo) * r();
    const params = Array.from({ length: J }, () => ({ mu: U(78, 122), a: U(-0.6, 1), b: U(-0.8, 0.9), c: U(-1, 1), d: U(-0.5, 1), e: cfg.shiftAt ? U(0, 1) : 0 }));
    const donors = params.map((p, j) => ({ name: CITIES[j], p, y: series(p, cfg.seed * 101 + j) }));
    const tParams = cfg.treated(params, r);
    const ramp = (k) => Math.min(1, (k + 1) / 2);
    const treated = tParams.map((p, i) => {
      const y0 = series(p, cfg.seed * 977 + i);
      const y = y0.map((v, t) => (t >= T0 ? v * (1 + cfg.lift * ramp(t - T0)) : v));
      return { name: TREATED[i], p, y, y0 };
    });
    const avg = (key) => Array.from({ length: T }, (_, t) => LA.mean(treated.map((u) => u[key][t])));
    const trY = avg("y"), trY0 = avg("y0");
    let num = 0, den = 0;
    for (let t = T0; t < T; t++) { num += trY[t] - trY0[t]; den += trY0[t]; }
    return { T, T0, J, donors, treated, trY, trY0, trueLift: num / den, trueAtt: num / (T - T0) };
  };

  // mix donor parameters with weights {index: weight}
  GL.mix = function (params, wts, over = {}) {
    const keys = ["mu", "a", "b", "c", "d", "e"], p = {};
    keys.forEach((k) => (p[k] = Object.entries(wts).reduce((s, [j, w]) => s + w * params[j][k], 0)));
    return Object.assign(p, over);
  };

  // ---------- estimators ----------
  const E = (GL.est = {});
  E.preMatrix = (D) => Array.from({ length: D.T0 }, (_, t) => D.donors.map((d) => d.y[t])); // T0 × J
  E.path = (D, w, shift = 0) => Array.from({ length: D.T }, (_, t) => D.donors.reduce((s, d, j) => s + w[j] * d.y[t], 0) + shift);
  E.lift = (D, y, cf) => {
    let num = 0, den = 0;
    for (let t = D.T0; t < D.T; t++) { num += y[t] - cf[t]; den += cf[t]; }
    return { lift: num / den, att: num / (D.T - D.T0) };
  };
  E.rmse = (D, y, cf) => Math.sqrt(LA.mean(Array.from({ length: D.T0 }, (_, t) => (y[t] - cf[t]) ** 2)));

  E.sc = function (D, y) {
    y = y || D.trY;
    const fit = GL.simplexLS(E.preMatrix(D), y.slice(0, D.T0), { iters: 3000 });
    const cf = E.path(D, fit.w);
    return Object.assign(fit, { cf }, E.lift(D, y, cf));
  };

  // Placebo: rerun SC with each donor as the pretend test geo.
  E.placebo = function (D, treatedGap) {
    const ratio = (gap) => Math.sqrt(LA.mean(gap.slice(D.T0).map((g) => g * g))) / Math.sqrt(LA.mean(gap.slice(0, D.T0).map((g) => g * g)));
    const runs = D.donors.map((d, k) => {
      const others = D.donors.filter((_, j) => j !== k);
      const sub = Object.assign({}, D, { donors: others });
      const fit = GL.simplexLS(E.preMatrix(sub), d.y.slice(0, D.T0), { iters: 1500 });
      const gap = d.y.map((v, t) => v - E.path(sub, fit.w)[t]);
      return { name: d.name, gap, ratio: ratio(gap) };
    });
    const r0 = ratio(treatedGap);
    const rank = 1 + runs.filter((x) => x.ratio >= r0).length;
    return { runs, ratio: r0, rank, p: rank / (runs.length + 1) };
  };

  // Ben-Michael, Feller & Rothstein ridge augmentation: W_ridge = (A − BW)ᵀ(BBᵀ + λI)⁻¹B
  E.ridgeAug = function (B, A, W, lam) {
    const M = A.map((a, t) => a - LA.dot(B[t], W));
    const C = LA.gram(B).map((row, i) => row.map((v, j) => v + (i === j ? lam : 0)));
    return LA.tVec(B, LA.solve(C, M));
  };
  E.lamGrid = function (B, n = 20, minRatio = 1e-8) {
    const top = LA.topEig(B);
    return Array.from({ length: n }, (_, k) => top * Math.pow(minRatio, k / (n - 1)));
  };

  // ASC: λ by holding out each of the last pre-weeks in turn.
  E.asc = function (D, sc) {
    const B = E.preMatrix(D), A = D.trY.slice(0, D.T0), grid = E.lamGrid(B);
    const cvErr = grid.map((lam) => {
      let err = 0;
      for (let h = D.T0 - 8; h < D.T0; h++) {
        const Bh = B.filter((_, t) => t !== h), Ah = A.filter((_, t) => t !== h);
        const Wa = E.ridgeAug(Bh, Ah, sc.w, lam).map((v, j) => v + sc.w[j]);
        err += (A[h] - LA.dot(B[h], Wa)) ** 2;
      }
      return err;
    });
    const best = cvErr.indexOf(Math.min(...cvErr));
    const frames = [];
    const lo = Math.log(grid[0] * 30), hi = Math.log(grid[best]);
    for (let k = 0; k <= 36; k++) {
      const lam = Math.exp(lo + ((hi - lo) * k) / 36);
      const w = E.ridgeAug(B, A, sc.w, lam).map((v, j) => v + sc.w[j]);
      frames.push({ lam, w, cf: E.path(D, w) });
    }
    const fin = frames[frames.length - 1];
    return Object.assign({ lam: grid[best], grid, cvErr, frames, w: fin.w, cf: fin.cf }, E.lift(D, D.trY, fin.cf));
  };

  // SDID (Arkhangelsky et al. 2021) on the treated-average series.
  E.sdid = function (D, opt = {}) {
    const T0 = D.T0, T = D.T, J = D.J, Tp = T - T0, Ntr = D.treated.length;
    const y = D.trY, B = E.preMatrix(D);
    const diffs = [];
    D.donors.forEach((d) => { for (let t = 1; t < T0; t++) diffs.push(d.y[t] - d.y[t - 1]); });
    const md = LA.mean(diffs), sd = Math.sqrt(LA.mean(diffs.map((x) => (x - md) ** 2)));
    const zeta = opt.zeta != null ? opt.zeta : Math.pow(Ntr * Tp, 0.25) * sd;
    const unit = opt.uniform ? { w: new Array(J).fill(1 / J), b0: 0, snaps: [] } : GL.simplexLS(B, y.slice(0, T0), { intercept: true, ridge: zeta * zeta * T0, iters: 3000 });
    const Xt = D.donors.map((d) => d.y.slice(0, T0)); // J × T0
    const postMean = D.donors.map((d) => LA.mean(d.y.slice(T0)));
    const time = opt.uniform ? { w: new Array(T0).fill(1 / T0), b0: 0, snaps: [] } : GL.simplexLS(Xt, postMean, { intercept: true, ridge: Math.pow(1e-6 * sd, 2) * J, iters: 3000 });
    const omega = unit.w, lam = time.w;
    const lamPre = (s) => LA.dot(lam, s.slice(0, T0));
    const synth = E.path(D, omega);
    const offset = lamPre(y) - lamPre(synth);
    const cf = synth.map((v) => v + offset);
    const trPost = LA.mean(y.slice(T0)), synPost = LA.mean(synth.slice(T0));
    const tau = trPost - lamPre(y) - (synPost - lamPre(synth));
    return Object.assign({ omega, lam, unit, time, zeta, synth, offset, cf, tau, preT: LA.dot(lam, Array.from({ length: T0 }, (_, t) => t)), dd: { trPre: lamPre(y), trPost, synPre: lamPre(synth), synPost } }, E.lift(D, y, cf));
  };

  // GSDID: per-date ridge correction c_t = Σ_j w_ridge_j (y_jt − λ·x_j); counterfactual + c_t.
  E.gsdid = function (D, s, opt = {}) {
    const T0 = D.T0, B = E.preMatrix(D), a = D.trY.slice(0, T0);
    const base = D.donors.map((d) => LA.dot(s.lam, d.y.slice(0, T0)));
    const G = Array.from({ length: D.T }, (_, t) => D.donors.map((d, j) => d.y[t] - base[j])); // T × J
    const gPost = D.donors.map((_, j) => LA.mean(G.slice(T0).map((r) => r[j])));
    // leave-one-donor-out CV of the ridge regression of g on donor pre-profiles
    const Xd = LA.transpose(B), K = LA.gram(Xd), grid = E.lamGrid(B);
    const cvErr = opt.alpha != null ? [] : grid.map((alpha) => {
      let err = 0;
      for (let j = 0; j < D.J; j++) {
        const idx = K.map((_, i) => i).filter((i) => i !== j);
        const Kj = idx.map((i) => idx.map((k) => K[i][k] + (i === k ? alpha : 0)));
        const coef = LA.solve(Kj, idx.map((i) => gPost[i]));
        err += (gPost[j] - idx.reduce((sum, i, n) => sum + coef[n] * K[j][i], 0)) ** 2;
      }
      return err;
    });
    const alpha = opt.alpha != null ? opt.alpha : grid[cvErr.indexOf(Math.min(...cvErr))];
    const wRidge = E.ridgeAug(B, a, s.omega, alpha);
    const c = G.map((row) => LA.dot(row, wRidge));
    const cBar = LA.mean(c.slice(T0));
    const cf = s.cf.map((v, t) => v + c[t]);
    return Object.assign({ alpha, wRidge, c, cBar, cf, tau: s.tau - cBar }, E.lift(D, D.trY, cf));
  };

  if (typeof document === "undefined") return;

  // ---------- page scaffolding ----------
  const PAGES = [
    { key: "sc", short: "SC", name: "Synthetic control" },
    { key: "asc", short: "ASC", name: "Augmented synthetic control" },
    { key: "sdid", short: "SDID", name: "Synthetic DiD" },
    { key: "gsdid", short: "GSDID", name: "Generalized synthetic DiD" },
  ];
  GL.PAGES = PAGES;
  const reduced = G.matchMedia && G.matchMedia("(prefers-reduced-motion: reduce)").matches;

  GL.fmtPct = (v) => (v >= 0 ? "+" : "−") + Math.abs(v * 100).toFixed(1) + "%";
  GL.fmt = (v, d = 2) => (v < 0 ? "−" : "") + Math.abs(v).toFixed(d);

  GL.initTheme = function () {
    try {
      if (localStorage.getItem("geolift-theme") !== "light") document.documentElement.classList.add("dark");
    } catch (e) {
      document.documentElement.classList.add("dark");
    }
  };
  const themeBtn = `<button class="theme-btn" aria-label="Toggle dark mode"><svg viewBox="0 0 24 24" width="18" height="18" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M21 12.8A9 9 0 1 1 11.2 3a7 7 0 0 0 9.8 9.8z"/></svg></button>`;
  GL.header = function (active) {
    const tabs = PAGES.map((p) => `<a href="${p.key}.html" class="${p.key === active ? "active" : ""}" title="${p.name}">${p.short}</a>`).join("");
    return `<header class="top"><a class="brand" href="index.html"><img src="assets/logo.svg" alt="" width="26" height="26"><span>GeoLift</span><span class="brand-sub">How the estimators work</span></a><nav class="tabs" aria-label="Estimators">${tabs}</nav>${themeBtn}</header>`;
  };
  GL.bindTheme = function () {
    document.querySelector(".theme-btn").addEventListener("click", () => {
      const dark = document.documentElement.classList.toggle("dark");
      try { localStorage.setItem("geolift-theme", dark ? "dark" : "light"); } catch (e) {}
    });
  };

  // spec: { key, lede, steps: [{ title, body, show(ctx, instant) }], init(ctx), metrics: [{id, label}] }
  GL.page = function (spec) {
    const idx = PAGES.findIndex((p) => p.key === spec.key), meta = PAGES[idx], next = PAGES[(idx + 1) % PAGES.length];
    const root = document.getElementById("method-root");
    root.innerHTML = `<div class="wrap">
  <section class="stage">
    <aside class="story">
      <ol class="mv-steps"></ol>
      <div class="step-body" aria-live="polite"></div>
      <div class="controls">
        <button class="mv-btn prev" aria-label="Previous step">←</button>
        <button class="mv-btn replay">Replay</button>
        <button class="mv-btn primary next">Next →</button>
      </div>
      <p class="hint">Arrow keys also step through.</p>
    </aside>
    <div class="figs">
      <div class="metrics">${(spec.metrics || []).map((m) => `<div class="metric" id="m-${m.id}"><span class="m-label">${m.label}</span><span class="m-value">–</span></div>`).join("")}</div>
      <div id="main" class="fig"></div>
      <div id="side" class="fig side"></div>
      <p class="caption">Simulated weekly sales for illustration. Every number is computed live in your browser with GeoLift's formulas, simplified where the notes below say so.</p>
    </div>
  </section>
</div>`;

    const timers = [];
    const ctx = {
      spec,
      stop() { while (timers.length) timers.pop().stop(); },
      animate(duration, fn) {
        return new Promise((resolve) => {
          if (reduced || duration <= 0) { fn(1); return resolve(); }
          const tm = d3.timer((el) => {
            const k = Math.min(1, el / duration);
            fn(d3.easeCubicInOut(k));
            if (k >= 1) { tm.stop(); resolve(); }
          });
          timers.push(tm);
        });
      },
      wait(ms) {
        return new Promise((resolve) => {
          if (reduced) return resolve();
          const tm = d3.timeout(resolve, ms);
          timers.push(tm);
        });
      },
      dur: (ms) => (reduced ? 0 : ms),
      metric(id, value, cls) {
        const el = root.querySelector(`#m-${id} .m-value`);
        if (!el) return;
        el.textContent = value;
        el.className = "m-value" + (cls ? " " + cls : "");
      },
    };
    spec.init(ctx);

    const list = root.querySelector(".mv-steps"), body = root.querySelector(".step-body");
    list.innerHTML = spec.steps.map((s, i) => `<li><button data-i="${i}"><span class="num">${i + 1}</span>${s.title}</button></li>`).join("");
    let cur = -1;
    const go = (i, instant) => {
      i = Math.max(0, Math.min(spec.steps.length - 1, i));
      ctx.stop();
      cur = i;
      list.querySelectorAll("li").forEach((li, k) => li.classList.toggle("active", k === i) || li.classList.toggle("done", k < i));
      list.querySelectorAll("li").forEach((li, k) => li.classList.toggle("done", k < i));
      body.innerHTML = `<h2>${spec.steps[i].title}</h2>${spec.steps[i].body}`;
      if (G.XTex) G.XTex.render(body);
      root.querySelector(".prev").disabled = i === 0;
      root.querySelector(".next").textContent = i === spec.steps.length - 1 ? "Start over" : "Next →";
      spec.steps[i].show(ctx, !!instant);
    };
    list.addEventListener("click", (e) => { const b = e.target.closest("button"); if (b) go(+b.dataset.i); });
    root.querySelector(".prev").onclick = () => go(cur - 1);
    root.querySelector(".next").onclick = () => go(cur === spec.steps.length - 1 ? 0 : cur + 1);
    root.querySelector(".replay").onclick = () => {
      const c = cur;
      if (c === 0) return go(0);
      ctx.stop();
      spec.steps[c - 1].show(ctx, true);
      setTimeout(() => go(c), 60);
    };
    document.addEventListener("keydown", (e) => {
      if (e.target.closest && e.target.closest("input, textarea, select, [contenteditable]")) return;
      if (e.key === "ArrowRight") go(cur + 1);
      if (e.key === "ArrowLeft") go(cur - 1);
    });
    const start = Math.max(0, Math.min(spec.steps.length - 1, (parseInt(location.hash.slice(1), 10) || 1) - 1));
    go(start, start > 0);
    return ctx;
  };

  // ---------- charts ----------
  GL.timeChart = function (sel, o) {
    const W = o.width || 760, H = o.height || 360, m = Object.assign({ t: 26, r: 118, b: 34, l: 46 }, o.margin || {});
    const svg = d3.select(sel).append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart").attr("role", "img").attr("aria-label", o.label || "");
    const x = d3.scaleLinear().domain([0, o.T - 1]).range([m.l, W - m.r]);
    const y = d3.scaleLinear().domain(o.y).range([H - m.b, m.t]);
    const defs = svg.append("defs");
    const gid = "gap-" + Math.random().toString(36).slice(2, 8);
    const lg = defs.append("linearGradient").attr("id", gid).attr("x1", 0).attr("x2", 1).attr("y1", 0).attr("y2", 0);
    lg.append("stop").attr("offset", "0%").attr("class", "gs1");
    lg.append("stop").attr("offset", "100%").attr("class", "gs2");
    const xT0 = x(o.T0 - 0.5);
    svg.append("rect").attr("class", "post-bg").attr("x", xT0).attr("y", m.t).attr("width", x(o.T - 1) + 6 - xT0).attr("height", H - m.b - m.t);
    const yAxis = svg.append("g").attr("class", "axis y").attr("transform", `translate(${m.l},0)`);
    const drawY = () => yAxis.call(d3.axisLeft(y).ticks(o.yTicks || 5).tickSize(-(W - m.l - m.r + 6)).tickPadding(6)).call((g) => g.select(".domain").remove());
    drawY();
    svg.append("g").attr("class", "axis x").attr("transform", `translate(0,${H - m.b})`)
      .call(d3.axisBottom(x).tickValues(d3.range(0, o.T, 8).concat(o.T0)).tickFormat((d) => (d === o.T0 ? "" : "Wk " + (d + 1))).tickSize(4))
      .call((g) => g.select(".domain").remove());
    svg.append("line").attr("class", "t0").attr("x1", xT0).attr("x2", xT0).attr("y1", m.t - 8).attr("y2", H - m.b);
    if (o.regionLabels !== false) svg.append("text").attr("class", "region-label").attr("x", xT0 - 8).attr("y", m.t - 12).attr("text-anchor", "end").text("Before ads");
    if (o.regionLabels !== false) svg.append("text").attr("class", "region-label strong").attr("x", xT0 + 8).attr("y", m.t - 12).text("Ads running");
    const L = {};
    ["under", "donors", "fill", "lines", "marks", "labels", "annot"].forEach((k) => (L[k] = svg.append("g").attr("class", "layer-" + k)));
    const line = d3.line().x((d, i) => x(i)).y((d) => y(d)).defined((d) => d != null && isFinite(d));
    return { svg, x, y, W, H, m, L, line, gid, xT0, T: o.T, T0: o.T0, setY(dom) { y.domain(dom); drawY(); } };
  };

  // path of `vals` shown up to (fractional) index `upTo`
  GL.partial = function (vals, upTo, from = 0) {
    return vals.map((v, i) => (i < from || i > Math.ceil(upTo) ? null : i > upTo ? vals[i - 1] + (v - vals[i - 1]) * (upTo - (i - 1)) : v));
  };

  // direct label at the end of a series, nudged apart from others in the same layer
  GL.endLabels = function (chart, items, dur = 0) {
    const ys = items.map((d) => ({ ...d, py: chart.y(d.value) }));
    ys.sort((a, b) => a.py - b.py);
    for (let i = 1; i < ys.length; i++) if (ys[i].py - ys[i - 1].py < 14) ys[i].py = ys[i - 1].py + 14;
    const sel = chart.L.labels.selectAll("text.end").data(ys, (d) => d.key);
    sel.exit().transition().duration(dur).style("opacity", 0).remove();
    sel.enter().append("text").attr("class", (d) => "end " + d.cls).attr("x", (d) => d.x || chart.x(chart.T - 1) + 8).attr("y", (d) => d.py + 4).style("opacity", 0).text((d) => d.text)
      .merge(sel).attr("class", (d) => "end " + d.cls).text((d) => d.text).transition().duration(dur).attr("x", (d) => d.x || chart.x(chart.T - 1) + 8).attr("y", (d) => d.py + 4).style("opacity", 1);
  };

  // vertical bar chart over named donors, with a zero line; negative bars get their own class
  GL.weightBars = function (sel, o) {
    const W = o.width || 760, H = o.height || 170, m = { t: o.top || 22, r: 16, b: 40, l: 46 };
    const svg = d3.select(sel).append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart bars");
    const x = d3.scaleBand().domain(o.labels).range([m.l, W - m.r]).padding(0.22);
    const y = d3.scaleLinear().domain(o.domain || [0, 1]).range([H - m.b, m.t]);
    const yAxis = svg.append("g").attr("class", "axis y").attr("transform", `translate(${m.l},0)`);
    const xAxis = svg.append("g").attr("class", "axis x donors-axis").attr("transform", `translate(0,${H - m.b})`);
    xAxis.call(d3.axisBottom(x).tickSize(0).tickPadding(8)).call((g) => g.select(".domain").remove());
    xAxis.selectAll("text").attr("transform", "rotate(-28)").attr("text-anchor", "end").attr("dx", "-0.2em").attr("dy", "0.5em");
    const zero = svg.append("line").attr("class", "zero");
    const title = svg.append("text").attr("class", "panel-title").attr("x", m.l).attr("y", 12);
    const gb = svg.append("g"), gl = svg.append("g");
    const api = {
      svg,
      title(t) { title.text(t); return api; },
      domain(d) {
        y.domain(d);
        yAxis.call(d3.axisLeft(y).ticks(4).tickFormat(o.fmt || d3.format(".0%")).tickSize(-(W - m.l - m.r))).call((g) => g.select(".domain").remove());
        zero.attr("x1", m.l).attr("x2", W - m.r).attr("y1", y(0)).attr("y2", y(0));
        return api;
      },
      update(vals, dur = 0, opt = {}) {
        const data = o.labels.map((l, i) => ({ l, v: vals[i] }));
        gb.selectAll("rect").data(data, (d) => d.l).join("rect")
          .attr("x", (d) => x(d.l)).attr("width", x.bandwidth()).attr("rx", 2)
          .transition().duration(dur).ease(d3.easeLinear)
          .attr("class", (d) => "bar" + (d.v < 0 ? " neg" : "") + (opt.dim && Math.abs(d.v) < 0.01 ? " faint" : ""))
          .attr("y", (d) => y(Math.max(0, d.v))).attr("height", (d) => Math.abs(y(d.v) - y(0)));
        const lab = opt.labels ? data.filter((d) => Math.abs(d.v) >= (opt.labelMin || 0.08)) : [];
        gl.selectAll("text").data(lab, (d) => d.l).join("text").attr("class", "bar-label").attr("text-anchor", "middle")
          .attr("x", (d) => x(d.l) + x.bandwidth() / 2).attr("y", (d) => (d.v >= 0 ? y(d.v) - 4 : y(d.v) + 11)).text((d) => (o.fmt || d3.format(".0%"))(d.v));
        return api;
      },
    };
    api.domain(o.domain || [0, 1]);
    return api;
  };
})(typeof window !== "undefined" ? window : globalThis);
