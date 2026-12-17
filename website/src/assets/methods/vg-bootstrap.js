/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Cluster bootstrap for GSDID with several test geos (Arkhangelsky et al. 2021, Algorithm 2),
// with the penalties frozen at the main fit's values, as in GeoLift's default.
(function () {
  const E = GL.est, V = GL.vg, S = GL.scenarios.shared(), T = S.T, T0 = S.T0;
  // modeled on the scmtools engine: SDID's unit penalty by 70/30 cross-validation, GSDID's ridge penalty by leave-one-donor-out
  // CV with the 1-SE rule (without the engine's donor intercept); both are then frozen for every bootstrap draw
  const zcv = V.sdidZeta(S), s = E.sdid(S, { zeta: zcv.zeta }), a = E.gsdid(S, s, { alpha: V.gsdidAlpha(S, s) });
  const tau = a.tau, postCf = V.mean(a.cf.slice(T0));
  const B = 100, units = S.treated.map((u) => ({ tr: true, name: u.name, y: u.y })).concat(S.donors.map((d) => ({ tr: false, name: d.name, y: d.y })));
  const N = units.length, Ntr = S.treated.length, df = N - 1, tq = V.t975(df);
  const pts = (x) => (x * 100).toFixed(2) + " pts";
  const liftCI = (lo, hi) => `${GL.fmtPct(lo)} to ${GL.fmtPct(hi)}`;

  const rng = GL.rng(0);
  let discarded = 0;
  const q = V.queue(B, () => {
    for (;;) {
      const pick = units.map(() => Math.floor(rng() * N));
      const tr = pick.filter((i) => units[i].tr), dn = pick.filter((i) => !units[i].tr);
      if (!tr.length || !dn.length) { discarded++; continue; }
      const P = V.panel(dn.map((i) => units[i]), tr.map((i) => units[i].y), T0, T);
      const f = E.gsdid(P, E.sdid(P, { zeta: s.zeta }), { alpha: a.alpha });
      const counts = units.map((_, i) => pick.filter((j) => j === i).length);
      return { counts, nTr: tr.length, nDn: dn.length, trY: P.trY, cf: f.cf, tau: f.tau, discardedSoFar: discarded };
    }
  }, V.alive());

  const vals = { tau: GL.fmt(tau), zeta: GL.fmt(s.zeta), alpha: a.alpha.toPrecision(2), df: String(df), N: String(N) };
  q.upto(0).then((r) => Object.assign(vals, { b1tr: String(r[0].nTr), b1dn: String(r[0].nDn), b1tau: GL.fmt(r[0].tau) }) && fill());
  q.all().then((r) => {
    const taus = r.map((x) => x.tau), m = V.mean(taus), se = Math.sqrt(V.mean(taus.map((x) => (x - m) ** 2)));
    const lo = (tau - tq * se) / postCf, hi = (tau + tq * se) / postCf;
    Object.assign(vals, {
      se: GL.fmt(se), lo: GL.fmt(tau - tq * se), hi: GL.fmt(tau + tq * se), liftci: liftCI(lo, hi), disc: String(r[B - 1].discardedSoFar),
      covers: lo <= S.trueLift && S.trueLift <= hi ? "inside" : "outside",
      excl: lo > 0 || hi < 0 ? "excludes zero, so the result is significant at 95%" : "includes zero, so the data can't rule out no effect",
    });
    fill();
  });
  function fill() {
    document.querySelectorAll("#method-root [data-v]").forEach((el) => { if (vals[el.dataset.v] != null) el.textContent = vals[el.dataset.v]; });
  }
  const v = (k) => `<b data-v="${k}">…</b>`;
  const seOf = (r) => { const t = r.map((x) => x.tau), m = V.mean(t); return Math.sqrt(V.mean(t.map((x) => (x - m) ** 2))); };

  const all = S.donors.flatMap((d) => d.y).concat(S.treated.flatMap((u) => u.y));
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 4)];
  let M, TL, H;

  function main(draw, dur) {
    const y = draw ? draw.trY : S.trY, cf = draw ? draw.cf : a.cf;
    M.L.donors.selectAll("path.treated-unit").tr(dur)
      .style("opacity", (d, i) => (draw ? (draw.counts[i] ? 1 : 0.12) : 1)).style("stroke-width", (d, i) => (draw ? 1.2 + 1.2 * Math.max(0, draw.counts[i] - 1) : 1.2));
    M.L.donors.selectAll("path.donor").tr(dur).style("opacity", (d, j) => (draw ? (draw.counts[Ntr + j] ? 0.55 : 0.08) : 0.45));
    M.L.lines.select("path.treated").attr("d", M.line(y));
    M.L.lines.select("path.synth").attr("d", M.line(cf));
    const area = d3.area().x((t) => M.x(t)).y0((t) => M.y(cf[t])).y1((t) => M.y(y[t]));
    M.L.fill.select(".gap-area").attr("d", area(d3.range(T0, T)));
    GL.endLabels(M, [
      { key: "t", cls: "treated", text: draw ? "Resampled test average" : "Test geos (average)", value: y[T - 1] },
      { key: "c", cls: "synth", text: "GSDID counterfactual", value: cf[T - 1] },
    ], dur);
  }
  function tiles(counts, dur) {
    const g = TL.selectAll("g.vg-geo").data(units);
    g.select("rect").tr(dur).style("opacity", (u, i) => (counts ? (counts[i] ? 1 : 0.22) : 1));
    g.select("text.cnt").text((u, i) => (counts ? (counts[i] ? "×" + counts[i] : "×0") : ""));
  }

  GL.page({
    key: "bootstrap",
    metrics: [
      { id: "est", label: "Estimated lift" },
      { id: "draws", label: "Bootstrap draws" },
      { id: "se", label: "Standard error" },
      { id: "ci", label: "95% interval" },
    ],
    init(ctx) {
      V.caption("Simulated weekly sales: the shared dataset, four test geos and 14 donors. Every number is computed live in your browser with simplified versions of GeoLift's formulas: GSDID's ridge correction here leaves out GeoLift's donor intercept, so its numbers differ somewhat from a GeoLift fit.");
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for the test geos and the GSDID counterfactual" });
      M.L.donors.selectAll("path.donor").data(S.donors).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0.45);
      M.L.donors.selectAll("path.treated-unit").data(S.treated).join("path").attr("class", "treated-unit").attr("d", (d) => M.line(d.y));
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`);
      M.L.lines.append("path").attr("class", "treated");
      M.L.lines.append("path").attr("class", "synth");
      d3.select("#side").html('<div id="tilefig"></div><div id="histfig"></div>');
      const W = 760, tw = (W - 40) / N;
      const svg = d3.select("#tilefig").append("svg").attr("viewBox", `0 0 ${W} 74`).attr("class", "chart");
      svg.append("text").attr("class", "panel-title").attr("x", 20).attr("y", 14).text("Geos in this draw: 4 test geos, then 14 donors");
      TL = svg.append("g");
      const g = TL.selectAll("g.vg-geo").data(units).join("g").attr("class", "vg-geo").attr("transform", (u, i) => `translate(${20 + i * tw},24)`);
      g.append("rect").attr("class", (u) => "vg-tile " + (u.tr ? "tr" : "dn")).attr("width", tw - 4).attr("height", 26).attr("rx", 4);
      g.append("text").attr("class", (u) => "tile-name " + (u.tr ? "tr" : "dn")).attr("x", (tw - 4) / 2).attr("y", 17).attr("text-anchor", "middle").text((u) => u.name.slice(0, 3));
      g.append("text").attr("class", "cnt").attr("x", (tw - 4) / 2).attr("y", 44).attr("text-anchor", "middle");
      H = V.hist("#histfig", { domain: [tau - 8, tau + 8], bins: 32, height: 180 }).title("Re-fitted effects τ̂_b (extra sales per test geo a week)");
      H.update([], 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau) });
      q.onProgress = (n) => ctx.metric("draws", n < B ? `${n} of ${B}…` : String(B));
    },
    steps: [
      {
        title: "Four test geos",
        body: `<p><span class="key treated"></span>Four test geos ran ads from week ${T0 + 1}. GSDID estimates an effect of ${v("tau")} extra sales per test geo a week, a lift of ${GL.fmtPct(a.lift)}.</p><p>With several test geos, the main source of uncertainty is variation in the effect across test geos. The cluster bootstrap measures it directly.</p>`,
        show(ctx) {
          V.guard(); fill();
          main(null, ctx.dur(500)); tiles(null, 0); H.update([], 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau) });
          ctx.metric("est", GL.fmtPct(a.lift)); ctx.metric("se", "–"); ctx.metric("ci", "–");
        },
      },
      {
        title: "Draw geos with replacement",
        body: `<p>Draw ${N} geos at random <b>with replacement</b> from all ${N}: test geos and donors alike. Some appear twice, some not at all.</p><p>This draw has ${v("b1tr")} test geos and ${v("b1dn")} donors. Refitting GSDID on it gives \\(\\hat\\tau_1\\) = ${v("b1tau")}.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await q.upto(0); if (!ok()) return;
          fill(); main(q.res[0], ctx.dur(500)); tiles(q.res[0].counts, ctx.dur(400));
          H.update([q.res[0].tau], ctx.dur(300), { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), yMax: 4 });
        },
      },
      {
        title: "Refit with the penalties frozen",
        body: `<p>Each draw is a full refit: new unit and time weights, a new ridge correction. To save time, the penalties are not re-tuned. Every draw reuses the main fit's unit-weight penalty (\\(\\zeta\\) = ${v("zeta")}, chosen by cross-validation) and ridge penalty (\\(\\alpha\\) = ${v("alpha")}).</p><p>A draw with no test geo or no donor can't be fitted, so it is discarded and redrawn.</p>`,
        async show(ctx, instant) {
          const ok = V.guard(); fill();
          for (let b = instant ? 4 : 1; b < 5; b++) {
            await q.upto(b); if (!ok()) return;
            main(q.res[b], ctx.dur(300)); tiles(q.res[b].counts, ctx.dur(250));
            H.update(q.res.slice(0, b + 1).map((r) => r.tau), ctx.dur(250), { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), yMax: 4 });
            if (!instant) await ctx.wait(900);
          }
        },
      },
      {
        title: `Repeat ${B} times`,
        body: `<p>GeoLift's default is ${B} draws, with seed 0 so the result is reproducible. Each refit adds one effect to the histogram.</p><p>The spread of these effects is the uncertainty in \\(\\hat\\tau\\). ${v("disc")} draws were discarded along the way.</p>`,
        async show(ctx, instant) {
          const ok = V.guard(); fill();
          for (let b = instant ? B - 1 : 0; b < B; b++) {
            await q.upto(b); if (!ok()) return;
            if (b % 2 === 0 || b === B - 1) { main(q.res[b], 0); tiles(q.res[b].counts, 0); }
            H.update(q.res.slice(0, b + 1).map((r) => r.tau), 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau) });
            if (!instant) await ctx.wait(45);
          }
          fill();
        },
      },
      {
        title: "Standard error and interval",
        body: `<p>The standard error is the spread of the re-fitted effects. The t cutoff counts geos, not draws: ${Ntr} test geos plus ${N - Ntr} donors, minus one.</p><div class="formula">\\[\\mathrm{SE} = \\sqrt{\\frac{1}{B}\\sum_{b} \\left(\\hat\\tau_b - \\bar\\tau\\right)^2}\\]\\[\\mathrm{CI} = \\hat\\tau \\pm t_{${df}}\\,\\mathrm{SE} = ${GL.fmt(tau)} \\pm ${tq.toFixed(3)}\\,\\mathrm{SE}\\]<span class="c">\\(\\mathrm{SE}\\) = ${v("se")}</span></div><p>That gives ${v("lo")} to ${v("hi")} extra sales per test geo a week.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await q.all(); if (!ok()) return;
          const se = seOf(q.res);
          main(null, ctx.dur(500)); tiles(null, ctx.dur(300));
          H.update(q.res.map((r) => r.tau), 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), band: [tau - tq * se, tau + tq * se] });
          ctx.metric("se", pts(se / postCf)); ctx.metric("ci", liftCI((tau - tq * se) / postCf, (tau + tq * se) / postCf));
        },
      },
      {
        title: "Read the result",
        body: `<p>As a lift, the 95% interval is ${v("liftci")}. It ${v("excl")}. The simulated true lift, ${GL.fmtPct(S.trueLift)}, is ${v("covers")} the interval.</p><p>Because test geos are also resampled, one atypical test geo widens the interval. In our simulation benchmarks, the cluster bootstrap was the method that stayed calibrated as the number of test geos grew.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await q.all(); if (!ok()) return;
          const se = seOf(q.res);
          main(null, ctx.dur(300)); tiles(null, 0);
          H.update(q.res.map((r) => r.tau), 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), band: [tau - tq * se, tau + tq * se] });
          ctx.metric("est", GL.fmtPct(a.lift)); ctx.metric("se", pts(se / postCf)); ctx.metric("ci", liftCI((tau - tq * se) / postCf, (tau + tq * se) / postCf), "good");
        },
      },
    ],
  });
})();
