/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Studentized placebo for one test geo, with ASC (the default for a single test geo).
(function () {
  const E = GL.est, V = GL.vg, S = GL.scenarios.shared(), T = S.T, T0 = S.T0, J = S.J;
  const geo = S.treated[0];
  const D = V.panel(S.donors, [geo.y], T0, T);
  // as the scmtools engine: the ridge penalty is chosen once on the main fit (leave-one-period-out CV, 1-SE rule)
  // and reused for every placebo refit
  const lam = V.ascLambda(D), fit = V.asc(D, lam);
  const tau = fit.att, rTr = E.rmse(D, D.trY, fit.cf);
  const postCf = V.mean(fit.cf.slice(T0));
  const gap = D.trY.map((v, t) => v - fit.cf[t]);
  let tn = 0, td = 0;
  for (let t = T0; t < T; t++) { tn += geo.y[t] - geo.y0[t]; td += geo.y0[t]; }
  const trueLift = tn / td;
  const df = J - 1, tq = V.t975(df);
  const pts = (v) => (v * 100).toFixed(2) + " pts";
  const liftCI = (lo, hi) => `${GL.fmtPct(lo)} to ${GL.fmtPct(hi)}`;

  const q = V.queue(J, (k) => {
    const others = S.donors.filter((_, j) => j !== k);
    const P = V.panel(others, [S.donors[k].y], T0, T);
    const f = V.asc(P, lam);
    const rm = E.rmse(P, P.trY, f.cf);
    return { name: S.donors[k].name, y: S.donors[k].y, cf: f.cf, gap: P.trY.map((v, t) => v - f.cf[t]), tau: f.att, rmspe: rm, ratio: f.att / rm };
  }, V.alive());

  // numbers that depend on the placebo runs fill in once they exist
  const vals = { tau: GL.fmt(tau), rtr: GL.fmt(rTr), df: String(df), tq: tq.toFixed(3), J: String(J) };
  let res = null;
  q.all().then((r) => {
    // as in the scmtools engine: each donor's RMSPE is floored at a quarter of the median donor RMSPE before studentizing
    const floor = 0.25 * d3.median(r, (x) => x.rmspe);
    r.forEach((x) => { x.floored = x.rmspe < floor; x.ratio = x.tau / Math.max(x.rmspe, floor); });
    vals.floor = GL.fmt(floor); const nf = r.filter((x) => x.floored).length; vals.nfloored = nf === 0 ? "no donor hits it" : nf === 1 ? "1 donor hits it" : nf + " donors hit it";
    res = r;
    const sdr = V.sd(r.map((x) => x.ratio)), se = rTr * sdr;
    Object.assign(vals, {
      sdr: GL.fmt(sdr, 3), se: GL.fmt(se), lo: GL.fmt(tau - tq * se), hi: GL.fmt(tau + tq * se),
      liftci: liftCI((tau - tq * se) / postCf, (tau + tq * se) / postCf), septs: pts(se / postCf),
      rawsd: GL.fmt(V.sd(r.map((x) => x.tau))),
      covers: (tau - tq * se) / postCf <= trueLift && trueLift <= (tau + tq * se) / postCf ? "inside" : "outside",
      excl: tau - tq * se > 0 || tau + tq * se < 0 ? "excludes zero, so the result is significant at 95%" : "includes zero, so the data can't rule out no effect",
    });
    vals.k0 = r[0].name; vals.k0tau = GL.fmt(r[0].tau); vals.k0r = GL.fmt(r[0].rmspe);
    fill();
  });
  function fill() {
    document.querySelectorAll("#method-root [data-v]").forEach((el) => { if (vals[el.dataset.v] != null) el.textContent = vals[el.dataset.v]; });
  }
  const v = (k) => `<b data-v="${k}">…</b>`;

  const all = S.donors.flatMap((d) => d.y).concat(D.trY, fit.cf);
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 4)];
  let M, G, ST;

  function main(st, dur) {
    const focus = st.k == null ? { y: D.trY, cf: fit.cf } : res ? res[st.k] : q.res[st.k];
    M.L.donors.selectAll("path.donor").tr(dur).style("opacity", (d, j) => (st.k == null ? 0.5 : j === st.k ? 0 : 0.5));
    M.L.lines.select("path.treated").attr("class", "treated" + (st.k == null ? "" : " placebo-focus")).attr("d", M.line(focus.y));
    M.L.lines.select("path.synth").attr("d", M.line(focus.cf)).tr(dur).style("opacity", st.cf ? 1 : 0);
    const area = d3.area().x((t) => M.x(t)).y0((t) => M.y(focus.cf[t])).y1((t) => M.y(focus.y[t]));
    M.L.fill.select(".gap-area").attr("d", area(d3.range(T0, T))).tr(dur).style("opacity", st.cf ? 1 : 0);
    GL.endLabels(M, [
      { key: "f", cls: "treated", text: st.k == null ? geo.name + " (test geo)" : focus.name + " (placebo)", value: focus.y[T - 1] },
      ...(st.cf ? [{ key: "c", cls: "synth", text: "ASC counterfactual", value: focus.cf[T - 1] }] : []),
    ], dur);
  }
  function gaps(upTo, dur, showTest) {
    const runs = (res || q.res).slice(0, upTo);
    G.L.donors.selectAll("path.placebo").data(runs, (r) => r.name).join("path").attr("class", "placebo").attr("d", (r) => G.line(r.gap)).style("opacity", 0.7);
    G.L.lines.select("path.gap-line").tr(dur).style("opacity", showTest ? 1 : 0);
  }

  GL.page({
    key: "placebo",
    metrics: [
      { id: "est", label: "Estimated lift" },
      { id: "se", label: "Standard error" },
      { id: "ci", label: "95% interval" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      V.caption("Simulated weekly sales: one test geo from the shared dataset and its 14 donors. Every number is computed live in your browser with the same formulas GeoLift uses.");
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for the test geo or a placebo donor, with its ASC counterfactual" });
      M.L.donors.selectAll("path.donor").data(S.donors).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0.5);
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`).style("opacity", 0);
      M.L.lines.append("path").attr("class", "treated");
      M.L.lines.append("path").attr("class", "synth").style("opacity", 0);
      d3.select("#side").html('<div id="gapfig"></div><div id="stripfig"></div>');
      G = GL.timeChart("#gapfig", { T, T0, y: [-8, 14], height: 200, yTicks: 4, regionLabels: false, margin: { t: 22, b: 30 }, label: "Gap between each geo and its counterfactual" });
      G.svg.append("text").attr("class", "panel-title").attr("x", G.m.l).attr("y", 12).text("Gap = actual − counterfactual, for the test geo and each placebo");
      G.L.under.append("line").attr("class", "zero").attr("x1", G.m.l).attr("x2", G.x(T - 1)).attr("y1", G.y(0)).attr("y2", G.y(0));
      G.L.lines.append("path").attr("class", "gap-line").attr("d", G.line(gap)).style("opacity", 0);
      ST = V.strip("#stripfig", { height: 140 });
      ctx.metric("true", GL.fmtPct(trueLift));
    },
    steps: [
      {
        title: "One test geo",
        body: `<p><span class="key treated"></span>${geo.name} ran ads from week ${T0 + 1}. ASC builds its counterfactual from the ${J} donors, with the ridge penalty chosen by cross-validation. The average post-period gap is the effect: ${v("tau")} extra sales a week, a lift of ${GL.fmtPct(fit.lift)}.</p><p>To assess it against noise, GeoLift applies the same estimator to geos that ran no ads.</p>`,
        show(ctx) {
          V.guard();
          fill(); main({ cf: true }, ctx.dur(600)); gaps(0, 0, false);
          d3.select("#side").style("opacity", 0.35); ST.update([], 0).title("");
          ctx.metric("est", GL.fmtPct(fit.lift)); ctx.metric("se", "–"); ctx.metric("ci", "–");
        },
      },
      {
        title: "Fit one placebo",
        body: `<p>Exclude the test geo. Treat ${v("k0")} as a placebo test geo and fit its ASC counterfactual from the other ${J - 1} donors, with the penalty from the main fit.</p><p>No ads ran there, so its post-period gap is noise: a placebo effect of ${v("k0tau")} a week. Its pre-period fit error (RMSPE) is ${v("k0r")}.</p>`,
        async show(ctx) {
          const ok = V.guard();
          fill(); await q.upto(0); if (!ok()) return;
          main({ k: 0, cf: true }, ctx.dur(600)); gaps(1, ctx.dur(400), false);
          d3.select("#side").style("opacity", 1);
          ST.update([q.res[0].tau], ctx.dur(400), { highlight: 0 }).title("Placebo effects (extra sales a week)");
        },
      },
      {
        title: "Fit all placebos",
        body: `<p>Repeat for all ${J} donors, one placebo effect each. Together they show how large an effect noise alone produces with this estimator and donor pool.</p><p>Their standard deviation is ${v("rawsd")} a week.</p>`,
        async show(ctx, instant) {
          const ok = V.guard();
          fill(); d3.select("#side").style("opacity", 1);
          for (let k = instant ? J - 1 : 0; k < J; k++) {
            await q.upto(k); if (!ok()) return;
            main({ k, cf: true }, 0); gaps(k + 1, 0, false);
            ST.update(q.res.slice(0, k + 1).map((r) => r.tau), ctx.dur(250), { highlight: k }).title("Placebo effects (extra sales a week)");
            if (!instant) await ctx.wait(380);
          }
          fill();
        },
      },
      {
        title: "Studentize placebo effects",
        body: `<p>Donors with a poor pre-period fit get large placebo effects from fit error alone. Following Ferman &amp; Pinto (2021), GeoLift divides each placebo effect by that run's pre-period fit error:</p><div class="formula">\\[\\text{ratio}_b = \\frac{\\hat\\tau_b}{\\mathrm{RMSPE}_b}\\]</div><p>To bound the ratio for a donor with a near-perfect fit, each \\(\\mathrm{RMSPE}_b\\) is floored at a quarter of the median donor RMSPE (${v("floor")} here; ${v("nfloored")}). The ratios have standard deviation ${v("sdr")}.</p>`,
        async show(ctx) {
          const ok = V.guard();
          fill(); await q.all(); if (!ok()) return;
          main({ cf: true }, ctx.dur(500)); gaps(J, ctx.dur(400), true);
          ST.update(res.map((r) => r.ratio), ctx.dur(900)).title("Studentized placebo effects: τ̂_b ⁄ RMSPE_b");
        },
      },
      {
        title: "Standard error and interval",
        body: `<p>Scale back to sales with the test geo's own pre-period fit error (${v("rtr")}), then build a t interval with one degree of freedom fewer than the number of donors:</p><div class="formula">\\[\\mathrm{SE} = \\mathrm{RMSPE}_{\\mathrm{tr}} \\cdot \\operatorname{sd}(\\text{ratio}_b)\\]\\[\\mathrm{CI} = \\hat\\tau \\pm t_{${df}}\\,\\mathrm{SE} = ${GL.fmt(tau)} \\pm ${tq.toFixed(3)}\\,\\mathrm{SE}\\]<span class="c">\\(\\mathrm{SE}\\) = ${v("se")}</span></div><p>That gives ${v("lo")} to ${v("hi")} extra sales a week.</p>`,
        async show(ctx) {
          const ok = V.guard();
          fill(); await q.all(); if (!ok()) return;
          main({ cf: true }, ctx.dur(400)); gaps(J, 0, true);
          const se = rTr * V.sd(res.map((r) => r.ratio));
          ST.update(res.map((r) => r.ratio * rTr), ctx.dur(900), { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), band: [tau - tq * se, tau + tq * se] })
            .title("Placebo effects on the test geo's scale, with the 95% interval around τ̂");
          ctx.metric("se", pts(se / postCf)); ctx.metric("ci", liftCI((tau - tq * se) / postCf, (tau + tq * se) / postCf));
        },
      },
      {
        title: "Read the result",
        body: `<p>As a lift, the 95% interval is ${v("liftci")}. It ${v("excl")}.</p><p>The simulated true lift for this geo, ${GL.fmtPct(trueLift)}, is ${v("covers")} the interval.</p><p>With several test geos, GeoLift instead uses the cluster bootstrap for SDID and GSDID, described on the next page.</p>`,
        async show(ctx) {
          const ok = V.guard();
          fill(); await q.all(); if (!ok()) return;
          const se = rTr * V.sd(res.map((r) => r.ratio));
          main({ cf: true }, ctx.dur(400)); gaps(J, 0, true);
          ST.update(res.map((r) => r.ratio * rTr), 0, { marker: tau, markerLabel: "τ̂ = " + GL.fmt(tau), band: [tau - tq * se, tau + tq * se] });
          ctx.metric("est", GL.fmtPct(fit.lift)); ctx.metric("se", pts(se / postCf)); ctx.metric("ci", liftCI((tau - tq * se) / postCf, (tau + tq * se) / postCf), "good");
        },
      },
    ],
  });
})();
