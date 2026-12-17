/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function () {
  const E = GL.est, D = GL.scenarios.sc(), T = D.T, T0 = D.T0;
  const fit = E.sc(D), snaps = fit.snaps;
  const gap = D.trY.map((v, t) => v - fit.cf[t]);
  const rmseOf = (w) => E.rmse(D, D.trY, E.path(D, w));
  const pl = E.placebo(D, gap);
  const names = D.donors.map((d) => d.name);
  const tr = "the test geos";
  const all = D.donors.flatMap((d) => d.y).concat(D.trY);
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 4)];
  const gapMax = Math.ceil(d3.max(pl.runs.flatMap((r) => r.gap).concat(gap).map(Math.abs)) + 1);
  let M, B, G;

  const donorOpacity = (s, j) => (s.donors === "hidden" ? 0 : s.donors === "weighted" ? (s.w[j] > 0.005 ? 0.35 + 0.65 * Math.min(1, s.w[j] * 2.5) : 0.07) : 0.6);
  const donorWidth = (s, j) => (s.donors === "weighted" ? 1 + 3.5 * s.w[j] : 1.2);

  function labels(s, dur) {
    const items = [{ key: "tr", cls: "treated", text: "Test geos (average)", value: D.trY[T - 1] }];
    if (s.synthTo >= T - 1) items.push({ key: "syn", cls: "synth", text: "Synthetic control", value: fit.cf[T - 1] });
    else if (s.synthTo >= 0) items.push({ key: "syn", cls: "synth", text: "Synthetic control", value: E.path(D, s.w)[Math.floor(s.synthTo)], x: M.x(s.synthTo) + 8 });
    if (s.donors !== "hidden") items.push({ key: "don", cls: "muted", text: D.J + " donor geos", value: d3.min(D.donors, (d) => d.y[T - 1]) - 2 });
    GL.endLabels(M, items, dur);
  }

  // one optimizer frame: weights → synthetic path, bars, donor emphasis
  function frame(s) {
    M.L.donors.selectAll("path.donor").interrupt().style("opacity", (d, j) => donorOpacity(s, j)).style("stroke-width", (d, j) => donorWidth(s, j));
    M.L.lines.select("path.synth").interrupt().style("opacity", 1).attr("d", M.line(GL.partial(E.path(D, s.w), s.synthTo)));
    B.update(s.w, 0, { labels: s.barLabels, dim: s.barLabels });
    labels(s, 0);
  }

  function render(s, dur) {
    M.L.donors.selectAll("path.donor").transition().duration(dur).style("opacity", (d, j) => donorOpacity(s, j)).style("stroke-width", (d, j) => donorWidth(s, j));
    const syn = M.L.lines.select("path.synth");
    if (s.synthTo < 0) syn.transition().duration(dur).style("opacity", 0);
    else syn.attr("d", M.line(GL.partial(E.path(D, s.w), s.synthTo))).transition().duration(dur).style("opacity", 1);
    M.L.marks.select(".veil").transition().duration(dur).style("opacity", s.veil ? 0.78 : 0);
    M.L.marks.select(".veil-label").transition().duration(dur).style("opacity", s.veil ? 1 : 0);
    M.L.fill.select(".gap-area").transition().duration(dur).style("opacity", s.gap ? 1 : 0);
    M.L.annot.select(".gap-note").transition().duration(dur).style("opacity", s.gap ? 1 : 0);
    M.L.annot.select(".iter").text(s.iter || "").transition().duration(dur).style("opacity", s.iter ? 1 : 0);
    B.update(s.w, dur, { labels: s.barLabels, dim: s.barLabels });
    d3.select("#bars").style("display", s.side === "bars" ? null : "none");
    d3.select("#gaps").style("display", s.side === "gaps" ? null : "none");
    G.L.donors.selectAll("path.placebo").transition().duration(dur).style("opacity", s.placebo ? 0.75 : 0);
    G.L.annot.selectAll("text").transition().duration(dur).style("opacity", s.placebo ? 1 : 0);
    labels(s, dur);
  }

  const zeros = names.map(() => 0);
  const uniform = names.map(() => 1 / D.J);
  const base = { donors: "all", w: zeros, synthTo: -1, veil: false, gap: false, side: "bars", placebo: false, barLabels: false, iter: "" };
  const final = { ...base, donors: "weighted", w: fit.w, synthTo: T0 - 1, barLabels: true };

  GL.page({
    key: "sc",
    lede: "Build a stand-in for the test geo from a weighted blend of geos that never saw the ads. After launch, the gap between the two is the lift.",
    metrics: [
      { id: "fit", label: "Pre-period fit (RMSE)" },
      { id: "est", label: "Estimated lift" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for the test geo, donor geos and synthetic control" });
      M.L.donors.selectAll("path.donor").data(D.donors, (d) => d.name).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0);
      const area = d3.area().x((d) => M.x(d.t)).y0((d) => M.y(d.cf)).y1((d) => M.y(d.y));
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`).attr("d", area(d3.range(T0, T).map((t) => ({ t, y: D.trY[t], cf: fit.cf[t] })))).style("opacity", 0);
      M.L.lines.append("path").attr("class", "treated").attr("d", M.line(D.trY));
      M.L.lines.append("path").attr("class", "synth").style("opacity", 0);
      M.L.marks.append("rect").attr("class", "veil").attr("x", M.xT0 + 1).attr("y", M.m.t).attr("width", M.x(T - 1) + 6 - M.xT0).attr("height", M.H - M.m.b - M.m.t).style("opacity", 0);
      M.L.marks.append("text").attr("class", "note veil-label").attr("x", (M.xT0 + M.x(T - 1)) / 2).attr("y", M.m.t + 18).attr("text-anchor", "middle").text("Not used to fit the weights").style("opacity", 0);
      M.L.annot.append("text").attr("class", "note iter").attr("x", M.m.l + 10).attr("y", M.m.t + 16).style("opacity", 0);
      M.L.annot.append("text").attr("class", "note big gap-note").attr("x", M.x(T0 + 1)).attr("y", M.y(yDom[1]) + 22).text(`Lift ${GL.fmtPct(fit.lift)}`).style("opacity", 0);

      d3.select("#side").html('<div id="bars"></div><div id="gaps"></div>');
      B = GL.weightBars("#bars", { labels: names, domain: [0, 1], top: 36, height: 186 }).title("Donor weights: each w ≥ 0, and they add up to 1");
      G = GL.timeChart("#gaps", { T, T0, y: [-gapMax, gapMax], height: 210, yTicks: 3, regionLabels: false, margin: { t: 22, b: 30 }, label: "Gap between each geo and its synthetic control" });
      G.svg.append("text").attr("class", "panel-title").attr("x", G.m.l).attr("y", 12).text("Gap = actual − synthetic, for the test geo and each placebo");
      G.L.under.append("line").attr("class", "zero").attr("x1", G.m.l).attr("x2", G.x(T - 1)).attr("y1", G.y(0)).attr("y2", G.y(0));
      G.L.donors.selectAll("path.placebo").data(pl.runs).join("path").attr("class", "placebo").attr("d", (r) => G.line(r.gap)).style("opacity", 0);
      G.L.lines.append("path").attr("class", "gap-line").attr("d", G.line(gap));
      G.L.annot.append("text").attr("class", "note").attr("x", G.x(T0) + 6).attr("y", G.y(gapMax) + 30).text(`${tr} ranks ${pl.rank} of ${pl.runs.length + 1} → p ≈ ${pl.p.toFixed(2)}`).style("opacity", 0);
      GL.endLabels(G, [{ key: "g", cls: "treated", text: tr, value: gap[T - 1] }]);
      ctx.metric("true", GL.fmtPct(D.trueLift));
    },
    steps: [
      {
        title: "The counterfactual",
        body: `<p><span class="key treated"></span>Ads began in <b>${D.treated.length} test geos</b> in week ${T0 + 1}. The bold line is their average, the outcome we measure.</p><p>Sales <i>without</i> the ads are unobserved. That missing line is the <b>counterfactual</b>, and each estimator here constructs it.</p>`,
        show(ctx) {
          render({ ...base, donors: "hidden" }, ctx.dur(500));
          ctx.metric("fit", "–"); ctx.metric("est", "–"); ctx.metric("true", GL.fmtPct(D.trueLift));
        },
      },
      {
        title: "Donor pool",
        body: `<p><span class="key donor"></span>Some geos never saw the campaign. They're the <b>donor pool</b>.</p><p>No single donor tracks the test geos; donors differ in level, seasonality and trend. A weighted average may.</p>`,
        show(ctx) {
          render(base, ctx.dur(700));
          ctx.metric("fit", "–"); ctx.metric("est", "–");
        },
      },
      {
        title: "Fit donor weights",
        body: `<p>Fit donor weights that minimize squared error against the test geos in the <b>pre-period</b>. Post-period weeks are excluded from the fit.</p><div class="formula">\\[\\min_{w} \\sum_{t \\lt T_0} \\left(y_t - \\sum_j w_j\\, y_{jt}\\right)^2\\]<span class="c">subject to</span> \\(w_j \\ge 0,\\ \\sum_j w_j = 1\\)</div><p>The optimizer starts from equal weights and moves toward the donors that best fit ${tr}.</p>`,
        async show(ctx, instant) {
          const s = { ...base, veil: true, synthTo: T0 - 1, w: uniform, donors: "weighted" };
          render(s, ctx.dur(400));
          if (instant) { render({ ...s, w: fit.w }, 0); ctx.metric("fit", GL.fmt(rmseOf(fit.w))); return; }
          await ctx.wait(500);
          await ctx.animate(4200, (k) => {
            const f = snaps[Math.min(snaps.length - 1, Math.floor(k * (snaps.length - 1)))];
            frame({ ...s, w: f.w });
            M.L.annot.select(".iter").style("opacity", 1).text(`Optimizer step ${f.it.toLocaleString()}`);
            ctx.metric("fit", GL.fmt(rmseOf(f.w)));
          });
        },
      },
      {
        title: "Sparse weights",
        body: `<p>Because weights are non-negative and sum to one, the synthetic control is a <b>weighted average</b> of donors. Most weights are zero.</p><p>Here ${fit.w.filter((w) => w > 0.02).length === 1 ? "one donor does" : fit.w.filter((w) => w > 0.02).length + " donors do"} the work: ${names.map((n, j) => [n, fit.w[j]]).filter((x) => x[1] > 0.02).sort((a, b) => b[1] - a[1]).map((x) => `${x[0]} (${Math.round(x[1] * 100)}%)`).join(", ")}.</p>`,
        show(ctx) {
          render({ ...final, veil: true }, ctx.dur(800));
          ctx.metric("fit", GL.fmt(rmseOf(fit.w))); ctx.metric("est", "–");
        },
      },
      {
        title: "Project the counterfactual",
        body: `<p>Apply the same weights to the donors' post-period sales. The donors were not exposed to the ads, so the weighted average estimates the test geos' counterfactual.</p>`,
        async show(ctx, instant) {
          render(final, ctx.dur(500));
          ctx.metric("fit", GL.fmt(rmseOf(fit.w))); ctx.metric("est", "–");
          if (instant) { render({ ...final, synthTo: T - 1 }, 0); return; }
          await ctx.wait(400);
          await ctx.animate(1800, (k) => frame({ ...final, synthTo: T0 - 1 + k * (T - T0) }));
        },
      },
      {
        title: "Read the lift",
        body: `<p>The shaded post-period gap is the estimated effect. Lift divides the summed gap by the summed counterfactual.</p><div class="formula">\\[\\text{lift} = \\frac{\\sum_{t \\ge T_0} (y_t - \\hat y_t)}{\\sum_{t \\ge T_0} \\hat y_t}\\]</div><p>The simulated true lift is ${GL.fmtPct(D.trueLift)}; the estimate is ${GL.fmtPct(fit.lift)}.</p>${Math.abs(fit.lift - D.trueLift) > 0.01 ? '<p>The error is large. The test geos exceed every donor in level and seasonal amplitude, and a weighted average of donors cannot leave their range. ASC and GSDID, on the next pages, correct for this.</p>' : ''}`,
        show(ctx) {
          render({ ...final, synthTo: T - 1, gap: true, side: "gaps" }, ctx.dur(700));
          ctx.metric("fit", GL.fmt(rmseOf(fit.w))); ctx.metric("est", GL.fmtPct(fit.lift), "good");
        },
      },
      {
        title: "Placebo test",
        body: `<p>Treat each donor as a placebo test geo, fit its synthetic control from the other donors, and compute its gap. Donors received no ads, so these gaps show the null distribution.</p><p>${pl.rank === 1 ? "The test geos' jump after launch is bigger, relative to their pre-period fit, than every placebo's." : `Here the test geos' jump is not unusual: ${pl.rank - 1} of ${pl.runs.length} placebos move as much or more, relative to their pre-period fit.`} It ranks <b>${pl.rank} of ${pl.runs.length + 1}</b>, a rank p-value of ${pl.p.toFixed(2)}.</p>`,
        show(ctx) {
          render({ ...final, synthTo: T - 1, gap: true, side: "gaps", placebo: true }, ctx.dur(900));
          ctx.metric("fit", GL.fmt(rmseOf(fit.w))); ctx.metric("est", GL.fmtPct(fit.lift), "good");
        },
      },
    ],
  });
})();
