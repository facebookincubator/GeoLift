/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function () {
  const E = GL.est, D = GL.scenarios.gsdid(), T = D.T, T0 = D.T0;
  const s = E.sdid(D), a = E.gsdid(D, s);
  const rmseOf = (cf) => E.rmse(D, D.trY, cf);
  const all = D.donors.flatMap((d) => d.y).concat(D.treated.flatMap((u) => u.y));
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 6)];
  const resid = D.trY.map((v, t) => v - s.cf[t]);
  const cMax = Math.ceil(d3.max(resid.slice(0, T0).concat(a.c).map(Math.abs)) + 1);
  const mixCf = (k) => s.cf.map((v, t) => v + k * a.c[t]);
  let M, C;

  function labels(st, dur) {
    const items = [{ key: "tr", cls: "treated", text: "Test geos (average)", value: D.trY[T - 1] }];
    if (st.synthTo >= 0) items.push({ key: "syn", cls: "synth", text: st.k > 0.5 ? "GSDID counterfactual" : "SDID counterfactual", value: st.cf[T - 1] });
    if (st.ghost) items.push({ key: "gh", cls: "muted", text: "SDID", value: s.cf[T - 1] });
    items.push({ key: "don", cls: "muted", text: D.J + " donor geos", value: d3.min(D.donors, (d) => d.y[T - 1]) - 2 });
    GL.endLabels(M, items, dur);
  }

  function whiskers(st, dur) {
    const data = st.whiskers ? d3.range(T0).map((t) => ({ t })) : [];
    M.L.marks.selectAll("line.whisker").data(data, (d) => d.t).join(
      (en) => en.append("line").attr("class", "whisker").attr("x1", (d) => M.x(d.t)).attr("x2", (d) => M.x(d.t)).attr("y1", (d) => M.y(D.trY[d.t])).attr("y2", (d) => M.y(D.trY[d.t])),
      (up) => up,
      (ex) => ex.transition().duration(dur).style("opacity", 0).remove()
    ).transition().duration(dur).style("opacity", 1).attr("y1", (d) => M.y(D.trY[d.t])).attr("y2", (d) => M.y(st.cf[d.t]));
  }

  function render(st, dur) {
    M.L.donors.selectAll("path.donor").transition().duration(dur).style("opacity", st.synthTo >= 0 ? 0.3 : 0.55);
    M.L.lines.selectAll("path.treated-unit").transition().duration(dur).style("opacity", st.units ? 1 : 0);
    const syn = M.L.lines.select("path.synth");
    if (st.synthTo < 0) syn.transition().duration(dur).style("opacity", 0);
    else syn.transition().duration(dur).style("opacity", 1).attr("d", M.line(GL.partial(st.cf, st.synthTo)));
    M.L.lines.select("path.ghost").transition().duration(dur).style("opacity", st.ghost ? 0.8 : 0);
    M.L.fill.select(".gap-area").transition().duration(dur).style("opacity", st.gap ? 1 : 0);
    M.L.annot.select(".gap-note").transition().duration(dur).style("opacity", st.gap ? 1 : 0);
    whiskers(st, dur);
    C.L.marks.selectAll("rect.rbar").transition().duration(dur).style("opacity", st.side === "corr" && st.resid ? 0.55 : 0);
    C.L.lines.select("path.corr").transition().duration(dur).style("opacity", st.corrTo >= 0 ? 1 : 0).attr("d", st.corrTo >= 0 ? C.line(GL.partial(a.c, st.corrTo)) : null);
    C.L.annot.selectAll("text").transition().duration(dur).style("opacity", st.corrTo >= T - 1 ? 1 : 0);
    d3.select("#corr").style("display", st.side === "corr" ? null : "none");
    d3.select("#cmp").style("display", st.side === "cmp" ? null : "none");
    labels(st, dur);
  }

  const base = { units: true, synthTo: -1, cf: s.cf, k: 0, whiskers: false, ghost: false, gap: false, side: "corr", resid: false, corrTo: -1 };
  const sdidShown = { ...base, synthTo: T - 1, whiskers: true, resid: true };
  const corrShown = { ...sdidShown, corrTo: T - 1 };
  const gsdidShown = { ...corrShown, cf: a.cf, k: 1, ghost: true };

  GL.page({
    key: "gsdid",
    lede: "Generalized SDID keeps everything SDID does, then removes the pre-period pattern SDID couldn't fit with a ridge-regression correction, applied week by week.",
    metrics: [
      { id: "fit", label: "Pre-period fit (RMSE)" },
      { id: "sdid", label: "SDID lift" },
      { id: "gsdid", label: "GSDID lift" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for test geos, donors and the SDID and GSDID counterfactuals" });
      M.L.donors.selectAll("path.donor").data(D.donors, (d) => d.name).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0);
      const area = d3.area().x((d) => M.x(d.t)).y0((d) => M.y(d.cf)).y1((d) => M.y(d.y));
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`).attr("d", area(d3.range(T0, T).map((t) => ({ t, y: D.trY[t], cf: a.cf[t] })))).style("opacity", 0);
      M.L.lines.selectAll("path.treated-unit").data(D.treated).join("path").attr("class", "treated-unit").attr("d", (u) => M.line(u.y)).style("opacity", 0);
      M.L.lines.append("path").attr("class", "ghost").attr("d", M.line(s.cf)).style("opacity", 0);
      M.L.lines.append("path").attr("class", "treated").attr("d", M.line(D.trY));
      M.L.lines.append("path").attr("class", "synth").style("opacity", 0);
      M.L.annot.append("text").attr("class", "note big gap-note").attr("x", M.x(T0 + 1)).attr("y", M.m.t + 20).text(`Lift ${GL.fmtPct(a.lift)}`).style("opacity", 0);

      d3.select("#side").html('<div id="corr"></div><div id="cmp"></div>');
      C = GL.timeChart("#corr", { T, T0, y: [-cMax, cMax], height: 210, yTicks: 3, regionLabels: false, margin: { t: 22, b: 30 }, label: "SDID's pre-period miss and the ridge correction" });
      C.svg.append("text").attr("class", "panel-title").attr("x", C.m.l).attr("y", 12).text("Orange: SDID's miss each week (test − SDID).  Purple: ridge correction cₜ");
      C.L.under.append("line").attr("class", "zero").attr("x1", C.m.l).attr("x2", C.x(T - 1)).attr("y1", C.y(0)).attr("y2", C.y(0));
      C.L.marks.selectAll("rect.rbar").data(d3.range(T0)).join("rect").attr("class", "rbar").attr("x", (t) => C.x(t) - 4).attr("width", 8)
        .attr("y", (t) => C.y(Math.max(0, resid[t]))).attr("height", (t) => Math.abs(C.y(resid[t]) - C.y(0))).style("opacity", 0);
      C.L.lines.append("path").attr("class", "corr").style("opacity", 0);
      C.L.annot.append("text").attr("class", "note").attr("x", C.x(T0) + 8).attr("y", C.m.t + 14).text(`average after launch: c̄ = ${GL.fmt(a.cBar, 2)}`).style("opacity", 0);

      const est = [{ k: "Synthetic DiD", v: s.lift, bad: true }, { k: "Generalized SDID", v: a.lift }];
      const W = 760, csvg = d3.select("#cmp").append("svg").attr("viewBox", `0 0 ${W} 150`).attr("class", "chart");
      const cx = d3.scaleLinear().domain([0, 0.1]).range([170, W - 90]);
      const cy = d3.scaleBand().domain(est.map((d) => d.k)).range([34, 128]).padding(0.35);
      csvg.append("text").attr("class", "panel-title").attr("x", 16).attr("y", 16).text("Estimated lift on the same data");
      csvg.append("g").attr("class", "axis x").attr("transform", "translate(0,128)").call(d3.axisBottom(cx).ticks(5).tickFormat(d3.format(".0%")).tickSize(-96)).call((gg) => gg.select(".domain").remove());
      csvg.selectAll("rect").data(est).join("rect").attr("class", (d) => "bar" + (d.bad ? " neg" : "")).attr("x", cx(0)).attr("y", (d) => cy(d.k)).attr("height", cy.bandwidth()).attr("width", (d) => cx(d.v) - cx(0)).attr("rx", 3);
      csvg.selectAll("text.hbar-label").data(est).join("text").attr("class", "hbar-label").attr("x", 160).attr("y", (d) => cy(d.k) + cy.bandwidth() / 2 + 4).attr("text-anchor", "end").text((d) => d.k);
      csvg.selectAll("text.hbar-val").data(est).join("text").attr("class", "hbar-val").attr("x", (d) => cx(d.v) + 6).attr("y", (d) => cy(d.k) + cy.bandwidth() / 2 + 4).text((d) => GL.fmtPct(d.v));
      csvg.append("line").attr("class", "truth").attr("x1", cx(D.trueLift)).attr("x2", cx(D.trueLift)).attr("y1", 28).attr("y2", 130);
      csvg.append("text").attr("class", "hbar-val").attr("x", cx(D.trueLift)).attr("y", 26).attr("text-anchor", "middle").text(`truth ${GL.fmtPct(D.trueLift)}`);
      ctx.metric("true", GL.fmtPct(D.trueLift));
    },
    steps: [
      {
        title: "Larger seasonal amplitude",
        body: `<p><span class="key treated"></span>Same data as the other pages: ${D.treated.length} test geos above every donor, with seasonal amplitude larger than any donor's.</p><p>The intercept corrects the level. A weighted average of donors cannot exceed the largest donor's seasonal amplitude.</p>`,
        show(ctx) {
          render(base, ctx.dur(700));
          ctx.metric("fit", "–"); ctx.metric("sdid", "–"); ctx.metric("gsdid", "–");
        },
      },
      {
        title: "Compute SDID's residuals",
        body: `<p>Fit SDID exactly as before: unit weights, time weights, weighted DiD.</p><p class="note">The time weights in this step apply only to GSDID-TW (<code>"GSDID"</code> in code). GSDID without them weights every pre-period week equally.</p><p><span class="key neg"></span>The pre-period residuals are not noise; they follow the season. The same pattern persists in the post-period, so part of the seasonal variation biases the SDID estimate: <b>${GL.fmtPct(s.lift)}</b> against a true ${GL.fmtPct(D.trueLift)}.</p>`,
        show(ctx) {
          render(sdidShown, ctx.dur(900));
          ctx.metric("fit", GL.fmt(rmseOf(s.cf))); ctx.metric("sdid", GL.fmtPct(s.lift), "bad"); ctx.metric("gsdid", "–");
        },
      },
      {
        title: "Fit the ridge correction",
        body: `<p>A ridge regression relates each donor's pre-period profile to its own post-period change. Applied to SDID's residuals, it gives a correction for every week.</p><div class="formula">\\[c_t = \\sum_j w^{\\text{ridge}}_j \\left(y_{jt} - \\lambda \\cdot x_j\\right)\\]\\[w^{\\text{ridge}} = (a - B\\omega)^{\\top} (\\tilde B\\tilde B^{\\top} + \\alpha I)^{-1} \\tilde B\\]</div><p>\\(\\tilde B\\) is \\(B\\) with each pre-period week's donor average subtracted, so the ridge weights sum to zero. For brevity, this walkthrough omits the centering and uses \\(B\\) directly.</p><p>The purple line tracks the orange pre-period residuals. In the post-period, it is the part of SDID's gap due to that pattern, not the ads. \\(\\alpha\\) is chosen by leave-one-donor-out cross-validation.</p>`,
        async show(ctx, instant) {
          ctx.metric("fit", GL.fmt(rmseOf(s.cf))); ctx.metric("sdid", GL.fmtPct(s.lift), "bad"); ctx.metric("gsdid", "–");
          if (instant) { render(corrShown, 0); return; }
          render(sdidShown, ctx.dur(400));
          await ctx.wait(500);
          await ctx.animate(2600, (k) => C.L.lines.select("path.corr").interrupt().style("opacity", 1).attr("d", C.line(GL.partial(a.c, k * (T - 1)))));
          render(corrShown, ctx.dur(400));
        },
      },
      {
        title: "Apply the correction",
        body: `<p>Add \\(c_t\\) to the SDID counterfactual each week. The pre-period residuals shrink, and in the post-period the counterfactual shifts by the average correction \\(\\bar c\\).</p><div class="formula">\\[\\tau_{\\text{GSDID}} = \\tau_{\\text{SDID}} - \\bar c\\]</div><p>The unit weights don't change: they're still non-negative and sum to one.</p>`,
        async show(ctx, instant) {
          ctx.metric("sdid", GL.fmtPct(s.lift), "bad"); ctx.metric("gsdid", "–");
          if (instant) { render(gsdidShown, 0); ctx.metric("fit", GL.fmt(rmseOf(a.cf))); return; }
          render({ ...corrShown, ghost: true }, ctx.dur(500));
          await ctx.wait(600);
          await ctx.animate(2400, (k) => {
            const cf = mixCf(k);
            M.L.lines.select("path.synth").interrupt().attr("d", M.line(cf));
            M.L.marks.selectAll("line.whisker").interrupt().attr("y2", (d) => M.y(cf[d.t]));
            labels({ ...corrShown, cf, k, ghost: true }, 0);
            ctx.metric("fit", GL.fmt(rmseOf(cf)));
          });
          render(gsdidShown, 0);
        },
      },
      {
        title: "Read the lift",
        body: `<p>GSDID estimates <b>${GL.fmtPct(a.lift)}</b> against a true ${GL.fmtPct(D.trueLift)}. SDID alone estimates ${GL.fmtPct(s.lift)}.</p><p>Because the weights are unchanged and the correction is recomputed inside every resample, SDID's inference (placebo for one test geo, bootstrap for several) still applies, and the interval is centered on the corrected estimate.</p>`,
        show(ctx) {
          render({ ...gsdidShown, whiskers: false, gap: true, side: "cmp" }, ctx.dur(800));
          ctx.metric("fit", GL.fmt(rmseOf(a.cf))); ctx.metric("sdid", GL.fmtPct(s.lift), "bad"); ctx.metric("gsdid", GL.fmtPct(a.lift), "good");
        },
      },
    ],
  });
})();
