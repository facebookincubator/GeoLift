/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function () {
  const E = GL.est, D = GL.scenarios.sdid(), T = D.T, T0 = D.T0;
  const s = E.sdid(D), did = E.sdid(D, { uniform: true }), sc = E.sc(D);
  const names = D.donors.map((d) => d.name);
  const rmseOf = (cf) => E.rmse(D, D.trY, cf);
  const all = D.donors.flatMap((d) => d.y).concat(D.treated.flatMap((u) => u.y), s.synth);
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 6)];
  const tPost = T0 + (T - T0 - 1) / 2;
  const dd = s.dd, cfPost = dd.trPre + (dd.synPost - dd.synPre);
  let M, UB, TB, CB;

  const shifted = (w, b0) => E.path(D, w, b0);

  function labels(st, dur) {
    const items = [{ key: "tr", cls: "treated", text: "Test geos (average)", value: D.trY[T - 1] }];
    if (st.synth === "shifted") items.push({ key: "syn", cls: "synth", text: "Weighted donors + ω₀", value: shifted(st.w, st.b0)[T0 - 1], x: M.x(T0 - 1) + 8 });
    if (st.synth === "raw") {
      items.push({ key: "syn", cls: "synth", text: "Weighted donors", value: s.synth[T0 - 1], x: M.x(T0 - 1) + 8 });
    }
    if (st.synth === "cf") items.push({ key: "syn", cls: "synth", text: "SDID counterfactual", value: s.cf[Math.floor(st.synthTo)], x: st.synthTo >= T - 1 ? null : M.x(st.synthTo) + 8 });
    if (!st.dd) items.push({ key: "don", cls: "muted", text: D.J + " donor geos", value: d3.min(D.donors, (d) => d.y[T - 1]) - 2 });
    GL.endLabels(M, st.dd ? [] : items, dur);
  }

  function synthPath(st) {
    if (st.synth === "shifted") return GL.partial(shifted(st.w, st.b0), T0 - 1);
    if (st.synth === "raw") return GL.partial(s.synth, T0 - 1);
    if (st.synth === "cf") return GL.partial(s.cf, st.synthTo);
    return null;
  }

  function render(st, dur) {
    const fade = st.dd ? 0.12 : 1;
    M.L.donors.selectAll("path.donor").transition().duration(dur)
      .style("opacity", (d, j) => fade * (st.donors === "weighted" ? (st.w[j] > 0.005 ? 0.3 + 0.7 * Math.min(1, st.w[j] * 4) : 0.07) : 0.55))
      .style("stroke-width", (d, j) => (st.donors === "weighted" ? 1 + 4 * st.w[j] : 1.2));
    M.L.lines.selectAll("path.treated-unit").transition().duration(dur).style("opacity", st.units ? fade : 0);
    M.L.lines.select("path.treated").transition().duration(dur).style("opacity", st.dd ? 0.25 : 1);
    const p = synthPath(st), syn = M.L.lines.select("path.synth");
    if (!p) syn.transition().duration(dur).style("opacity", 0);
    else syn.transition().duration(dur).style("opacity", st.dd ? 0.25 : 1).attr("d", M.line(p));
    M.L.lines.select("path.ghost").transition().duration(dur).style("opacity", st.ghostShifted ? 0.8 : 0);
    M.L.marks.selectAll("line.offset").transition().duration(dur).style("opacity", st.offsets ? 1 : 0);
    M.L.marks.select(".offset-note").transition().duration(dur).style("opacity", st.offsets ? 1 : 0);
    M.L.under.selectAll("rect.band").transition().duration(dur).style("opacity", (d, i) => (st.bands ? Math.min(0.5, st.lam[i] * 1.6) : 0));
    M.L.fill.select(".gap-area").transition().duration(dur).style("opacity", st.gap ? 1 : 0);
    M.L.annot.select(".gap-note").transition().duration(dur).style("opacity", st.gap ? 1 : 0);
    M.L.annot.select(".iter").text(st.iter || "").transition().duration(dur).style("opacity", st.iter ? 1 : 0);
    M.L.annot.select(".dd").transition().duration(dur).style("opacity", st.dd ? 1 : 0);
    UB.update(st.w, dur, { labels: st.wLabels, labelMin: 0.06 });
    tbars(st.lam, dur);
    d3.select("#ubars").style("display", st.side === "unit" ? null : "none");
    d3.select("#tbars").style("display", st.side === "time" ? null : "none");
    d3.select("#cmp").style("display", st.side === "cmp" ? null : "none");
    labels(st, dur);
  }

  function tbars(lam, dur) {
    const y = TB.y;
    TB.g.selectAll("rect.tbar").data(lam).join("rect").attr("class", "tbar").attr("x", (d, i) => TB.x(i) - 5).attr("width", 10).attr("rx", 2)
      .transition().duration(dur).ease(d3.easeLinear).attr("y", (d) => y(d)).attr("height", (d) => y(0) - y(d));
    TB.g.selectAll("text.bar-label").data(lam.map((v, i) => ({ v, i })).filter((d) => d.v >= 0.05), (d) => d.i).join("text").attr("class", "bar-label").attr("text-anchor", "middle")
      .attr("x", (d) => TB.x(d.i)).attr("y", (d) => y(d.v) - 4).text((d) => d3.format(".0%")(d.v));
  }

  const zeros = names.map(() => 0), lamZero = new Array(T0).fill(0), uniformW = names.map(() => 1 / D.J);
  const base = { units: true, donors: "all", w: zeros, b0: 0, synth: "none", synthTo: -1, lam: lamZero, side: "unit" };
  const unitDone = { ...base, donors: "weighted", w: s.omega, b0: s.unit.b0, synth: "shifted", wLabels: true };
  const timeDone = { ...unitDone, synth: "raw", side: "time", lam: s.lam, bands: true };

  GL.page({
    key: "sdid",
    lede: "Synthetic DiD weights the donors and the pre-launch weeks, then runs a difference-in-differences on the weighted data. Levels don't have to match, only the shape over time.",
    metrics: [
      { id: "fit", label: "Pre-period fit (RMSE)" },
      { id: "est", label: "SDID lift" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for test geos, donors and the SDID counterfactual" });
      M.L.under.selectAll("rect.band").data(s.lam).join("rect").attr("class", "band").attr("x", (d, i) => M.x(i - 0.5)).attr("width", M.x(1) - M.x(0)).attr("y", M.m.t).attr("height", M.H - M.m.b - M.m.t).style("opacity", 0);
      M.L.donors.selectAll("path.donor").data(D.donors, (d) => d.name).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0);
      const area = d3.area().x((d) => M.x(d.t)).y0((d) => M.y(d.cf)).y1((d) => M.y(d.y));
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`).attr("d", area(d3.range(T0, T).map((t) => ({ t, y: D.trY[t], cf: s.cf[t] })))).style("opacity", 0);
      M.L.lines.selectAll("path.treated-unit").data(D.treated).join("path").attr("class", "treated-unit").attr("d", (u) => M.line(u.y)).style("opacity", 0);
      M.L.lines.append("path").attr("class", "ghost").attr("d", M.line(GL.partial(shifted(s.omega, s.unit.b0), T0 - 1))).style("opacity", 0);
      M.L.lines.append("path").attr("class", "treated").attr("d", M.line(D.trY));
      M.L.lines.append("path").attr("class", "synth").style("opacity", 0);
      const sh = shifted(s.omega, s.unit.b0);
      M.L.marks.selectAll("line.offset").data([4, 14, 24, 34]).join("line").attr("class", "offset").attr("x1", (t) => M.x(t)).attr("x2", (t) => M.x(t)).attr("y1", (t) => M.y(s.synth[t])).attr("y2", (t) => M.y(sh[t])).style("opacity", 0);
      M.L.marks.append("text").attr("class", "note offset-note").attr("x", M.x(14) + 6).attr("y", M.y((s.synth[14] + sh[14]) / 2) + 4).text(`same gap every week: ω₀ = ${s.unit.b0.toFixed(1)}`).style("opacity", 0);
      M.L.annot.append("text").attr("class", "note iter").attr("x", M.m.l + 10).attr("y", M.m.t + 16).style("opacity", 0);
      M.L.annot.append("text").attr("class", "note big gap-note").attr("x", M.x(T0 + 1)).attr("y", M.m.t + 20).text(`Lift ${GL.fmtPct(s.lift)}`).style("opacity", 0);

      // 2×2 difference-in-differences overlay
      const g = M.L.annot.append("g").attr("class", "dd").style("opacity", 0);
      const P = (t, v) => [M.x(t), M.y(v)];
      const defs = M.svg.select("defs");
      ["synth", "treated"].forEach((k) => defs.append("marker").attr("id", "ah-" + k + M.gid).attr("viewBox", "0 0 10 10").attr("refX", 8).attr("refY", 5).attr("markerWidth", 7).attr("markerHeight", 7).attr("orient", "auto-start-reverse")
        .append("path").attr("d", "M0,0L10,5L0,10z").style("fill", `var(--${k === "synth" ? "synth" : "treated"})`));
      const seg = (a, b, cls, mk) => g.append("line").attr("class", "arrow " + cls).attr("x1", a[0]).attr("y1", a[1]).attr("x2", b[0]).attr("y2", b[1]).attr("marker-end", mk ? `url(#ah-${mk}${M.gid})` : null);
      seg(P(s.preT, dd.synPre), P(tPost, dd.synPost), "synth", "synth");
      seg(P(s.preT, dd.trPre), P(tPost, cfPost), "cf", "treated");
      g.append("line").attr("class", "arrow").style("stroke", "var(--treated)").attr("x1", P(s.preT, dd.trPre)[0]).attr("y1", P(s.preT, dd.trPre)[1]).attr("x2", P(tPost, dd.trPost)[0]).attr("y2", P(tPost, dd.trPost)[1]);
      const bx = M.x(tPost) + 16;
      g.append("line").attr("class", "tau").attr("x1", bx).attr("x2", bx).attr("y1", M.y(cfPost)).attr("y2", M.y(dd.trPost));
      g.append("line").attr("class", "tau").attr("x1", bx - 4).attr("x2", bx + 4).attr("y1", M.y(cfPost)).attr("y2", M.y(cfPost));
      g.append("line").attr("class", "tau").attr("x1", bx - 4).attr("x2", bx + 4).attr("y1", M.y(dd.trPost)).attr("y2", M.y(dd.trPost));
      g.append("text").attr("class", "note big").attr("x", bx + 8).attr("y", M.y((cfPost + dd.trPost) / 2) + 5).text(`τ = ${GL.fmt(s.tau, 1)}`);
      [[s.preT, dd.trPre, "treated", "Test, before (λ-weighted)"], [tPost, dd.trPost, "treated", "Test, after"], [s.preT, dd.synPre, "synth", "Donors, before (λ-weighted)"], [tPost, dd.synPost, "synth", "Donors, after"]].forEach(([t, v, cls, lab]) => {
        g.append("circle").attr("class", "pt " + cls).attr("cx", M.x(t)).attr("cy", M.y(v)).attr("r", 6);
        g.append("text").attr("class", "note").attr("x", M.x(t) + (t < T0 ? -10 : 10)).attr("y", M.y(v) + (cls === "synth" ? 18 : -10)).attr("text-anchor", t < T0 ? "end" : "start").text(lab);
      });
      g.append("circle").attr("class", "pt cf").attr("cx", M.x(tPost)).attr("cy", M.y(cfPost)).attr("r", 6);
      g.append("text").attr("class", "note").attr("x", M.x(tPost) + 10).attr("y", M.y(cfPost) + 20).text("Counterfactual");

      d3.select("#side").html('<div id="ubars"></div><div id="tbars"></div><div id="cmp"></div>');
      UB = GL.weightBars("#ubars", { labels: names, domain: [0, 0.4] }).title("Unit weights ω: each ≥ 0, sum to 1, penalty spreads them out");
      const W = 760, H = 170, tsvg = d3.select("#tbars").append("svg").attr("viewBox", `0 0 ${W} ${H}`).attr("class", "chart bars");
      const tx = d3.scaleLinear().domain([0, T - 1]).range([M.m.l, W - M.m.r]);
      const ty = d3.scaleLinear().domain([0, Math.max(0.3, d3.max(s.lam) * 1.15)]).range([H - 28, 26]);
      tsvg.append("rect").attr("class", "post-bg").attr("x", tx(T0 - 0.5)).attr("y", 26).attr("width", tx(T - 1) + 6 - tx(T0 - 0.5)).attr("height", H - 54);
      tsvg.append("g").attr("class", "axis y").attr("transform", `translate(${M.m.l},0)`).call(d3.axisLeft(ty).ticks(3).tickFormat(d3.format(".0%")).tickSize(-(W - M.m.l - M.m.r))).call((gg) => gg.select(".domain").remove());
      tsvg.append("g").attr("class", "axis x").attr("transform", `translate(0,${H - 28})`).call(d3.axisBottom(tx).tickValues(d3.range(0, T, 8)).tickFormat((d) => "Wk " + (d + 1)).tickSize(4)).call((gg) => gg.select(".domain").remove());
      tsvg.append("text").attr("class", "panel-title").attr("x", M.m.l).attr("y", 14).text("Time weights λ: pre-launch weeks that best predict the donors' post-launch average");
      tsvg.append("text").attr("class", "note").attr("x", tx(T0) + 10).attr("y", ty(0) - 34).text("target: donors' average");
      tsvg.append("text").attr("class", "note").attr("x", tx(T0) + 10).attr("y", ty(0) - 18).text("over these weeks");
      TB = { x: tx, y: ty, g: tsvg.append("g") };

      const est = [{ k: "DiD (equal weights)", v: did.lift }, { k: "Synthetic control", v: sc.lift }, { k: "Synthetic DiD", v: s.lift }];
      const csvg = d3.select("#cmp").append("svg").attr("viewBox", `0 0 ${W} 170`).attr("class", "chart");
      const cx = d3.scaleLinear().domain([0, 0.16]).range([170, W - 90]);
      const cy = d3.scaleBand().domain(est.map((d) => d.k)).range([30, 150]).padding(0.35);
      csvg.append("text").attr("class", "panel-title").attr("x", 16).attr("y", 16).text("Estimated lift on the same data");
      csvg.append("g").attr("class", "axis x").attr("transform", "translate(0,150)").call(d3.axisBottom(cx).ticks(4).tickFormat(d3.format(".0%")).tickSize(-120)).call((gg) => gg.select(".domain").remove());
      csvg.selectAll("rect").data(est).join("rect").attr("class", (d) => "bar" + (d.k === "Synthetic DiD" ? "" : " neg")).attr("x", cx(0)).attr("y", (d) => cy(d.k)).attr("height", cy.bandwidth()).attr("width", (d) => Math.min(cx(0.16), cx(d.v)) - cx(0)).attr("rx", 3);
      csvg.selectAll("text.hbar-label").data(est).join("text").attr("class", "hbar-label").attr("x", 160).attr("y", (d) => cy(d.k) + cy.bandwidth() / 2 + 4).attr("text-anchor", "end").text((d) => d.k);
      csvg.selectAll("text.hbar-val").data(est).join("text").attr("class", "hbar-val").attr("x", (d) => Math.min(cx(0.16), cx(d.v)) + 6).attr("y", (d) => cy(d.k) + cy.bandwidth() / 2 + 4).text((d) => GL.fmtPct(d.v) + (d.v > 0.16 ? " (off scale)" : ""));
      csvg.append("line").attr("class", "truth").attr("x1", cx(D.trueLift)).attr("x2", cx(D.trueLift)).attr("y1", 24).attr("y2", 152);
      csvg.append("text").attr("class", "hbar-val").attr("x", cx(D.trueLift)).attr("y", 22).attr("text-anchor", "middle").text(`truth ${GL.fmtPct(D.trueLift)}`);
      ctx.metric("true", GL.fmtPct(D.trueLift));
    },
    steps: [
      {
        title: "Several test geos",
        body: `<p><span class="key treated"></span>${D.treated.length} test geos ran ads from week ${T0 + 1}. The bold line is their average, the outcome we measure.</p><p><span class="key donor"></span>Every test geo lies above every donor. Synthetic control cannot match that level: on this data it estimates <b>${GL.fmtPct(sc.lift)}</b>.</p>`,
        show(ctx) {
          render(base, ctx.dur(700));
          ctx.metric("fit", "–"); ctx.metric("est", "–");
        },
      },
      {
        title: "Fit unit weights",
        body: `<p>SDID also fits unit weights, with two changes from SC:</p><p>1. An <b>intercept</b> \\(\\omega_0\\) shifts the weighted donors up or down, so only the week-to-week pattern must match.<br>2. A <b>penalty</b> on concentrated weights spreads them over more donors, reducing sensitivity to any single donor.</p><div class="formula">\\[\\min_{\\omega_0,\\,\\omega} \\sum_{t \\lt T_0} \\left(\\omega_0 + \\sum_j \\omega_j y_{jt} - \\bar y_t\\right)^2 + \\zeta^2 T_0 \\lVert \\omega \\rVert^2\\]</div>`,
        async show(ctx, instant) {
          ctx.metric("est", "–");
          if (instant) { render(unitDone, 0); ctx.metric("fit", GL.fmt(E.rmse(D, D.trY, shifted(s.omega, s.unit.b0)))); return; }
          const sn = s.unit.snaps;
          render({ ...unitDone, w: sn[0].w, b0: sn[0].b0, wLabels: false }, ctx.dur(500));
          await ctx.wait(600);
          await ctx.animate(3800, (k) => {
            const f = sn[Math.min(sn.length - 1, Math.floor(k * (sn.length - 1)))];
            const st = { ...unitDone, w: f.w, b0: f.b0, wLabels: false };
            M.L.donors.selectAll("path.donor").interrupt().style("opacity", (d, j) => (f.w[j] > 0.005 ? 0.3 + 0.7 * Math.min(1, f.w[j] * 4) : 0.07)).style("stroke-width", (d, j) => 1 + 4 * f.w[j]);
            M.L.lines.select("path.synth").interrupt().style("opacity", 1).attr("d", M.line(synthPath(st)));
            UB.update(f.w, 0);
            labels(st, 0);
            M.L.annot.select(".iter").style("opacity", 1).text(`Optimizer step ${f.it.toLocaleString()}`);
            ctx.metric("fit", GL.fmt(E.rmse(D, D.trY, shifted(f.w, f.b0))));
          });
          render(unitDone, ctx.dur(300));
        },
      },
      {
        title: "Constant level gap",
        body: `<p>Without the intercept, the weighted donors lie far below the test geos. The gap is roughly constant across weeks, so it introduces no bias.</p><p>Difference-in-differences compares <b>changes</b>, not levels, and a constant gap cancels out of a change.</p>`,
        show(ctx) {
          render({ ...unitDone, synth: "raw", ghostShifted: true, offsets: true }, ctx.dur(900));
          ctx.metric("fit", "–"); ctx.metric("est", "–");
        },
      },
      {
        title: "Fit time weights",
        body: `<p>Time weights define the pre-period baseline. SDID weights pre-period weeks so that the weighted donor values best predict the donors' <b>post-period</b> average.</p><div class="formula">\\[\\min_{\\lambda_0,\\,\\lambda} \\sum_j \\left(\\lambda_0 + \\sum_{t \\lt T_0} \\lambda_t y_{jt} - \\bar y_{j,\\text{post}}\\right)^2\\]</div><p>Here a few weeks near launch carry most of the weight, rather than an even average over all ${T0} weeks.</p><p class="note">This step runs only with time weights on (SDID-TW, <code>"SDID"</code> in code). SDID without them weights every pre-period week equally.</p>`,
        async show(ctx, instant) {
          ctx.metric("fit", "–"); ctx.metric("est", "–");
          if (instant) { render(timeDone, 0); return; }
          const sn = s.time.snaps;
          render({ ...timeDone, lam: sn[0].w }, ctx.dur(500));
          await ctx.wait(600);
          await ctx.animate(3400, (k) => {
            const f = sn[Math.min(sn.length - 1, Math.floor(k * (sn.length - 1)))];
            tbars(f.w, 0);
            M.L.under.selectAll("rect.band").interrupt().style("opacity", (d, i) => Math.min(0.5, f.w[i] * 1.6));
            M.L.annot.select(".iter").style("opacity", 1).text(`Optimizer step ${f.it.toLocaleString()}`);
          });
          M.L.annot.select(".iter").transition().duration(300).style("opacity", 0);
        },
      },
      {
        title: "Weighted difference-in-differences",
        body: `<p>Collapse the data to four numbers: test geos and donors, each pre-period (\\(\\lambda\\)-weighted) and post-period (average).</p><p><span class="key synth"></span>The donors' change, added to the test geos' pre-period level, gives the <b>counterfactual</b>. The observed post-period average minus the counterfactual is the effect \\(\\tau\\).</p><div class="formula">\\[\\tau = \\Delta_{\\text{test}} - \\Delta_{\\text{donors}}\\]<span class="c">\\(\\Delta\\) = post-launch average − \\(\\lambda\\)-weighted pre-launch</span><br><span class="c">donors combined with weights \\(\\omega\\)</span></div>`,
        show(ctx) {
          render({ ...timeDone, dd: true, bands: false }, ctx.dur(900));
          ctx.metric("fit", "–"); ctx.metric("est", "–");
        },
      },
      {
        title: "The counterfactual path",
        body: `<p>Each week, the counterfactual is the weighted donors shifted by the \\(\\lambda\\)-weighted pre-period gap. In the post-period, its average distance below the test geos equals \\(\\tau\\).</p><p>SDID estimates <b>${GL.fmtPct(s.lift)}</b>; the true lift is ${GL.fmtPct(D.trueLift)}.</p>`,
        async show(ctx, instant) {
          const fin = { ...timeDone, synth: "cf", synthTo: T - 1, bands: false, side: "time", gap: true };
          ctx.metric("fit", GL.fmt(rmseOf(s.cf)));
          if (instant) { render(fin, 0); ctx.metric("est", GL.fmtPct(s.lift), "good"); return; }
          render({ ...fin, synthTo: T0 - 1, gap: false }, ctx.dur(700));
          await ctx.wait(700);
          await ctx.animate(1600, (k) => M.L.lines.select("path.synth").attr("d", M.line(GL.partial(s.cf, T0 - 1 + k * (T - T0)))));
          render(fin, ctx.dur(600));
          ctx.metric("est", GL.fmtPct(s.lift), "good");
        },
      },
      {
        title: "Compare the estimators",
        body: `<p>Same data, three estimators:</p><p><b>DiD</b> weights every donor and week equally, so donors with different trends bias it: ${GL.fmtPct(did.lift)}.<br><b>SC</b> cannot match the test geos' level: ${GL.fmtPct(sc.lift)}.<br><b>SDID</b> matches the shape and differences out the level: ${GL.fmtPct(s.lift)}.</p>`,
        show(ctx) {
          render({ ...timeDone, synth: "cf", synthTo: T - 1, bands: false, side: "cmp", gap: true }, ctx.dur(700));
          ctx.metric("fit", GL.fmt(rmseOf(s.cf))); ctx.metric("est", GL.fmtPct(s.lift), "good");
        },
      },
    ],
  });
})();
