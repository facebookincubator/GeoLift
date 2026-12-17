/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function () {
  const E = GL.est, D = GL.scenarios.asc(), T = D.T, T0 = D.T0;
  const sc = E.sc(D), asc = E.asc(D, sc), frames = asc.frames;
  const rmseOf = (cf) => E.rmse(D, D.trY, cf);
  const names = D.donors.map((d) => d.name);
  const tr = "the test geos";
  const all = D.donors.flatMap((d) => d.y).concat(D.trY);
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 6)];
  const wMax = Math.ceil(d3.max(asc.w.concat(sc.w).map(Math.abs)) * 10 + 1) / 10;
  const env = d3.range(T).map((t) => ({ t, lo: d3.min(D.donors, (d) => d.y[t]), hi: d3.max(D.donors, (d) => d.y[t]) }));
  let M, B;

  function labels(s, dur) {
    const items = [{ key: "tr", cls: "treated", text: "Test geos (average)", value: D.trY[T - 1] }];
    if (s.synthTo >= 0) {
      const cf = s.cf;
      const end = Math.floor(s.synthTo);
      items.push({ key: "syn", cls: "synth", text: s.aug ? "Augmented synthetic" : "Synthetic control", value: cf[end], x: end >= T - 1 ? null : M.x(s.synthTo) + 8 });
    }
    if (s.ghost) items.push({ key: "gh", cls: "muted", text: "Plain SC", value: sc.cf[T - 1] });
    items.push({ key: "don", cls: "muted", text: "Donor range", value: env[T - 1].lo - 2 });
    GL.endLabels(M, items, dur);
  }

  function whiskers(s, dur) {
    const data = s.whiskers && s.synthTo >= 0 ? d3.range(T0).map((t) => ({ t, a: D.trY[t], b: s.cf[t] })) : [];
    M.L.marks.selectAll("line.whisker").data(data, (d) => d.t).join(
      (en) => en.append("line").attr("class", "whisker").attr("x1", (d) => M.x(d.t)).attr("x2", (d) => M.x(d.t)).attr("y1", (d) => M.y(d.a)).attr("y2", (d) => M.y(d.a)),
      (up) => up,
      (ex) => ex.transition().duration(dur).style("opacity", 0).remove()
    ).transition().duration(dur).style("opacity", 1).attr("y1", (d) => M.y(d.a)).attr("y2", (d) => M.y(d.b));
  }

  function render(s, dur) {
    M.L.donors.selectAll("path.donor").transition().duration(dur).style("opacity", s.donorsFaint ? 0.25 : 0.6);
    M.L.under.select(".envelope").transition().duration(dur).style("opacity", s.envelope ? 1 : 0);
    const syn = M.L.lines.select("path.synth");
    if (s.synthTo < 0) syn.transition().duration(dur).style("opacity", 0);
    else syn.transition().duration(dur).style("opacity", 1).attr("d", M.line(GL.partial(s.cf, s.synthTo)));
    M.L.lines.select("path.ghost").transition().duration(dur).style("opacity", s.ghost ? 0.8 : 0);
    M.L.fill.select(".gap-area").transition().duration(dur).style("opacity", s.gap ? 1 : 0);
    M.L.annot.select(".gap-note").transition().duration(dur).style("opacity", s.gap ? 1 : 0);
    M.L.annot.select(".iter").text(s.iter || "").transition().duration(dur).style("opacity", s.iter ? 1 : 0);
    whiskers(s, dur);
    B.title(s.barTitle).update(s.w, dur, { labels: s.barLabels, labelMin: 0.1, fmt: d3.format("+.0%") });
    d3.select(".slider").style("display", s.slider ? null : "none");
    labels(s, dur);
  }

  function frame(s) {
    M.L.lines.select("path.synth").interrupt().style("opacity", 1).attr("d", M.line(GL.partial(s.cf, s.synthTo)));
    M.L.marks.selectAll("line.whisker").interrupt().style("opacity", 1).attr("y2", (d) => M.y(s.cf[d.t]));
    B.title(s.barTitle).update(s.w, 0, { labels: s.barLabels, labelMin: 0.1 });
    labels(s, 0);
  }

  const zeros = names.map(() => 0);
  const base = { w: zeros, cf: sc.cf, synthTo: -1, envelope: true, whiskers: false, ghost: false, gap: false, aug: false, barLabels: false, slider: false, barTitle: "Donor weights" };
  const scFinal = { ...base, w: sc.w, cf: sc.cf, synthTo: T0 - 1, whiskers: true, barLabels: true, barTitle: "SC weights: each w ≥ 0, and they add up to 1" };
  const augState = (f) => ({ ...scFinal, aug: true, w: f.w, cf: f.cf, barTitle: "Augmented weights: no sign or sum constraint", donorsFaint: true });
  const ascFinal = augState(frames[frames.length - 1]);

  function setSlider(i) {
    const f = frames[i];
    d3.select(".slider input").property("value", i);
    d3.select(".slider output").text(`λ = ${f.lam.toPrecision(2)}`);
    return f;
  }

  GL.page({
    key: "asc",
    lede: "When the test geo sits outside the range of the donors, plain synthetic control can't reach it. Augmented SC adds a ridge-regression correction that can.",
    metrics: [
      { id: "fit", label: "Pre-period fit (RMSE)" },
      { id: "sc", label: "Plain SC lift" },
      { id: "asc", label: "Augmented SC lift" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for the test geo, the donor range and both synthetic controls" });
      M.L.under.append("path").attr("class", "envelope").attr("d", d3.area().x((d) => M.x(d.t)).y0((d) => M.y(d.lo)).y1((d) => M.y(d.hi))(env));
      M.L.donors.selectAll("path.donor").data(D.donors, (d) => d.name).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0.6);
      const area = d3.area().x((d) => M.x(d.t)).y0((d) => M.y(d.cf)).y1((d) => M.y(d.y));
      M.L.fill.append("path").attr("class", "gap-area").attr("fill", `url(#${M.gid})`).attr("d", area(d3.range(T0, T).map((t) => ({ t, y: D.trY[t], cf: asc.cf[t] })))).style("opacity", 0);
      M.L.lines.append("path").attr("class", "ghost").attr("d", M.line(sc.cf)).style("opacity", 0);
      M.L.lines.append("path").attr("class", "treated").attr("d", M.line(D.trY));
      M.L.lines.append("path").attr("class", "synth").style("opacity", 0);
      M.L.annot.append("text").attr("class", "note iter").attr("x", M.m.l + 10).attr("y", M.m.t + 16).style("opacity", 0);
      M.L.annot.append("text").attr("class", "note big gap-note").attr("x", M.x(T0 + 1)).attr("y", M.m.t + 20).text(`Lift ${GL.fmtPct(asc.lift)}`).style("opacity", 0);
      d3.select("#side").html('<div id="bars"></div><div class="slider"><label for="lam">Ridge penalty</label><span>strong</span><input id="lam" type="range" min="0" max="36" step="1"><span>CV choice</span><output></output></div>');
      B = GL.weightBars("#bars", { labels: names, domain: [-wMax, wMax], fmt: d3.format("+.0%") });
      d3.select(".slider input").on("input", function () {
        ctx.stop();
        const f = setSlider(+this.value);
        frame(augState(f));
        ctx.metric("fit", GL.fmt(rmseOf(f.cf)));
      });
      setSlider(36);
      ctx.metric("true", GL.fmtPct(D.trueLift));
    },
    steps: [
      {
        title: "Outside the donor range",
        body: `<p><span class="key treated"></span><b>The test geos</b> (${D.treated.length}, averaged) are larger than every donor, with seasonal peaks above every donor's. The gray band shows the weekly donor range.</p><p>Synthetic control can only produce weighted averages inside this band.</p>`,
        show(ctx) {
          render(base, ctx.dur(600));
          ctx.metric("fit", "–"); ctx.metric("sc", "–"); ctx.metric("asc", "–");
        },
      },
      {
        title: "Fit plain SC",
        body: `<p>Fit plain synthetic control. The optimizer raises the synthetic control until it reaches the top of the band.</p><p><span class="key neg"></span>Orange whiskers show the pre-period residuals.</p>`,
        async show(ctx, instant) {
          ctx.metric("sc", "–"); ctx.metric("asc", "–");
          if (instant) { render(scFinal, 0); ctx.metric("fit", GL.fmt(rmseOf(sc.cf))); return; }
          const s0 = { ...scFinal, w: sc.snaps[0].w, cf: E.path(D, sc.snaps[0].w) };
          render(s0, ctx.dur(500));
          await ctx.wait(600);
          await ctx.animate(3200, (k) => {
            const f = sc.snaps[Math.min(sc.snaps.length - 1, Math.floor(k * (sc.snaps.length - 1)))];
            const cf = E.path(D, f.w);
            frame({ ...scFinal, w: f.w, cf });
            M.L.annot.select(".iter").style("opacity", 1).text(`Optimizer step ${f.it.toLocaleString()}`);
            ctx.metric("fit", GL.fmt(rmseOf(cf)));
          });
        },
      },
      {
        title: "Bias from the constraint",
        body: `<p>Weights are non-negative and sum to one, so each week the synthetic control is an average of donor values. It cannot exceed the highest donor.</p><p>The residuals are systematic: they peak with the season. Carried into the post-period, this bias inflates the estimate to <b>${GL.fmtPct(sc.lift)}</b> against a true ${GL.fmtPct(D.trueLift)}.</p>`,
        show(ctx) {
          render({ ...scFinal, synthTo: T - 1 }, ctx.dur(900));
          ctx.metric("fit", GL.fmt(rmseOf(sc.cf))); ctx.metric("sc", GL.fmtPct(sc.lift), "bad"); ctx.metric("asc", "–");
        },
      },
      {
        title: "Fit the ridge correction",
        body: `<p>Augmented SC keeps the SC weights and adds a correction. A ridge regression of the pre-period residuals on the donors allows weights that are <b>negative</b> or above 100%, so the fit can leave the band.</p><div class="formula">\\[w_{\\text{aug}} = w_{\\text{SC}} + (x_1 - X_0 w_{\\text{SC}})^{\\top} (X_0 X_0^{\\top} + \\lambda I)^{-1} X_0\\]</div><p>The penalty \\(\\lambda\\) controls the size of the correction. Very large \\(\\lambda\\) recovers plain SC; \\(\\lambda\\) is chosen by cross-validation on held-out weeks. Drag the slider to explore.</p>`,
        async show(ctx, instant) {
          ctx.metric("sc", GL.fmtPct(sc.lift), "bad"); ctx.metric("asc", "–");
          if (instant) { render({ ...ascFinal, slider: true }, 0); setSlider(36); ctx.metric("fit", GL.fmt(rmseOf(asc.cf))); return; }
          render({ ...augState(frames[0]), slider: true }, ctx.dur(500));
          setSlider(0);
          await ctx.wait(700);
          await ctx.animate(3600, (k) => {
            const i = Math.round(k * (frames.length - 1));
            const f = setSlider(i);
            frame({ ...augState(f) });
            ctx.metric("fit", GL.fmt(rmseOf(f.cf)));
          });
        },
      },
      {
        title: "Project and compare",
        body: `<p>Apply the augmented weights in the post-period. <span class="key synth"></span>The augmented counterfactual starts at the test geos' level, while plain SC (gray) starts too low.</p><p>Augmented SC estimates <b>${GL.fmtPct(asc.lift)}</b>, against a true ${GL.fmtPct(D.trueLift)}. Plain SC estimated ${GL.fmtPct(sc.lift)}.</p>`,
        async show(ctx, instant) {
          ctx.metric("fit", GL.fmt(rmseOf(asc.cf))); ctx.metric("sc", GL.fmtPct(sc.lift), "bad");
          setSlider(36);
          if (instant) { render({ ...ascFinal, whiskers: false, synthTo: T - 1, ghost: true, gap: true }, 0); ctx.metric("asc", GL.fmtPct(asc.lift), "good"); return; }
          render({ ...ascFinal, whiskers: false, ghost: true }, ctx.dur(600));
          await ctx.wait(500);
          await ctx.animate(1800, (k) => frame({ ...ascFinal, ghost: true, synthTo: T0 - 1 + k * (T - T0) }));
          render({ ...ascFinal, whiskers: false, synthTo: T - 1, ghost: true, gap: true }, ctx.dur(700));
          ctx.metric("asc", GL.fmtPct(asc.lift), "good");
        },
      },
    ],
  });
})();
