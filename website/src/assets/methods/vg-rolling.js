/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Rolling-origin cross-validation over the four estimators, at GeoLift's defaults (5 folds of 5 periods).
(function () {
  const V = GL.vg, S = GL.scenarios.shared(), T = S.T, T0 = S.T0;
  const b = 5, nf = 5, tests = S.treated.map((u) => u.y), keys = V.EST.map((e) => e.key);
  const win = (f) => [T0 - (f + 1) * b, T0 - f * b];
  const jobs = [];
  for (let f = 0; f < nf; f++) keys.forEach((key) => jobs.push({ f, key }));
  const q = V.queue(jobs.length, (i) => {
    const { f, key } = jobs[i], [s0, s1] = win(f);
    const P = V.panel(S.donors, tests, s0, s1);           // fitted as if the test started at s0
    const fit = V.fit(P, key);
    return { f, key, cf: fit.cf, mse: V.mse(P.trY, fit.cf, s0, s1) };
  }, V.alive());
  const at = (f, key) => q.res[f * keys.length + keys.indexOf(key)];
  const foldDone = (f) => q.upto((f + 1) * keys.length - 1);
  const meanUpTo = (f) => Object.fromEntries(keys.map((k) => [k, V.mean(d3.range(f + 1).map((g) => at(g, k).mse))]));
  const capFor = (vals) => { const s = Object.values(vals).filter(isFinite).sort((x, y) => x - y); return 2.5 * s[Math.min(2, s.length - 1)]; };
  const wk = (t) => "week " + (t + 1);

  const vals = {};
  let winner = null, wfit = null;
  q.all().then(() => {
    const m = meanUpTo(nf - 1), order = keys.slice().sort((x, y) => m[x] - m[y]);
    winner = order[0];
    wfit = V.fit(S, winner);
    Object.assign(vals, {
      win: V.NAME[winner], winmse: GL.fmt(m[winner]), second: V.NAME[order[1]], secmse: GL.fmt(m[order[1]]),
      rest: order.slice(2).map((k) => `${V.NAME[k]} (${GL.fmt(m[k])})`).join(" and "),
      winlift: GL.fmtPct(wfit.lift), err: GL.fmt(Math.abs(wfit.lift - S.trueLift) * 100, 2),
    });
    fill();
  });
  foldDone(0).then(() => {
    const m = Object.fromEntries(keys.map((k) => [k, at(0, k).mse]));
    vals.f0best = V.NAME[V.argmin(m)]; vals.f0mse = GL.fmt(m[V.argmin(m)]);
    fill();
  });
  function fill() {
    document.querySelectorAll("#method-root [data-v]").forEach((el) => { if (vals[el.dataset.v] != null) el.textContent = vals[el.dataset.v]; });
  }
  const v = (k) => `<b data-v="${k}">…</b>`;

  const all = S.donors.flatMap((d) => d.y).concat(S.trY);
  const yDom = [Math.floor(d3.min(all) - 4), Math.ceil(d3.max(all) + 4)];
  let M, BARS;

  function main(st, dur) {
    const [s0, s1] = st.f == null ? [T0, T0] : win(st.f);
    M.L.marks.select(".vg-window").tr(dur).attr("x", M.x(s0 - 0.5)).attr("width", M.x(s1 - 0.5) - M.x(s0 - 0.5)).style("opacity", st.f == null ? 0 : 1);
    M.L.marks.select(".vg-cut").tr(dur).attr("x1", M.x(s0 - 0.5)).attr("x2", M.x(s0 - 0.5)).style("opacity", st.f == null ? 0 : 1);
    M.L.annot.select(".win-label").text(st.f == null ? "" : `Fold ${st.f + 1}: ${wk(s0)}–${s1}`).tr(dur).attr("x", M.x(s0 - 0.5) + 4).style("opacity", st.f == null ? 0 : 1);
    const lines = st.f == null ? [] : keys.map((k) => ({ k, y: at(st.f, k).cf.map((y, t) => (t >= s0 - 1 && t < s1 ? y : null)) }));
    M.L.lines.selectAll("path.est-line").data(lines, (d) => d.k).join("path").attr("class", (d) => "est-line est-" + d.k).attr("d", (d) => M.line(d.y));
    const full = st.winner ? [{ k: winner, y: wfit.cf }] : [];
    M.L.lines.selectAll("path.win-line").data(full).join("path").attr("class", (d) => "win-line est-line est-" + d.k).attr("d", (d) => M.line(d.y));
    M.L.marks.select(".veil").tr(dur).style("opacity", st.winner ? 0 : 0.8);
    M.L.marks.select(".veil-label").tr(dur).style("opacity", st.winner ? 0 : 1);
  }
  function table(upTo) {
    const rows = d3.range(nf).map((f) => {
      const [s0, s1] = win(f);
      const done = f <= upTo && q.res.length >= (f + 1) * keys.length;
      const m = done ? Object.fromEntries(keys.map((k) => [k, at(f, k).mse])) : null;
      const best = m && V.argmin(m);
      return `<tr class="${f === upTo ? "cur" : ""}"><td>${f + 1}</td><td class="l">${s0 + 1}–${s1}</td>${keys.map((k) => `<td class="${best === k ? "best" : ""}">${m ? GL.fmt(m[k], m[k] >= 100 ? 0 : 2) : ""}</td>`).join("")}</tr>`;
    }).join("");
    d3.select("#foldtab").html(`<table class="vg-table"><tr><th>Fold</th><th class="l">Weeks scored</th>${keys.map((k) => `<th><i class="sw est-${k}"></i>${V.NAME[k]}</th>`).join("")}</tr>${rows}</table>`);
  }

  GL.page({
    key: "rolling",
    metrics: [
      { id: "fold", label: "Score window" },
      { id: "best", label: "Lowest average error" },
      { id: "lift", label: "Winner's lift" },
      { id: "true", label: "True lift (simulated)" },
    ],
    init(ctx) {
      V.caption("Simulated weekly sales: the shared dataset, four test geos (averaged) and 14 donors. Every number is computed live in your browser with simplified versions of GeoLift's formulas: GSDID's ridge correction here leaves out GeoLift's donor intercept, so its numbers differ somewhat from a GeoLift fit.");
      M = GL.timeChart("#main", { T, T0, y: yDom, label: "Weekly sales for the test geos with each estimator's held-out prediction" });
      M.L.donors.selectAll("path.donor").data(S.donors).join("path").attr("class", "donor").attr("d", (d) => M.line(d.y)).style("opacity", 0.4);
      M.L.lines.append("path").attr("class", "treated").attr("d", M.line(S.trY));
      M.L.marks.append("rect").attr("class", "vg-window").attr("y", M.m.t).attr("height", M.H - M.m.b - M.m.t).style("opacity", 0);
      M.L.marks.append("line").attr("class", "vg-cut").attr("y1", M.m.t - 8).attr("y2", M.H - M.m.b).style("opacity", 0);
      M.L.marks.append("rect").attr("class", "veil").attr("x", M.xT0 + 1).attr("y", M.m.t).attr("width", M.x(T - 1) + 6 - M.xT0).attr("height", M.H - M.m.b - M.m.t);
      M.L.marks.append("text").attr("class", "note veil-label").attr("x", (M.xT0 + M.x(T - 1)) / 2).attr("y", M.m.t + 18).attr("text-anchor", "middle").text("Never used for selection");
      M.L.annot.append("text").attr("class", "note win-label").attr("y", M.H - M.m.b - 8).style("opacity", 0);
      GL.endLabels(M, [{ key: "t", cls: "treated", text: "Test geos (average)", value: S.trY[T - 1] }]);
      d3.select("#side").html(`${V.legend(keys)}<div id="barfig"></div><div id="foldtab"></div>`);
      BARS = V.estBars("#barfig", { height: 150 });
      ctx.metric("true", GL.fmtPct(S.trueLift));
    },
    steps: [
      {
        title: "Select an estimator",
        body: `<p>Four estimators, one dataset. Select among them by scoring each one's prediction error on held-out outcomes.</p><p>This cannot be done in the post-period: there the gap between actual and predicted <i>is</i> the effect. So every score uses the pre-period only, where the true effect is zero.</p>`,
        show(ctx) {
          V.guard(); fill();
          main({}, ctx.dur(500)); table(-1); BARS.update({}, 0).title("");
          ctx.metric("fold", "–"); ctx.metric("best", "–"); ctx.metric("lift", "–");
        },
      },
      {
        title: `Fold 1: start ${b} weeks early`,
        body: `<p>Move the start date to ${wk(T0 - b)}. Each estimator fits its weights on the weeks before it, then predicts the next ${b} weeks, which are pre-period data.</p><div class="formula">\\[\\text{score} = \\frac{1}{${b}}\\sum_{t \\in \\text{window}} \\left(y_t - \\hat y_t\\right)^2\\]</div><p>On this fold, ${v("f0best")} has the lowest error (${v("f0mse")}).</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await foldDone(0); if (!ok()) return;
          fill(); main({ f: 0 }, ctx.dur(600)); table(0);
          const m = Object.fromEntries(keys.map((k) => [k, at(0, k).mse]));
          BARS.update(m, ctx.dur(600), { cap: capFor(m) }).title("Fold 1 error (mean squared error)");
          ctx.metric("fold", `${wk(T0 - b)}–${T0}`);
        },
      },
      {
        title: "Score the remaining folds",
        body: `<p>Fold 2 scores the ${b} weeks before that, training on fewer weeks, and so on backward. GeoLift's defaults are ${nf} folds of ${b} periods each.</p><p>A fold that would leave no training weeks is dropped. If any fold's fit fails, that estimator scores infinity and is excluded.</p>`,
        async show(ctx, instant) {
          const ok = V.guard(); fill();
          for (let f = instant ? nf - 1 : 1; f < nf; f++) {
            await foldDone(f); if (!ok()) return;
            const [s0, s1] = win(f), m = meanUpTo(f);
            main({ f }, ctx.dur(500)); table(f);
            BARS.update(m, ctx.dur(500), { cap: capFor(m) }).title(`Average error over folds 1–${f + 1}`);
            ctx.metric("fold", `${wk(s0)}–${s1}`);
            if (!instant) await ctx.wait(1400);
          }
        },
      },
      {
        title: "Average and select",
        body: `<p>The score is the average error over the ${nf} folds. ${v("win")} is lowest (${v("winmse")}), then ${v("second")} (${v("secmse")}), then ${v("rest")}.</p><p>Scores are in squared sales units. Compare them across candidates within one run, not across studies.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await q.all(); if (!ok()) return;
          fill(); const m = meanUpTo(nf - 1);
          main({}, ctx.dur(500)); table(nf);
          BARS.update(m, ctx.dur(600), { cap: capFor(m), best: winner }).title(`Average error over ${nf} folds`);
          ctx.metric("fold", "–"); ctx.metric("best", `${V.NAME[winner]} · ${GL.fmt(m[winner])}`, "good");
        },
      },
      {
        title: "Refit the winner",
        body: `<p>The winner is refitted on the full pre-period with the real start date and reported with its usual interval.</p><p>Here ${v("win")} estimates a lift of ${v("winlift")}, ${v("err")} points from the simulated truth of ${GL.fmtPct(S.trueLift)}.</p><p>A lower prediction error is evidence about the point estimate, not about whether the interval is calibrated.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill();
          await q.all(); if (!ok()) return;
          fill(); const m = meanUpTo(nf - 1);
          main({ winner: true }, ctx.dur(600)); table(nf);
          BARS.update(m, 0, { cap: capFor(m), best: winner });
          ctx.metric("best", `${V.NAME[winner]} · ${GL.fmt(m[winner])}`, "good"); ctx.metric("lift", GL.fmtPct(wfit.lift), "good");
        },
      },
    ],
  });
})();
