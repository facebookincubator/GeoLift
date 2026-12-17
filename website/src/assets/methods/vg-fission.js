/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Poisson-fission cross-validation over the four estimators, at GeoLift's defaults (K = 5, seed 0).
(function () {
  const V = GL.vg, S = GL.scenarios.shared(), T = S.T, T0 = S.T0, J = S.J;
  const K = 5, keys = V.EST.map((e) => e.key);
  // weekly orders: a Poisson count around each geo-week of the simulated panel, then split into K piles
  const rng = GL.rng(0);
  const counts = (y) => y.map((mu) => V.poisson(rng, mu));
  const Cd = S.donors.map((d) => ({ name: d.name, y: counts(d.y) })), Ct = S.treated.map((u) => counts(u.y));
  const split = (y) => y.map((c) => { let left = c; const ps = []; for (let k = 0; k < K - 1; k++) { const x = V.binom(rng, left, 1 / (K - k)); ps.push(x); left -= x; } ps.push(left); return ps; });
  const Sd = Cd.map((d) => split(d.y)), St = Ct.map(split);
  const C = V.panel(Cd, Ct, T0, T);
  const held = (k) => Array.from({ length: T }, (_, t) => V.mean(St.map((p) => p[t][k])));

  const jobs = [];
  for (let k = 0; k < K; k++) keys.forEach((key) => jobs.push({ k, key }));
  const q = V.queue(jobs.length, (i) => {
    const { k, key } = jobs[i];
    const minus = (y, p) => y.map((c, t) => c - p[t][k]);
    const P = V.panel(Cd.map((d, j) => ({ name: d.name, y: minus(d.y, Sd[j]) })), Ct.map((y, j) => minus(y, St[j])), T0, T);  // real start date
    const pred = V.fit(P, key).cf.map((x) => x / (K - 1));                                                                 // one pile's scale
    return { k, key, pred, mse: V.mse(held(k), pred, 0, T0) };
  }, V.alive());
  const at = (k, key) => q.res[k * keys.length + keys.indexOf(key)];
  const foldDone = (k) => q.upto((k + 1) * keys.length - 1);
  const meanUpTo = (k) => Object.fromEntries(keys.map((key) => [key, V.mean(d3.range(k + 1).map((g) => at(g, key).mse))]));

  const vals = {};
  let order = null;
  q.all().then(() => {
    const m = meanUpTo(K - 1);
    order = keys.slice().sort((x, y) => m[x] - m[y]);
    const gapPct = (m[order[1]] / m[order[0]] - 1) * 100;
    Object.assign(vals, {
      ranking: order.map((k) => `${V.NAME[k]} (${GL.fmt(m[k])})`).join(", "),
      verdict: gapPct < 5
        ? `${V.NAME[order[0]]} and ${V.NAME[order[1]]} are within ${gapPct.toFixed(1)}% of each other. The split is random, so a gap that small is a tie: re-run with a few seeds before treating either as the winner.`
        : `${V.NAME[order[0]]} is lowest, ${gapPct.toFixed(0)}% below ${V.NAME[order[1]]}.`,
    });
    fill();
  });
  foldDone(0).then(() => {
    const m = Object.fromEntries(keys.map((k) => [k, at(0, k).mse]));
    vals.f0best = V.NAME[V.argmin(m)]; fill();
  });
  function fill() {
    document.querySelectorAll("#method-root [data-v]").forEach((el) => { if (vals[el.dataset.v] != null) el.textContent = vals[el.dataset.v]; });
  }
  const v = (k) => `<b data-v="${k}">…</b>`;

  // one cell to illustrate the split: test geo 1 in the last pre-period week
  const cell = { c: Ct[0][T0 - 1], p: St[0][T0 - 1] };
  const allC = Cd.flatMap((d) => d.y).concat(C.trY);
  const yDom = [Math.floor(d3.min(allC) - 4), Math.ceil(d3.max(allC) + 4)];
  const piece0 = held(0), fifth = C.trY.map((x) => x / K);
  const pDom = [Math.floor(d3.min(piece0.slice(0, T0).concat(fifth.slice(0, T0))) - 3), Math.ceil(d3.max(piece0.slice(0, T0).concat(fifth.slice(0, T0))) + 3)];
  let M1, M2, BARS, PILE;

  function show(which) {
    d3.select("#m1").style("display", which === 1 ? null : "none");
    d3.select("#m2").style("display", which === 2 ? null : "none");
  }
  function pieces(st) {
    const k = st.k;
    M2.L.lines.select("path.treated").attr("d", M2.line(held(k ?? 0).slice(0, T0)));
    M2.L.lines.select("path.ghost").style("opacity", st.preds ? 0 : 1);
    const lines = st.preds ? keys.map((key) => ({ key, y: at(k, key).pred.slice(0, T0) })) : [];
    M2.L.lines.selectAll("path.est-line").data(lines, (d) => d.key).join("path").attr("class", (d) => "est-line est-" + d.key).attr("d", (d) => M2.line(d.y));
    M2.svg.select(".m2-title").text(`Held-out part ${(k ?? 0) + 1}: test-geo average, pre-period weeks`);
  }
  function table(upTo) {
    const rows = d3.range(K).map((k) => {
      const done = k <= upTo && q.res.length >= (k + 1) * keys.length;
      const m = done ? Object.fromEntries(keys.map((key) => [key, at(k, key).mse])) : null;
      const best = m && V.argmin(m);
      return `<tr class="${k === upTo ? "cur" : ""}"><td>${k + 1}</td>${keys.map((key) => `<td class="${best === key ? "best" : ""}">${m ? GL.fmt(m[key]) : ""}</td>`).join("")}</tr>`;
    }).join("");
    d3.select("#foldtab").html(`<table class="vg-table"><tr><th>Held-out part</th>${keys.map((k) => `<th><i class="sw est-${k}"></i>${V.NAME[k]}</th>`).join("")}</tr>${rows}</table>`);
  }
  function pile(on) {
    d3.select("#pilefig").style("display", on ? null : "none");
    d3.select("#barfig").style("display", on ? "none" : null);
    d3.select("#foldtab").style("display", on ? "none" : null);
    d3.select("#side .vg-legend").style("display", on ? "none" : null);
  }

  GL.page({
    key: "fission",
    metrics: [
      { id: "fold", label: "Held-out part" },
      { id: "best", label: "Lowest average error" },
      { id: "n", label: "Pre-period weeks scored" },
    ],
    init(ctx) {
      V.caption("Simulated weekly orders: Poisson counts drawn around the shared dataset, four test geos (averaged) and 14 donors. Every number is computed live in your browser with simplified versions of GeoLift's formulas: GSDID's ridge correction here leaves out GeoLift's donor intercept, so its numbers differ somewhat from a GeoLift fit.");
      d3.select("#main").html('<div id="m1"></div><div id="m2"></div>');
      M1 = GL.timeChart("#m1", { T, T0, y: yDom, label: "Weekly orders for the test geos and donors" });
      M1.L.donors.selectAll("path.donor").data(Cd).join("path").attr("class", "donor").attr("d", (d) => M1.line(d.y)).style("opacity", 0.45);
      M1.L.lines.append("path").attr("class", "treated").attr("d", M1.line(C.trY));
      GL.endLabels(M1, [{ key: "t", cls: "treated", text: "Test geos (average)", value: C.trY[T - 1] }, { key: "d", cls: "muted", text: J + " donor geos", value: d3.min(Cd, (d) => d.y[T - 1]) - 2 }]);
      M2 = GL.timeChart("#m2", { T: T0 + 1, T0, y: pDom, regionLabels: false, label: "One held-out part and each estimator's prediction" });
      M2.svg.append("text").attr("class", "panel-title m2-title").attr("x", M2.m.l).attr("y", 14);
      M2.L.lines.append("path").attr("class", "ghost").attr("d", M2.line(fifth.slice(0, T0)));
      M2.L.lines.append("path").attr("class", "treated");
      d3.select("#side").html(`<div id="pilefig"></div>${V.legend(keys)}<div id="barfig"></div><div id="foldtab"></div>`);
      const W = 760, svg = d3.select("#pilefig").append("svg").attr("viewBox", `0 0 ${W} 120`).attr("class", "chart");
      svg.append("text").attr("class", "panel-title").attr("x", 20).attr("y", 14).text(`One geo-week: ${S.treated[0].name} (a test geo), week ${T0}, ${cell.c} orders split at random into ${K} parts`);
      const x = d3.scaleLinear().domain([0, cell.c]).range([20, W - 20]);
      let acc = 0;
      PILE = svg.append("g").selectAll("g").data(cell.p.map((n, i) => { const d = { n, i, x0: acc }; acc += n; return d; })).join("g");
      PILE.append("rect").attr("class", (d) => "vg-pile p" + d.i).attr("y", 30).attr("height", 34).attr("x", (d) => x(d.x0) + 1).attr("width", (d) => Math.max(0, x(d.x0 + d.n) - x(d.x0) - 2)).attr("rx", 3);
      PILE.append("text").attr("class", "pile-n").attr("y", 52).attr("text-anchor", "middle").attr("x", (d) => (x(d.x0) + x(d.x0 + d.n)) / 2).text((d) => d.n);
      PILE.append("text").attr("class", "pile-k").attr("y", 84).attr("text-anchor", "middle").attr("x", (d) => (x(d.x0) + x(d.x0 + d.n)) / 2).text((d) => "part " + (d.i + 1));
      svg.append("text").attr("class", "note").attr("x", 20).attr("y", 110).text(`Each part's expected size is ${(cell.c / K).toFixed(1)}; together they add back to ${cell.c}.`);
      BARS = V.estBars("#barfig", { height: 150 });
      ctx.metric("n", String(T0));
    },
    steps: [
      {
        title: "Poisson counts",
        body: `<p>Let the outcome be weekly orders, a count. Each geo-week's orders are a Poisson draw with the simulated sales as mean.</p><p>Rolling origin holds out <i>time</i>, so it shortens the training window. Poisson fission holds out <i>noise</i> instead, and every pre-period week is used both to train and to score.</p>`,
        show(ctx) {
          V.guard(); fill(); show(1); pile(false); table(-1); BARS.update({}, 0).title("");
          d3.select("#side").style("opacity", 0.35);
          ctx.metric("fold", "–"); ctx.metric("best", "–");
        },
      },
      {
        title: `Split each count into ${K}`,
        body: `<p>Assign each order to one of ${K} parts at random, with equal probability. For Poisson counts this is exact: the parts are <b>independent</b> Poisson counts, each with a fifth of the mean (Leiner, Duan, Wasserman &amp; Ramdas 2023).</p><div class="formula">\\[\\left(Y^{(1)}, \\ldots, Y^{(${K})}\\right) \\mid Y \\sim \\operatorname{Multinomial}\\left(Y;\\ \\tfrac{1}{${K}}, \\ldots, \\tfrac{1}{${K}}\\right)\\]\\[\\Rightarrow\\ Y^{(k)} \\sim \\operatorname{Poisson}(\\mu / ${K})\\ \\text{independently}\\]</div><p>So each part has independent noise around the same mean. The dashed line is the full test-geo average divided by ${K}.</p>`,
        show(ctx) {
          V.guard(); fill(); show(2); pile(true); pieces({ k: 0 });
          d3.select("#side").style("opacity", 1);
          ctx.metric("fold", "–");
        },
      },
      {
        title: "Score the held-out part",
        body: `<p>Fold 1 holds out part 1. Each estimator is fitted on the sum of the other four parts (\\(Y - Y^{(1)}\\)), with the real start date, and its counterfactual is divided by ${K - 1} to match one part's scale.</p><div class="formula">\\[\\text{score} = \\frac{1}{T_0}\\sum_{t \\lt T_0} \\left(\\bar Y^{(1)}_{\\mathrm{tr},t} - \\frac{\\hat Y_t}{${K - 1}}\\right)^2\\]</div><p>On this fold, ${v("f0best")} has the lowest error.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill(); show(2); pile(false);
          d3.select("#side").style("opacity", 1);
          await foldDone(0); if (!ok()) return;
          fill(); pieces({ k: 0, preds: true }); table(0);
          const m = Object.fromEntries(keys.map((k) => [k, at(0, k).mse]));
          BARS.update(m, ctx.dur(600)).title("Part 1 error (mean squared error)");
          ctx.metric("fold", `1 of ${K}`);
        },
      },
      {
        title: `All ${K} folds`,
        body: `<p>Each part is held out once. The score is the average error over the ${K} folds.</p><p>The training and held-out parts have proportional means but independent noise, so an estimator that overfits pre-period noise gains nothing.</p>`,
        async show(ctx, instant) {
          const ok = V.guard(); fill(); show(2); pile(false);
          d3.select("#side").style("opacity", 1);
          for (let k = instant ? K - 1 : 1; k < K; k++) {
            await foldDone(k); if (!ok()) return;
            pieces({ k, preds: true }); table(k);
            BARS.update(meanUpTo(k), ctx.dur(500)).title(`Average error over parts 1–${k + 1}`);
            ctx.metric("fold", `${k + 1} of ${K}`);
            if (!instant) await ctx.wait(1300);
          }
        },
      },
      {
        title: "Interpret the scores",
        body: `<p>Average error: ${v("ranking")}.</p><p>${v("verdict")}</p><p>Real outcomes are often overdispersed: shocks that move a geo's whole count are shared by every part, so fission counts them as signal. Here the simulated panel's weekly noise is of this kind. Use fission scores to rank candidates on one study, and cross-check with rolling origin when counts are very noisy.</p>`,
        async show(ctx) {
          const ok = V.guard(); fill(); show(2); pile(false);
          d3.select("#side").style("opacity", 1);
          await q.all(); if (!ok()) return;
          fill(); const m = meanUpTo(K - 1);
          pieces({ k: K - 1, preds: true }); table(K);
          BARS.update(m, ctx.dur(600), { best: order[0] }).title(`Average error over ${K} parts`);
          ctx.metric("fold", "–"); ctx.metric("best", `${V.NAME[order[0]]} · ${GL.fmt(m[order[0]])}`, "good");
        },
      },
    ],
  });
})();
