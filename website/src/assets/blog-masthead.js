/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Blog masthead: the world as a dot map in the Equal Earth projection, where holdout-like regions breathe.
// Each region is born at a random place on land, grows outward dot by dot, brightens and swells to a peak,
// then recedes and dissolves while others rise elsewhere. The land mask is the home page globe's (globe.js):
// LAND lists the land cells of its dot grid as "row:col-col,..." runs. The left side stays dark for the title.
(function () {
  "use strict";
  const LAND = "0:20,23-24,29-30,33,46-62,96-98,110,112-118,129-130;1:19-22,26,29,31-32,34,36-37,47-61,93-94,104-119,122,129;2:6,20,23-27,31-32,34-40,49-61,94,99-100,102-124,126-134;3:2-24,32-33,35-36,39-41,49-59,78-85,93,96-97,100,102-140,142-145;4:2,4-36,41-44,49-56,64,77-84,86-87,90-100,102-145;5:4-32,35-36,40-43,49-53,61-63,75-78,80-144;6:2-31,39-40,51-53,73-78,80-136,138,140-143;7:3-6,13-30,38-41,43,73-77,81-130,132,134,137-138;8:5,16-33,39-45,69,75-77,80-128,136-138;9:16-35,38-46,67,69-70,74,77-127,136-137;10:18-47,67,69-71,73-130,136;11:18-42,44,47,71-128,130;12:20-43,70-86,88-128,130;13:19-42,44,70-75,77-82,86-89,92-127;14:20-41,68-72,76,79-82,89-90,93-125;15:19-39,67-70,74,77,79,82-90,93-120,122-123,129;16:20-39,68-70,77,80,83-91,94-121,124,129;17:21-38,68-74,81,86-120,124,126-128;18:22-37,68-76,86-121,125;19:22,24-36,67-120;20:25-30,37,66-91,93-121;21:24-29,65-84,86-91,95-120;22:25,27-30,65-85,87-95,100-119,121;23:27-29,33-34,38,64-85,87-94,100-106,109-114;24:28-34,40-41,43,65-86,89-94,102-105,111-115;25:30,32-33,64-86,89-92,101-104,110,112-115,121;26:34-36,64-90,102-104,112-116,122;27:35,40-41,64-88,91,102-103,114-115;28:36-37,39-45,66-91,103,112,123;29:39-46,66-90,104,119;30:39-49,75-90,111,113,119;31:38-49,75-89,112,116-119;32:38-51,75-88,113,117-119,122,126;33:37-53,75-87,113-114,117-118,120-121,123-124,126-129;34:38-56,76-87,129-131,133;35:38-55,76-86,117-118,128-130,132;36:39-55,77-87;37:39-54,76-87,91,125-127,130;38:40-54,76-87,91,123-127,130-131;39:41-53,76-85,89-90,122-131;40:42-54,77-85,90-91,121-132;41:42-52,77-85,89-90,118-132;42:42-51,77-85,90,119-134;43:41-50,77-83,118-134;44:42-50,78-83,119-134;45:41-48,78-82,119-123,126-133;46:41-48,79,119-120,129-133;47:40-46,129-132,143;48:41-44,144;49:40-43,131-132,142;50:41-43,142;51:39-42,141;52:40-42;53:40-41,46;54:41-42";
  const cv = document.querySelector(".blog-map");
  if (!cv || !cv.getContext) return;
  // data-fit="texture": the map fills the canvas edge to edge as a background texture (the blog's header band),
  // with no backdrop of its own and no quiet side for a title; the page's CSS sets its strength
  const texture = cv.dataset.fit === "texture";
  const cells = (spec) => {
    const set = new Set();
    spec.split(";").forEach((row) => {
      const [r, runs] = row.split(":");
      runs.split(",").forEach((run) => {
        const [a, b] = run.split("-").map(Number);
        for (let c = a; c <= (isNaN(b) ? a : b); c++) set.add(c + "," + r);
      });
    });
    return set;
  };
  const land = cells(LAND);
  // Equal Earth (Savric, Patterson and Jenny 2018): equal-area, so a uniform hexagonal grid of dots is
  // equally dense at every latitude
  const A1 = 1.340264, A2 = -0.081106, A3 = 0.000893, A4 = 0.003796, M = Math.sqrt(3) / 2, D = Math.PI / 180;
  const ee = (t) => { const t2 = t * t, t6 = t2 * t2 * t2; return [A4 * t6 * t2 * t + A3 * t6 * t + A2 * t2 * t + A1 * t, 9 * A4 * t6 * t2 + 7 * A3 * t6 + 3 * A2 * t2 + A1]; };
  const project = (lat, lon) => { const t = Math.asin(M * Math.sin(lat * D)), [y, dy] = ee(t); return [(2 * Math.sqrt(3) * lon * D * Math.cos(t)) / (3 * dy), y]; };
  const unproject = (x, y) => {
    let t = y / A1;
    for (let i = 0; i < 12; i++) { const [f, dy] = ee(t); t -= (f - y) / dy; }
    const s = Math.sin(t) / M;
    return Math.abs(s) > 1 ? null : [Math.asin(s) / D, (3 * x * ee(t)[1]) / (2 * Math.sqrt(3) * Math.cos(t)) / D];
  };
  const onLand = (lat, lon) => {   // the globe's lattice: row r at latitude 76.1 - 2.41 r, odd rows offset half a column
    const r = Math.round((76.1 - lat) / 2.41), h = (r & 1) / 2;
    return land.has(Math.round((lon + 166.9) / 2.37 - h) + "," + r) || land.has(Math.round((lon + 526.9) / 2.37 - h) + "," + r);
  };
  const LAT_TOP = 80, LAT_BOT = -57, XE = project(0, 180)[0], YT = project(LAT_TOP, 0)[1], YB = project(LAT_BOT, 0)[1];
  // The masthead is dark in both site themes, so the brand gradient uses its lighter dark-mode stops. Unlit
  // land takes the same hues pulled most of the way to a quiet slate; lit dots lighten toward white at a peak.
  const NK = 12, NL = 3, NA = 24, NAL = 12, C0 = [77, 148, 255], C1 = [185, 138, 240], SLATE = [146, 158, 206];
  const mix = (a, b, u) => a.map((v, i) => Math.round(v + u * (b[i] - v)));
  const BASE = [], LIT = [];
  for (let k = 0; k < NK; k++) {
    const c = mix(C0, C1, (k + 0.5) / NK);
    BASE.push(`rgb(${mix(c, SLATE, 0.6)})`);
    for (let l = 0; l < NL; l++) LIT.push(`rgb(${mix(c, [255, 255, 255], 0.09 * l)})`);
  }
  // The land dots and their hex neighbours (two in the row, two above, two below; odd rows sit half a step
  // right), built once in projection units, so a resize only rescales them and the regions carry on.
  const PITCH = 0.0532, dots = [], nb = [], at = new Map();   // the dot spacing: 7.2 px when the map is 733 px wide
  for (let j = 0; j * PITCH * M <= YT - YB; j++) {
    for (let i = 0; i * PITCH <= 2 * XE; i++) {
      const u = (i + (j & 1) / 2) * PITCH - XE, v = YT - j * PITCH * M, ll = unproject(u, v);
      if (!ll || ll[0] > LAT_TOP || ll[0] < LAT_BOT || Math.abs(ll[1]) > 180 || !onLand(ll[0], ll[1])) continue;
      const f = Math.sin(i * 0.23 + Math.sin(j * 0.19) * 1.6) * Math.cos(j * 0.17 - i * 0.06) + 0.35 * Math.sin((i + j) * 0.11), q = (f + 1.35) / 2.7;
      at.set(j * 4096 + i, dots.length);
      dots.push({ i, j, u, v, x: 0, y: 0, r: 0, m: 1, k: Math.min(NK - 1, Math.floor(((u + XE) / (2 * XE)) * NK)), s: 0.23 + 0.1 * q, b: 0.32 + 0.14 * q,
        w: 0.5 + ((i * 7 + j * 13) % 5) * 0.12, ph: (i * 3 + j * 5) % 7, w2: (2 * Math.PI) / (3 + ((i * 37 + j * 53) % 40) / 10), ph2: ((i * 97 + j * 31) % 63) / 10, l: 0.85 + 0.15 * ((i * 29 + j * 47) % 11) / 10 });
    }
  }
  dots.forEach(({ i, j }) => {
    const o = j & 1;
    nb.push([[i - 1, j], [i + 1, j], [i - 1 + o, j - 1], [i + o, j - 1], [i - 1 + o, j + 1], [i + o, j + 1]].map(([a, b]) => at.get(b * 4096 + a)).filter((k) => k !== undefined));
  });
  const NR = 14;   // regions alive at once
  const lit = new Float32Array(dots.length), rim = new Float32Array(dots.length), lift = new Float32Array(dots.length), taken = new Uint8Array(dots.length);
  // seeded, so the masthead opens the same way on every visit (as the globe's turn does)
  let seed = 7;
  const rnd = () => {
    seed = (seed + 0x6d2b79f5) | 0;
    let x = Math.imul(seed ^ (seed >>> 15), 1 | seed);
    x = (x + Math.imul(x ^ (x >>> 7), 61 | x)) ^ x;
    return ((x ^ (x >>> 14)) >>> 0) / 4294967296;
  };
  const still = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  const ctx = cv.getContext("2d"), bg = document.createElement("canvas"), bctx = bg.getContext("2d");
  let W = 0, H = 0, dpr = 1, visible = true, clock = 0, minX = 0, maxX = Infinity, minY = -Infinity, maxY = Infinity, pool = [], recent = [];
  // the backdrop, painted once per size: navy to indigo, a soft glow behind the title, darker at the far left
  const backdrop = () => {
    bctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    if (texture) return;
    let g = bctx.createLinearGradient(0, 0, W, H);
    g.addColorStop(0, "#0a0f1c");
    g.addColorStop(1, "#141a33");
    bctx.fillStyle = g;
    bctx.fillRect(0, 0, W, H);
    bctx.save();
    bctx.translate(W * 0.33, H * 0.42);
    bctx.scale(1, H / W);
    g = bctx.createRadialGradient(0, 0, 0, 0, 0, W * 0.5);
    g.addColorStop(0, "rgba(74,82,204,0.35)");
    g.addColorStop(1, "rgba(74,82,204,0)");
    bctx.fillStyle = g;
    bctx.fillRect(-W, -W, 2 * W, 2 * W);
    bctx.restore();
    g = bctx.createLinearGradient(0, 0, W, 0);
    g.addColorStop(0, "rgba(10,15,28,0.95)");
    g.addColorStop(0.26, "rgba(10,15,28,0.6)");
    g.addColorStop(0.4, "rgba(10,15,28,0)");
    bctx.fillStyle = g;
    bctx.fillRect(0, 0, W, H);
  };
  // A region: a seed dot well inside the land and away from the other regions, grown at random through its
  // neighbours (a dot touching more of the region is likelier to join, so regions come out irregular but
  // compact). The region and a two-dot margin around it are then taken, so two regions never touch.
  // rk orders the dots from the seed outward: they light in that order and go dark in reverse.
  const spawn = (start) => {
    const live = pool.filter(Boolean);
    let s = -1;
    for (let tries = 0; tries < 80 && s < 0; tries++) {   // the spacing relaxes as tries fail, so a slot fills soon
      const k = Math.floor(rnd() * dots.length), d = dots[k], far = PITCH * (10 - 0.08 * tries), clear = (g) => Math.hypot(g.u - d.u, g.v - d.v) > far;
      if (!taken[k] && d.x >= minX && d.x <= maxX && d.y >= minY && d.y <= maxY && (tries > 50 || nb[k].length > 4) && live.every(clear) && recent.every(clear)) s = k;
    }
    if (s < 0) return null;
    const want = 12 + Math.round(36 * Math.pow(rnd(), 1.2)), ids = [s], mine = new Set(ids), edge = nb[s].slice();
    const u = dots[s].u, v = dots[s].v, dist = (k) => Math.hypot(dots[k].u - u, dots[k].v - v);
    while (ids.length < want && edge.length) {
      let e = Math.floor(rnd() * edge.length);
      const e2 = Math.floor(rnd() * edge.length);
      if (rnd() < 0.5 && dist(edge[e2]) < dist(edge[e])) e = e2;   // half the time the nearer of two, so a region does not trail along a coast
      const k = edge[e];
      edge[e] = edge[edge.length - 1];
      edge.pop();
      if (taken[k] || mine.has(k)) continue;
      mine.add(k);
      ids.push(k);
      nb[k].forEach((m) => { if (!taken[m] && !mine.has(m)) edge.push(m); });
    }
    if (ids.length < 8) return null;   // hemmed in, or a small island: the slot tries again next frame
    for (let h = 0; h < 2; h++) [...mine].forEach((k) => nb[k].forEach((m) => mine.add(m)));
    const zone = [...mine], far = Math.max(...ids.map(dist));
    zone.forEach((k) => taken[k]++);
    const rk = ids.map((k, n) => (0.55 * n) / (ids.length - 1) + (0.45 * dist(k)) / far);
    return { u, v, ids, rk, zone, start, dur: 5 + 0.12 * ids.length + 4 * rnd(), amp: 0.85 + 0.15 * rnd() };
  };
  // place the map as large as fits on the right (behind the title on narrow screens); the regions keep going
  const fit = () => {
    dpr = Math.min(1.5, window.devicePixelRatio || 1);   // dots are soft; more resolution only costs paint time
    W = cv.clientWidth; H = cv.clientHeight;
    cv.width = bg.width = Math.round(W * dpr);
    cv.height = bg.height = Math.round(H * dpr);
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    if (!W || !H) return;
    backdrop();
    const narrow = W < 720, pad = Math.max(8, Math.round(H * 0.035)), left = narrow ? W * 0.04 : W * 0.36, right = W - pad * 0.7;
    let s = Math.min((right - left) / (2 * XE), (H - 2 * pad) / (YT - YB)), cx = right - s * XE, cy = H / 2 + (s * (YT + YB)) / 2;
    if (texture) {   // a little wider than the canvas (taller on phones), centred, showing mostly the northern hemisphere
      s = Math.max((1.05 * W) / (2 * XE), (1.1 * H) / (YT - YB));
      cx = W / 2;
      cy = H / 2 + s * YT * 0.55;
    }
    for (const d of dots) {
      d.x = cx + s * d.u;
      d.y = cy - s * d.v;
      d.r = Math.max(0.9, s * PITCH * d.s);   // a floor for phones, where the grid is finer
      d.m = texture ? 0.8 : narrow ? 0.6 : 0.25 + 0.75 * Math.min(1, Math.max(0, (d.x - W * 0.3) / (W * 0.17)));   // quieter under the title
    }
    minX = narrow || texture ? 0 : W * 0.42;
    if (texture) { maxX = W; minY = H * 0.08; maxY = H * 0.92; }   // new regions start where they can be seen
    // the first regions start spread through their lives, so some are rising, some peaking, some fading
    if (!pool.length) for (let c = 0; c < NR; c++) {
      const g = (pool[c] = spawn(0));
      if (g) g.start = clock - g.dur * ((c + 0.2 + 0.6 * rnd()) / NR);
    }
  };
  // each region's life: its reach eases out from the seed and back (rising in 40% of the life, falling in
  // 60%), and the whole region brightens toward the peak. A region that ends is replaced somewhere else.
  const breathe = (t) => {
    lit.fill(0);
    rim.fill(0);
    lift.fill(0);
    for (let c = 0; c < NR; c++) {
      let g = pool[c];
      if (!g || t >= g.start + g.dur) {
        if (g) {
          g.zone.forEach((k) => taken[k]--);
          recent.push(g);
          if (recent.length > 6) recent.shift();
        }
        g = pool[c] = spawn(t + 0.2 + 1.2 * rnd());
        if (!g) continue;
      }
      const p = (t - g.start) / g.dur;
      if (p <= 0) continue;
      const q = p < 0.4 ? p * 1.25 : 0.5 + (p - 0.4) / 1.2, e = Math.sin(Math.PI * q), reach = 1.6 * e, gain = g.amp * (0.65 + 0.35 * e);
      for (let n = 0; n < g.ids.length; n++) {
        const k = g.ids[n];
        let v = (reach - g.rk[n]) / 0.4;
        if (v <= -0.6) continue;
        lift[k] = 0.2 * (v < 0 ? (1 + v / 0.6) ** 2 : Math.max(0, 1 - v));   // the land just ahead of the edge lifts first, like a tide coming in
        if (v <= 0) continue;
        v = v >= 1 ? 1 : v * v * (3 - 2 * v);
        lit[k] = v * gain * (1 - 0.2 * g.rk[n]);   // brightest at the seed
        rim[k] = 4 * v * (1 - v);                  // the moving edge swells most, so growth reads as a wave
      }
    }
  };
  // Dots are grouped by colour (12 steps across the map, 3 lightness levels when lit) and opacity (24 steps
  // for the land, 12 for the lit dots, which are always changing) and each group is filled in one call. Lit
  // dots are drawn over their land dot, a little larger, so a region tints in rather than pops; under a peak
  // lies a faint, tight glow in just two strengths.
  const add = (paths, key, x, y, r) => {
    let p = paths.get(key);
    if (!p) paths.set(key, (p = new Path2D()));
    p.moveTo(x + r, y);
    p.arc(x, y, r, 0, 6.2832);
  };
  const fill = (paths, colours, top, steps) => paths.forEach((p, key) => {
    ctx.globalAlpha = (top * (key % steps)) / (steps - 1);
    ctx.fillStyle = colours[Math.floor(key / steps)];
    ctx.fill(p);
  });
  const draw = () => {
    const t = clock, base = new Map(), halo = new Map(), glow = new Map();
    breathe(t);
    ctx.globalAlpha = 1;
    if (texture) ctx.clearRect(0, 0, W, H);
    else ctx.drawImage(bg, 0, 0, W, H);
    for (let n = 0; n < dots.length; n++) {
      const d = dots[n], a = d.b * d.m * (0.78 + 0.22 * Math.sin(t * d.w + d.ph)) * (1 + lift[n]);
      add(base, d.k * NA + Math.min(NA - 1, Math.round(a * (NA - 1))), d.x, d.y, d.r);
      if (lit[n] < 0.02) continue;
      const v = lit[n] * d.l * (0.85 + 0.15 * Math.sin(t * d.w2 + d.ph2)), r = d.r * (1 + 0.5 * v + 0.35 * rim[n]);
      const l = v > 0.6 ? Math.min(NL - 1, Math.round(((v - 0.6) / 0.25) * (NL - 1))) : 0, h = Math.round(2 * Math.min(1, (v - 0.35) / 0.4) * d.m);
      add(glow, (d.k * NL + l) * NAL + Math.round(Math.min(1, 1.5 * v * d.m) * (NAL - 1)), d.x, d.y, r);
      if (h > 0) add(halo, d.k * NL * 3 + h, d.x, d.y, r * 1.8);   // in the column's unlightened colour
    }
    fill(base, BASE, 1, NA);
    fill(halo, LIT, 0.1, 3);
    fill(glow, LIT, 1, NAL);
    ctx.globalAlpha = 1;
  };
  let last = 0;
  const frame = (now) => {
    if (!cv.isConnected) return;               // the page was left (one-page bundle)
    requestAnimationFrame(frame);
    if (now - last < 33 || !visible || document.hidden) return;   // ~30 fps is plenty for slow breathing
    clock += Math.min(0.1, (now - last) / 1000);   // paused time does not count, so regions resume where they were
    last = now;
    if (cv.clientWidth !== W || cv.clientHeight !== H) fit();
    if (W && H) draw();
  };
  if ("IntersectionObserver" in window) new IntersectionObserver((e) => { visible = e[0].isIntersecting; }).observe(cv);
  fit();
  if (W && H) draw();
  if (!still) requestAnimationFrame(frame);
  else {   // one still frame, redrawn only when the box changes size (window, web fonts, text wrapping)
    const ro = new ResizeObserver(() => {
      if (!cv.isConnected) return ro.disconnect();
      if (cv.clientWidth !== W || cv.clientHeight !== H) { fit(); if (W && H) draw(); }
    });
    ro.observe(cv);
  }
})();
