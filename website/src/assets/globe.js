/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Homepage globe: the world as a dot map on a slowly turning, tilted sphere, behind the hero text.
// LAND lists the land cells of the dot grid as "row:col-col,..." runs.
(function () {
  "use strict";
  const LAND = "0:20,23-24,29-30,33,46-62,96-98,110,112-118,129-130;1:19-22,26,29,31-32,34,36-37,47-61,93-94,104-119,122,129;2:6,20,23-27,31-32,34-40,49-61,94,99-100,102-124,126-134;3:2-24,32-33,35-36,39-41,49-59,78-85,93,96-97,100,102-140,142-145;4:2,4-36,41-44,49-56,64,77-84,86-87,90-100,102-145;5:4-32,35-36,40-43,49-53,61-63,75-78,80-144;6:2-31,39-40,51-53,73-78,80-136,138,140-143;7:3-6,13-30,38-41,43,73-77,81-130,132,134,137-138;8:5,16-33,39-45,69,75-77,80-128,136-138;9:16-35,38-46,67,69-70,74,77-127,136-137;10:18-47,67,69-71,73-130,136;11:18-42,44,47,71-128,130;12:20-43,70-86,88-128,130;13:19-42,44,70-75,77-82,86-89,92-127;14:20-41,68-72,76,79-82,89-90,93-125;15:19-39,67-70,74,77,79,82-90,93-120,122-123,129;16:20-39,68-70,77,80,83-91,94-121,124,129;17:21-38,68-74,81,86-120,124,126-128;18:22-37,68-76,86-121,125;19:22,24-36,67-120;20:25-30,37,66-91,93-121;21:24-29,65-84,86-91,95-120;22:25,27-30,65-85,87-95,100-119,121;23:27-29,33-34,38,64-85,87-94,100-106,109-114;24:28-34,40-41,43,65-86,89-94,102-105,111-115;25:30,32-33,64-86,89-92,101-104,110,112-115,121;26:34-36,64-90,102-104,112-116,122;27:35,40-41,64-88,91,102-103,114-115;28:36-37,39-45,66-91,103,112,123;29:39-46,66-90,104,119;30:39-49,75-90,111,113,119;31:38-49,75-89,112,116-119;32:38-51,75-88,113,117-119,122,126;33:37-53,75-87,113-114,117-118,120-121,123-124,126-129;34:38-56,76-87,129-131,133;35:38-55,76-86,117-118,128-130,132;36:39-55,77-87;37:39-54,76-87,91,125-127,130;38:40-54,76-87,91,123-127,130-131;39:41-53,76-85,89-90,122-131;40:42-54,77-85,90-91,121-132;41:42-52,77-85,89-90,118-132;42:42-51,77-85,90,119-134;43:41-50,77-83,118-134;44:42-50,78-83,119-134;45:41-48,78-82,119-123,126-133;46:41-48,79,119-120,129-133;47:40-46,129-132,143;48:41-44,144;49:40-43,131-132,142;50:41-43,142;51:39-42,141;52:40-42;53:40-41,46;54:41-42";
  const US = "2:6;3:2-11;4:2,4-12;5:4-11;6:2-12;7:3-6,14;8:5;12:20-35,42;13:19-35,39-42;14:20-36,38-41;15:19-39;16:20-39;17:21-38;18:22-37;19:27-36;20:30,37";   // the United States' cells, drawn at full strength
  const cv = document.querySelector(".hero-globe");
  if (!cv || !cv.getContext) return;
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
  const land = cells(LAND), usa = cells(US);
  // Hawaii (Kauai, Oahu, Maui, the Big Island): too small for the source map's dot grid, added by hand
  ["3,22", "3,23", "4,23", "5,24"].forEach((k) => { land.add(k); usa.add(k); });
  // the dot lattice: rows of latitude, columns thinned toward the poles
  const pts = [];
  for (let r = -6; r <= 69; r++) {
    const lat = 76.1 - 2.41 * r;
    if (Math.abs(lat) > 89) continue;
    const cl = Math.cos((lat * Math.PI) / 180);
    for (let c = -2; c < 152; c++) {
      if (Math.floor((c + 1) * cl) === Math.floor(c * cl)) continue;
      const lon = 2.37 * (c + (r % 2) / 2) - 166.9, isLand = land.has(c + "," + r), isUS = usa.has(c + "," + r);
      const f = Math.sin(c * 0.23 + Math.sin(r * 0.19) * 1.6) * Math.cos(r * 0.17 - c * 0.06) + 0.35 * Math.sin((c + r) * 0.11);
      pts.push({ la: (lat * Math.PI) / 180, lo: (lon * Math.PI) / 180, land: isLand, us: isUS,
        pulse: { w: (2 * Math.PI) / (4 + ((c * 37 + r * 53) % 60) / 10), ph: ((c * 97 + r * 31) % 63) / 10 }, s: isLand ? 2.3 + (1.5 * (f + 1)) / 2 : 1.15, ph: (c * 3 + r * 5) % 7, w: 0.5 + ((c * 7 + r * 13) % 5) * 0.12 });
    }
  }
  const TILT = 0.3, ct = Math.cos(TILT), st = Math.sin(TILT);
  // the turn starts with the United States on the left of the globe, facing the reader, then rotates across
  const still = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  const ctx = cv.getContext("2d");
  let size = 0, dpr = 1, visible = true;
  const fit = () => {
    dpr = Math.min(1.5, window.devicePixelRatio || 1);   // dots are soft; more resolution only costs paint time
    size = cv.clientWidth;
    cv.width = cv.height = Math.round(size * dpr);
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  };
  // brand gradient across the globe, left to right (lighter stops in dark mode)
  const stops = () => (document.documentElement.classList.contains("dark") ? [[77, 148, 255], [185, 138, 240]] : [[0, 100, 224], [131, 58, 180]]);
  const t0 = performance.now();
  // Dots are grouped by colour (12 steps across the globe) and opacity (12 steps) and each group is
  // filled in one call: about 100 fills a frame instead of one per dot.
  const NK = 12, NA = 24;
  const draw = (now) => {
    const t = (now - t0) / 1000, rot = still ? 0 : t * 0.1, R = size * 0.46, C = size / 2, [c0, c1] = stops(), sc = size / 760;
    const dim = 0.5;   // the rest of the world at half brightness
    const paths = new Map();
    ctx.clearRect(0, 0, size, size);
    for (const p of pts) {
      const lo = p.lo + rot + 1.0, cla = Math.cos(p.la);
      const x = cla * Math.sin(lo), y0 = Math.sin(p.la), z0 = cla * Math.cos(lo);
      const y = y0 * ct - z0 * st, z = y0 * st + z0 * ct;
      const sx = C + x * R, sy = C - y * R, k = Math.min(1, Math.max(0, (sx - (C - R)) / (2 * R)));
      let a, rad;
      if (z < 0) { if (!p.land) continue; a = 0.08 * (1 + z) * dim; rad = p.s * 0.55 * sc; }
      else if (p.us) {   // the US: each dot rises from the rest-of-world level to 75% and back on its own 4-10 s rhythm
        const k = 0.5 + 0.5 * Math.sin(t * p.pulse.w + p.pulse.ph), rest = (0.45 + 0.55 * z) * dim;
        a = rest + (0.75 - rest) * k * k; rad = p.s * (0.6 + 0.4 * z) * (0.9 + 0.2 * k) * sc;
      }
      else { a = (p.land ? 0.45 + 0.55 * z : 0.16 + 0.2 * z) * (0.78 + 0.22 * Math.sin(t * p.w + p.ph)) * dim; rad = p.s * (0.6 + 0.4 * z) * sc; }
      const key = Math.min(NK - 1, Math.floor(k * NK)) * NA + Math.min(NA - 1, Math.round(a * (NA - 1)));
      let path = paths.get(key);
      if (!path) paths.set(key, (path = new Path2D()));
      path.moveTo(sx + rad, sy);
      path.arc(sx, sy, rad, 0, 6.2832);
    }
    paths.forEach((path, key) => {
      const k = (Math.floor(key / NA) + 0.5) / NK;
      ctx.globalAlpha = (key % NA) / (NA - 1);
      ctx.fillStyle = `rgb(${Math.round(c0[0] + k * (c1[0] - c0[0]))},${Math.round(c0[1] + k * (c1[1] - c0[1]))},${Math.round(c0[2] + k * (c1[2] - c0[2]))})`;
      ctx.fill(path);
    });
    ctx.globalAlpha = 1;
  };
  let last = 0;
  const frame = (now) => {
    if (!cv.isConnected) return;               // the page was left (one-page bundle)
    if (!still) requestAnimationFrame(frame);
    if (now - last < 33 || !visible || document.hidden) return;   // ~30 fps is plenty for a slow turn
    last = now;
    if (cv.clientWidth !== size) fit();
    draw(now);
  };
  if ("IntersectionObserver" in window) new IntersectionObserver((e) => { visible = e[0].isIntersecting; }).observe(cv);
  fit();
  draw(performance.now());
  if (!still) requestAnimationFrame(frame);
})();
