/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
(function (G) {
  "use strict";
  const GL = G.GL;
  const maxOf = (ps, k) => Math.max(...ps.map((p) => p[k]));
  // one panel for every model: four test geos above the donors, with bigger seasonal swings
  const shared = () => GL.makePanel({
    seed: 210, lift: 0.06, shiftAt: 33, J: 14,
    treated: (ps, r) => Array.from({ length: 4 }, () => {
      const pick = [0, 1, 2].map(() => Math.floor(r() * ps.length));
      return GL.mix(ps, { [pick[0]]: 0.5, [pick[1]]: 0.3, [pick[2]]: 0.2 }, { mu: maxOf(ps, "mu") + 4 + 4 * r(), a: 0.55 + 0.3 * r(), b: 1.8 * maxOf(ps, "b") });
    }),
  });
  GL.scenarios = { shared, sc: shared, asc: shared, sdid: shared, gsdid: shared };
})(typeof window !== "undefined" ? window : globalThis);
