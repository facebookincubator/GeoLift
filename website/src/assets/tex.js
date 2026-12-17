/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// LaTeX to MathML for the formulas on this site, rendered natively by the browser (no fonts or
// libraries). Covers the subset the docs use: sub/superscripts, \frac, \sqrt, sums, accents
// (\hat, \bar, \tilde), Greek letters, \mathrm/\operatorname/\text, \left...\right, spacing and
// common operators. Write \( ... \) for inline maths and \[ ... \] for a displayed equation.
(function (G) {
  "use strict";
  const GREEK = { alpha: "α", beta: "β", gamma: "γ", delta: "δ", epsilon: "ϵ", varepsilon: "ε", zeta: "ζ", eta: "η", theta: "θ", iota: "ι",
    kappa: "κ", lambda: "λ", mu: "μ", nu: "ν", xi: "ξ", pi: "π", rho: "ρ", sigma: "σ", tau: "τ", upsilon: "υ", phi: "ϕ", varphi: "φ",
    chi: "χ", psi: "ψ", omega: "ω", Gamma: "Γ", Delta: "Δ", Theta: "Θ", Lambda: "Λ", Xi: "Ξ", Pi: "Π", Sigma: "Σ", Phi: "Φ", Psi: "Ψ", Omega: "Ω" };
  const OPS = { cdot: "⋅", times: "×", pm: "±", mp: "∓", le: "≤", leq: "≤", ge: "≥", geq: "≥", ne: "≠", neq: "≠", approx: "≈", sim: "∼",
    to: "→", rightarrow: "→", Rightarrow: "⇒", in: "∈", mid: "∣", ldots: "…", dots: "…", cdots: "⋯", propto: "∝", lt: "<", gt: ">",
    lVert: "‖", rVert: "‖", vert: "|", setminus: "∖", cup: "∪", cap: "∩", forall: "∀", lbrace: "{", rbrace: "}", colon: ":", ast: "∗",
    notin: "∉", ni: "∋", subset: "⊂", subseteq: "⊆", equiv: "≡", ll: "≪", gg: "≫", exists: "∃", leftarrow: "←", mapsto: "↦" };
  const IDENT = { infty: "∞", ell: "ℓ", partial: "∂", nabla: "∇", top: "⊤" };
  const BIG = { sum: "∑", prod: "∏", int: "∫" };
  const FUNCS = new Set(["log", "exp", "ln", "arg", "det"]);
  const LIMITS = new Set(["min", "max", "argmin", "argmax", "lim", "sup", "inf"]);   // subscripts go underneath in display
  const ACCENT = { hat: "ˆ", widehat: "ˆ", bar: "¯", overline: "¯", tilde: "~", widetilde: "~", dot: "˙", vec: "→" };
  const COMBINING = { hat: "\u0302", widehat: "\u0302", bar: "\u0304", overline: "\u0304", tilde: "\u0303", widetilde: "\u0303", dot: "\u0307", vec: "\u20D7" };
  // Mathematical Italic code points (U+1D434...), as an italic <mi> would display
  const italic = (c) => {
    const k = c.codePointAt(0);
    if (c === "h") return "\u210E";
    if (k >= 65 && k <= 90) return String.fromCodePoint(0x1d434 + k - 65);
    if (k >= 97 && k <= 122) return String.fromCodePoint(0x1d44e + k - 97);
    if (k >= 0x3b1 && k <= 0x3c9) return String.fromCodePoint(0x1d6fc + k - 0x3b1);
    return c;
  };
  // Mathematical Script capitals (U+1D49C...), since browsers ignore mathvariant="script"
  const SCRIPT_GAPS = { B: "ℬ", E: "ℰ", F: "ℱ", H: "ℋ", I: "ℐ", L: "ℒ", M: "ℳ", R: "ℛ" };
  const script = (c) => SCRIPT_GAPS[c] || (/[A-Z]/.test(c) ? String.fromCodePoint(0x1d49c + c.charCodeAt(0) - 65) : c);
  const SPACE = { ",": "0.1667em", ":": "0.2222em", ";": "0.2778em", " ": "0.25em", quad: "1em", qquad: "2em", "!": "-0.1667em" };
  const SYMBOL = { "{": "{", "}": "}", "|": "‖", "%": "%", "#": "#", "&": "&", _: "_", $: "$" };
  const VARIANT = { mathrm: "normal", textrm: "normal", operatorname: "normal", mathbf: "bold", mathit: "italic", mathcal: "script", mathbb: "double-struck" };

  const esc = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
  const mo = (c, attrs = "") => `<mo${attrs}>${esc(c)}</mo>`;
  const mi = (c, attrs = "") => `<mi${attrs}>${esc(c)}</mi>`;

  function toMathML(tex, display) {
    let i = 0, sign = false;
    const s = tex;
    const ws = () => { while (i < s.length && /\s/.test(s[i])) i++; };
    const cmdName = () => {          // after a backslash: a run of letters, or one other character
      if (/[A-Za-z]/.test(s[i] || "")) { const m = /^[A-Za-z]+/.exec(s.slice(i))[0]; i += m.length; return m; }
      return s[i++];
    };
    const rawGroup = () => {          // the literal text of the next {...}
      ws();
      if (s[i] !== "{") return s[i++] || "";
      let depth = 0, start = ++i;
      for (; i < s.length; i++) { if (s[i] === "{") depth++; else if (s[i] === "}") { if (depth === 0) break; depth--; } }
      return s.slice(start, i++);
    };
    const delim = () => {             // a delimiter after \left, \right or \big
      ws();
      if (s[i] === "\\") { i++; const c = cmdName(); return SYMBOL[c] || OPS[c] || ""; }
      const c = s[i++];
      return c === "." ? "" : c;
    };

    // one argument: a {group} or a single token
    function arg() {
      ws();
      if (s[i] === "{") { i++; const inner = expr("}"); i++; return row(inner); }
      if (/\d/.test(s[i] || "")) return `<mn>${s[i++]}</mn>`;
      return atom().xml;
    }
    const row = (parts) => (parts.length === 1 ? parts[0] : `<mrow>${parts.join("")}</mrow>`);

    // one atom, before any sub/superscripts; kind "big" sets limits under and over
    function atom() {
      ws();
      const c = s[i];
      if (c === "{") { i++; const inner = expr("}"); i++; return { xml: row(inner) }; }
      if (c === "\\") {
        i++;
        const name = cmdName();
        if (GREEK[name]) return { xml: mi(GREEK[name], /^[A-Z]/.test(name) ? ' mathvariant="normal"' : "") };
        if (OPS[name]) return { xml: mo(OPS[name], "‖|".includes(OPS[name]) ? ' stretchy="false"' : "") };   // only \left/\right stretch
        if (IDENT[name]) return { xml: mi(IDENT[name]) };
        if (BIG[name]) return { xml: mo(BIG[name], ' largeop="true" movablelimits="true"'), kind: "big" };
        if (FUNCS.has(name)) return { xml: `<mi>${name}</mi>`, kind: "func" };
        if (LIMITS.has(name)) return { xml: `<mo movablelimits="true" form="prefix" lspace="0" rspace="0.1667em">${name.replace(/^arg(min|max)$/, "arg $1")}</mo>`, kind: "big" };
        if (SPACE[name]) return { xml: `<mspace width="${SPACE[name]}"/>` };
        if (SYMBOL[name]) return { xml: mo(SYMBOL[name], "{}‖".includes(SYMBOL[name]) ? ' stretchy="false"' : "") };
        if (name === "frac" || name === "dfrac" || name === "tfrac") {
          const a = arg(), b = arg();
          const f = `<mfrac>${a}${b}</mfrac>`;
          return { xml: name === "dfrac" ? `<mstyle displaystyle="true">${f}</mstyle>` : name === "tfrac" ? `<mstyle displaystyle="false">${f}</mstyle>` : f };
        }
        if (name === "sqrt") {
          ws();
          if (s[i] === "[") { const end = s.indexOf("]", i); const n = toInner(s.slice(i + 1, end)); i = end + 1; return { xml: `<mroot>${arg()}${n}</mroot>` }; }
          return { xml: `<msqrt>${arg()}</msqrt>` };
        }
        if (ACCENT[name]) {
          const base = arg(), one = /^<mi>(.)<\/mi>$/u.exec(base);
          // one letter: the italic maths letter plus a combining accent, which fonts position reliably
          if (one && COMBINING[name]) return { xml: `<mi mathvariant="normal">${italic(one[1])}${COMBINING[name]}</mi>` };
          return { xml: `<mover accent="true">${base}${mo(ACCENT[name], ' stretchy="false"')}</mover>` };
        }
        if (VARIANT[name]) {
          const raw = rawGroup();
          if (/^[A-Za-z0-9 ]+$/.test(raw)) {
            const v = VARIANT[name];
            const word = raw.replace(/ /g, "");
            if (v === "script") return { xml: mi([...word].map(script).join(""), ' mathvariant="normal"') };
            return { xml: `<mi${v === "italic" && word.length > 1 ? ' mathvariant="italic"' : v === "italic" ? "" : ` mathvariant="${v}"`}>${esc(word)}</mi>`, kind: name === "operatorname" ? "func" : "" };
          }
          return { xml: toInner(raw) };
        }
        if (name === "text" || name === "textup" || name === "mbox") {
          const raw = rawGroup().replace(/^ | $/g, " ");
          return { xml: `<mtext>${esc(raw)}</mtext>` };
        }
        if (name === "left") {
          const l = delim();
          const inner = expr("\\right");
          i += "\\right".length;
          const r = delim();
          return { xml: `<mrow>${l ? mo(l, ' fence="true" stretchy="true"') : ""}${inner.join("")}${r ? mo(r, ' fence="true" stretchy="true"') : ""}</mrow>` };
        }
        if (/^(big|Big|bigg|Bigg)[lr]?$/.test(name)) return { xml: mo(delim(), ' stretchy="false"') };
        if (typeof console !== "undefined") console.warn("tex: unknown command \\" + name);
        return { xml: `<mtext>\\${esc(name)}</mtext>` };
      }
      const num = /^(\d+(\.\d+)?|\.\d+)/.exec(s.slice(i));
      if (num) { i += num[0].length; return { xml: `<mn>${num[0]}</mn>` }; }
      i++;
      if (/[A-Za-z]/.test(c) || /\p{L}/u.test(c)) return { xml: mi(c) };
      if (c === "-" || c === "+") return { xml: mo(c === "-" ? "−" : "+", sign ? ' form="prefix"' : "") };
      if ("()[]|".includes(c)) return { xml: mo(c, ' stretchy="false"') };
      if (c === "'") return { xml: mo("′") };
      if (c === "~") return { xml: `<mspace width="0.25em"/>` };
      return { xml: mo(c) };
    }

    // atoms with their scripts, until `stop` (a closing brace or \right) or the end
    function expr(stop) {
      const out = [];
      for (;;) {
        ws();
        if (i >= s.length) break;
        if (stop === "}" && s[i] === "}") break;
        if (stop === "\\right" && s.startsWith("\\right", i)) break;
        const prev = out.filter((x) => !x.startsWith("<mspace")).pop() || "";   // spacing does not count
        sign = !prev || (/^<mo[ >]/.test(prev) && !/>[)\]}|‖]<\/mo>$/.test(prev));
        const a = atom();
        let sub = null, sup = null;
        for (;;) {
          ws();
          if (s[i] === "_" && sub === null) { i++; sub = arg(); }
          else if (s[i] === "^" && sup === null) { i++; sup = arg(); }
          else if (s[i] === "'" && sup === null) { i++; sup = mo("′"); }
          else break;
        }
        const big = a.kind === "big";
        if (sub !== null && sup !== null) out.push(big ? `<munderover>${a.xml}${sub}${sup}</munderover>` : `<msubsup>${a.xml}${sub}${sup}</msubsup>`);
        else if (sub !== null) out.push(big ? `<munder>${a.xml}${sub}</munder>` : `<msub>${a.xml}${sub}</msub>`);
        else if (sup !== null) out.push(big ? `<mover>${a.xml}${sup}</mover>` : `<msup>${a.xml}${sup}</msup>`);
        else out.push(a.xml);
        if (a.kind === "func") out.push("<mo>&#x2061;</mo>");
      }
      return out;
    }
    function toInner(t) { return toMathML(t, null); }

    const body = row(expr(null));
    return display === null ? body : `<math${display ? ' display="block"' : ""}>${body}</math>`;
  }

  // Replace \( ... \) and \[ ... \] in the text of `root` with MathML. Code, scripts and charts are left alone.
  const DELIM = /\\\(([\s\S]+?)\\\)|\\\[([\s\S]+?)\\\]/g;
  const SKIP = new Set(["SCRIPT", "STYLE", "PRE", "CODE", "TEXTAREA", "MATH", "SVG"]);
  function render(root) {
    if (!root || typeof document === "undefined") return;
    const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
      acceptNode(n) {
        if (n.data.indexOf("\\(") < 0 && n.data.indexOf("\\[") < 0) return NodeFilter.FILTER_REJECT;
        for (let p = n.parentNode; p && p !== root.parentNode; p = p.parentNode) if (p.tagName && SKIP.has(p.tagName.toUpperCase())) return NodeFilter.FILTER_REJECT;
        return NodeFilter.FILTER_ACCEPT;
      },
    });
    const nodes = [];
    while (walker.nextNode()) nodes.push(walker.currentNode);
    nodes.forEach((n) => {
      const tpl = document.createElement("template");
      let last = 0, html = "";
      n.data.replace(DELIM, (m, inl, disp, at) => {
        html += esc(n.data.slice(last, at)) + toMathML(inl != null ? inl : disp, disp != null);
        last = at + m.length;
        return m;
      });
      tpl.innerHTML = html + esc(n.data.slice(last));
      n.parentNode.replaceChild(tpl.content, n);
    });
  }

  G.XTex = { toMathML, render };
})(typeof window !== "undefined" ? window : globalThis);
