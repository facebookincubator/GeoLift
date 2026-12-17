/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Fast page changes with real URLs. A click on a link to another page of the site fetches that page,
// swaps its sidebar, article and table of contents in place, runs its scripts and updates the address
// with history.pushState, so Back, Forward, bookmarks and shared links all work as before. Pages are
// prefetched on hover. Anything unexpected falls back to a normal page load. Browsers don't allow
// fetching file:// pages, so opened from disk the site navigates normally.
(function () {
  "use strict";
  if (!/^https?:$/.test(location.protocol) || !window.fetch || !window.DOMParser || !history.pushState) return;

  const pages = new Map();
  const get = (url) => {
    const key = url.split("#")[0];
    if (!pages.has(key)) {
      pages.set(key, fetch(key, { credentials: "same-origin" }).then((r) => {
        if (!r.ok) throw new Error(r.status);
        return r.text();
      }));
      pages.get(key).catch(() => pages.delete(key));
    }
    return pages.get(key);
  };
  // An <a> as a URL; SVG links (the home chart's points) keep href and target as attributes
  const link = (a) => {
    if (!a) return null;
    if (!(a instanceof SVGElement)) return a;
    const u = new URL(a.getAttribute("href"), location.href);
    return { href: u.href, origin: u.origin, pathname: u.pathname, hash: u.hash, target: a.getAttribute("target"), hasAttribute: (n) => a.hasAttribute(n) };
  };
  const isPage = (a) => {
    if (!a || !a.href || a.target || a.hasAttribute("download") || a.origin !== location.origin) return false;
    if (!/(\.html|\/)$/.test(a.pathname)) return false;
    return !(a.pathname === location.pathname && a.hash);   // same-page anchors scroll as usual
  };

  // Listeners that a page's scripts add to document or window are removed when the next page comes in.
  // Ours (and the site script's, which loaded first) are registered before this wrapper is installed.
  const added = [];
  const native = EventTarget.prototype.addEventListener;
  [document, window].forEach((target) => {
    target.addEventListener = function (type, fn, opts) { added.push([target, type, fn, opts]); return native.call(target, type, fn, opts); };
  });
  const on = (target, type, fn, opts) => native.call(target, type, fn, opts);

  const sameScript = (src) => /\/assets\/(app|nav|tex|search-index)\.js(\?|$)/.test(src);
  const run = (src) => new Promise((done) => {
    if (/d3\.min\.js(\?|$)/.test(src) && window.d3) return done();   // D3 loads once
    const s = document.createElement("script");
    s.src = src;
    s.onload = s.onerror = () => { s.remove(); done(); };   // already run; don't pile up tags
    document.body.appendChild(s);
  });

  let busy = 0, shown = location.pathname;   // the page currently displayed
  async function go(url, push) {
    const id = ++busy;
    let html;
    try { html = await get(url); } catch (e) { location.href = url; return; }
    if (id !== busy) return;                                   // a later click won
    const doc = new DOMParser().parseFromString(html, "text/html");
    const layout = doc.querySelector(".layout"), here = document.querySelector(".layout");
    if (!layout || !here) { location.href = url; return; }

    // stylesheets this page needs that aren't loaded yet (page styles are scoped, so old ones can stay)
    const have = new Set(Array.from(document.querySelectorAll('link[rel="stylesheet"]')).map((l) => l.href));
    doc.querySelectorAll('head link[rel="stylesheet"]').forEach((l) => {
      const href = new URL(l.getAttribute("href"), url).href;
      if (!have.has(href)) { const n = document.createElement("link"); n.rel = "stylesheet"; n.href = href; document.head.appendChild(n); }
    });

    if (push) {
      history.replaceState({ y: window.scrollY }, "");
      history.pushState({ y: 0 }, "", url);
    }
    added.splice(0).forEach(([t, type, fn, opts]) => t.removeEventListener(type, fn, opts));
    document.title = doc.title;
    document.body.className = doc.body.className;
    here.replaceWith(document.adoptNode(layout));
    // the top bar stays, so carry over which section it marks
    const marks = new Map(Array.from(doc.querySelectorAll(".top-links a")).map((a) => [a.getAttribute("href"), a]));
    document.querySelectorAll(".top-links a").forEach((a) => {
      const m = marks.get(a.getAttribute("href"));
      a.classList.toggle("on", !!(m && m.classList.contains("on")));
      if (m && m.hasAttribute("aria-current")) a.setAttribute("aria-current", m.getAttribute("aria-current"));
      else a.removeAttribute("aria-current");
    });
    shown = new URL(url).pathname;
    if (window.GeoLiftSite) window.GeoLiftSite.initPage();

    const hash = decodeURIComponent(new URL(url).hash.slice(1));
    const target = hash && document.getElementById(hash);
    if (target) target.scrollIntoView();
    else window.scrollTo(0, push ? 0 : (history.state && history.state.y) || 0);

    const scripts = Array.from(doc.querySelectorAll("body > script[src]"))
      .map((s) => new URL(s.getAttribute("src"), url).href)
      .filter((src) => !sameScript(src));
    for (const src of scripts) {
      if (id !== busy) return;
      await run(src);
    }
  }

  on(document, "click", (e) => {
    if (e.defaultPrevented || e.button || e.metaKey || e.ctrlKey || e.shiftKey || e.altKey) return;
    const a = link(e.target.closest && e.target.closest("a[href]"));
    if (!isPage(a)) return;
    e.preventDefault();
    const box = document.getElementById("search-results");
    if (box) box.hidden = true;
    go(a.href, true);
  });
  const warm = (e) => { const a = link(e.target.closest && e.target.closest("a[href]")); if (isPage(a)) get(a.href); };
  on(document, "mouseover", warm, { passive: true });
  on(document, "touchstart", warm, { passive: true });
  on(document, "focusin", warm);
  on(window, "popstate", () => { if (location.pathname !== shown) go(location.href, false); });   // same-page #anchors: browser handles them
  history.scrollRestoration = "manual";
})();
