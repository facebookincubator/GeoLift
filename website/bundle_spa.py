#!/usr/bin/env python3
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Bundle the built docs site into one index.html that navigates in place.

    python3 bundle_spa.py [--history] SITE_DIR OUT.html

gate.py encrypts this bundle, so one password unlocks every page, script and the search index.

- Every page becomes a <template>; a router swaps the content of #xl-root only, never <body>.
- Internal links (slug.html, slug.html#anchor, #anchor) lose their href and get data-route; a capture-phase
  click/Enter handler navigates.
- Each page's own scripts (assets/...) are defined up front as functions inside the document's own inline
  scripts and called in order after the swap; D3 only once. Nothing is injected at runtime. The site's app.js
  re-runs after every swap with the previous run's document/window listeners removed. External links keep
  their href.
- Stylesheets used by any page are inlined once in <head> (the animation styles are scoped).
"""

import base64
import html
import re
import sys
import urllib.parse
from pathlib import Path

CSS_URL = re.compile(r'url\("([^":)]+\.(?:woff2|svg|png))"\)')
FONT_MIME = {".woff2": "font/woff2", ".svg": "image/svg+xml", ".png": "image/png"}
CSS = re.compile(r'<link rel="stylesheet" href="(assets/[^"?]+)(?:\?v=[^"]*)?">')
JS = re.compile(r'<script src="(assets/[^"?]+)(?:\?v=[^"]*)?"></script>')


def css_inline(site: Path, rel: str) -> str:
    """A stylesheet's text with its relative url("...") files (the fonts) inlined as data URIs."""
    path = site / rel

    def uri(m: re.Match[str]) -> str:
        f = path.parent / m.group(1)
        return f'url("data:{FONT_MIME[f.suffix]};base64,{base64.b64encode(f.read_bytes()).decode()}")'

    return CSS_URL.sub(uri, path.read_text(encoding="utf-8"))


def data_uri(site: Path, rel: str) -> str:
    p = site / rel
    if p.suffix == ".svg":
        return "data:image/svg+xml," + urllib.parse.quote(p.read_text(encoding="utf-8"))
    return "data:image/png;base64," + base64.b64encode(p.read_bytes()).decode()


def find(pattern: str, text: str, flags: int = 0) -> re.Match[str]:
    """re.search that must match: the built pages always have these elements."""
    m = re.search(pattern, text, flags)
    if m is None:
        raise SystemExit(f"no match for {pattern!r}")
    return m


def esc(code: str) -> str:
    return code.replace("</script", "<\\/script")


ROUTER = r"""
(function () {
  var ROOT = document.getElementById("xl-root");
  var T = {};
  document.querySelectorAll("template[data-slug]").forEach(function (t) { T[t.dataset.slug] = t; });
  var SRC = window.__XL_SRC;
  var LINK = /^([a-z0-9-]+)\.html(?:#(.*))?$/;
  // Real page URLs (slug.html) with history; off where the page can't change its URL
  var HISTORY = __HISTORY__;
  function hrefFor(slug, frag) { return (slug === "index" ? "./" : slug + ".html") + (frag ? "#" + frag : ""); }
  function fromLocation() {
    var m = /\/([a-z0-9-]+)(?:\.html)?\/?$/.exec(location.pathname);
    return [m && T[m[1]] ? m[1] : "index", location.hash.slice(1)];
  }

  // listeners added to document/window by page code are removed before the next page runs
  var added = [];
  [document, window].forEach(function (target) {
    var orig = target.addEventListener.bind(target);
    target.addEventListener = function (type, fn, opts) { added.push([target, type, fn, opts]); orig(type, fn, opts); };
  });

  function runSource(rel) {
    if (rel.indexOf("d3.min.js") >= 0 && window.d3) return;   // load D3 once
    try { if (SRC[rel]) SRC[rel].call(window); }
    catch (e) { if (window.console) console.error("page script " + rel + ": " + e); }
  }

  function linkify(root) {
    if (!root || !root.querySelectorAll) return;
    Array.prototype.slice.call(root.querySelectorAll("a[href]")).forEach(function (a) {
      var h = a.getAttribute("href"), m = LINK.exec(h), r = null;
      if (h.indexOf("#/") === 0) r = h;
      else if (m && T[m[1]]) r = "#/" + m[1] + (m[2] ? "/" + m[2] : "");
      else if (h.charAt(0) === "#") r = h;
      if (!r) return;
      a.setAttribute("data-route", r); a.removeAttribute("href");
      a.setAttribute("role", "link"); a.setAttribute("tabindex", "0");
    });
  }
  new MutationObserver(function (ms) {   // links written later (search results)
    ms.forEach(function (m) { m.addedNodes.forEach(function (n) { if (n.nodeType === 1) linkify(n.parentNode); }); });
  }).observe(ROOT, { childList: true, subtree: true });

  var current = null;
  function show(slug, frag) {
    var t = T[slug] || T.index;
    if (current !== t.dataset.slug) {
      current = t.dataset.slug;
      added.splice(0).forEach(function (l) { l[0].removeEventListener(l[1], l[2], l[3]); });
      document.body.classList.remove("home", "doc", "wide", "blog");
      t.dataset.bodyClass.split(" ").forEach(function (c) { if (c) document.body.classList.add(c); });
      ROOT.innerHTML = t.innerHTML;
      document.title = t.dataset.title;
      (t.dataset.scripts ? t.dataset.scripts.split(",") : []).forEach(runSource);
      APP_JS();          // the site script reads hrefs (table of contents) before linkify
      linkify(ROOT);
    }
    var el = frag && document.getElementById(decodeURIComponent(frag));
    if (el) el.scrollIntoView(); else window.scrollTo(0, 0);
  }
  function go(r) {
    if (r.indexOf("#/") === 0) {
      var p = r.slice(2).split("/"), slug = p[0] || "index", frag = p.slice(1).join("/");
      if (HISTORY) history.pushState(null, "", hrefFor(slug, frag));
      show(slug, frag);
    } else if (r.length > 1) {
      if (HISTORY) history.pushState(null, "", r);
      var el = document.getElementById(decodeURIComponent(r.slice(1))); if (el) el.scrollIntoView();
    }
  }
  function activate(e) {
    var a = e.target.closest && e.target.closest("a[data-route], a[href]");
    if (!a) return;
    var r = a.getAttribute("data-route");
    if (!r) {                       // a link not yet converted (e.g. a search result clicked the moment it appears)
      var m = LINK.exec(a.getAttribute("href") || "");
      if (!m || !T[m[1]]) return;
      r = "#/" + m[1] + (m[2] ? "/" + m[2] : "");
    }
    e.preventDefault();
    var box = a.closest(".search-results"); if (box) box.hidden = true;
    go(r);
  }
  window.addEventListener("click", activate, true);
  window.addEventListener("keydown", function (e) { if (e.key === "Enter") activate(e); }, true);
  if (HISTORY) window.addEventListener("popstate", function () { var s = fromLocation(); show(s[0], s[1]); });
  added.length = 0;  // the router's own listeners stay
  if (HISTORY) { var start = fromLocation(); show(start[0], start[1]); } else show("index");
})();
"""


def bundle(site: Path, history: bool = False) -> tuple[str, str]:
    """The bundle's HTML and a one-line description of what went in. With history, every page has its own URL
    (slug.html), for a host that serves a copy of the bundle's loader at each of them."""
    pages = sorted(p.stem for p in site.glob("*.html"))
    link = re.compile(
        r'href="(' + "|".join(re.escape(s) for s in pages) + r')\.html(?:#([^"]*))?"'
    )
    styles: list[str] = []
    sources: dict[str, str] = {}
    templates: list[str] = []
    head = ""
    for slug in pages:
        s = (site / f"{slug}.html").read_text(encoding="utf-8")
        page_head = s[s.index("<head>") + 6 : s.index("</head>")]
        for rel in CSS.findall(page_head):
            if rel not in styles:
                styles.append(rel)
        if slug == "index":
            head = CSS.sub("", page_head)
        title = find(r"<title>(.*?)</title>", s, re.S).group(1)
        bm = find(r"<body([^>]*)>(.*)</body>", s, re.S)
        body_cls = (re.search(r'class="([^"]*)"', bm.group(1)) or [None, ""])[1]
        body = bm.group(2)
        scripts = JS.findall(body)
        for rel in scripts:
            sources.setdefault(rel, (site / rel).read_text(encoding="utf-8"))
        body = JS.sub("", body)
        page_scripts = [
            r
            for r in scripts
            if r not in ("assets/app.js", "assets/search-index.js", "assets/nav.js")
        ]
        body = re.sub(
            r'src="(assets/[^"]+\.(?:svg|png))"',
            lambda m: f'src="{data_uri(site, m.group(1))}"',
            body,
        )
        body = link.sub(
            lambda m: f'href="#/{m.group(1)}'
            + (f'/{m.group(2)}"' if m.group(2) else '"'),
            body,
        )
        if re.search(r'(?:src|href)="assets/', body):
            raise SystemExit(f"{slug}: unexpected assets/ reference left in body")
        templates.append(
            f'<template data-slug="{slug}" data-title="{html.escape(title)}" data-body-class="{body_cls}" '
            f'data-scripts="{",".join(page_scripts)}">{body}</template>'
        )

    head = re.sub(
        r'href="(assets/apple-touch-icon\.png)"',
        lambda m: f'href="{data_uri(site, m.group(1))}"',
        head,
    )
    # the product name, from the home page's title ("<page> · <project>")
    index_html = (site / "index.html").read_text(encoding="utf-8")
    project = find(r"<title>(.*?)</title>", index_html, re.S).group(1).split(" · ")[-1]
    head = re.sub(
        r"<title>.*?</title>",
        f"<title>{html.escape(project)}</title>",
        head,
        flags=re.S,
    )
    style_block = "".join(f"<style>{css_inline(site, r)}</style>" for r in styles)
    style_block += "<style>a[data-route]{cursor:pointer}</style>"

    app_js = sources.pop("assets/app.js")
    # Enter in search must click the result, which the router handles
    if "links[Math.max(sel, 0)].click();" not in app_js:
        raise SystemExit("app.js: search Enter no longer clicks the result link")
    # the bundle has its own router; nav.js is for the multi-page site
    sources.pop("assets/nav.js", None)
    search_js = sources.pop("assets/search-index.js")
    inert = "<script>window.__XL_SRC = {};</script>" + "".join(
        f"<script>__XL_SRC[{rel!r}] = function () {{\n{esc(code)}\n}};</script>"
        for rel, code in sources.items()
    )
    page = (
        f'<!doctype html>\n<html lang="en">\n<head>{head}{style_block}</head>\n<body>\n<div id="xl-root"></div>\n'
        + "\n".join(templates)
        + "\n"
        + inert
        + f"\n<script>{esc(search_js)}</script>\n<script>function APP_JS() {{\n{esc(app_js)}\n}}</script>\n"
        + f"<script>{ROUTER.replace('__HISTORY__', 'true' if history else 'false')}</script>\n</body>\n</html>\n"
    )
    summary = f"{len(templates)} pages, {len(sources)} page scripts, {len(styles)} stylesheets"
    return page, summary


def main() -> None:
    args = [a for a in sys.argv[1:] if a != "--history"]
    site, out = Path(args[0]), Path(args[1])
    page, summary = bundle(site, history="--history" in sys.argv[1:])
    out.write_text(page, encoding="utf-8")
    print(f"wrote {out} ({len(page) // 1024} KB, {summary})")


if __name__ == "__main__":
    main()
