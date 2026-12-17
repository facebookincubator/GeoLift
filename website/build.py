#!/usr/bin/env python3
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Build the static documentation site.

    python3 build.py              # build -> site/
    python3 build.py --serve      # build, then serve on http://localhost:8000

Standard library only. The output in site/ opens directly from disk (file://).
"""

from __future__ import annotations

import argparse
import base64
import functools
import html
import http.server
import json
import re
import shutil
import socketserver
import threading
import time
import urllib.parse
import webbrowser
from pathlib import Path

ROOT = Path(__file__).resolve().parent
SRC = ROOT / "src"
PAGES = SRC / "pages"
PARTIALS = SRC / "partials"
ASSETS = SRC / "assets"
OUT = ROOT / "site"

# page settings like <!-- title: ... -->; an include line is never a setting, wherever it falls on the page
META_RE = re.compile(r"<!--\s*(?!include\b)(\w+)\s*:\s*(.*?)\s*-->")
CODE_RE = re.compile(r"(<pre><code(?: class=\"([^\"]*)\")?>)(.*?)(</code></pre>)", re.S)
HEADING_RE = re.compile(r"<h([23])(?: id=\"([^\"]+)\")?>(.*?)</h\1>", re.S)
INCLUDE_RE = re.compile(r"<!--\s*include:\s*([\w.-]+)\s*-->")
DRAFT_RE = re.compile(r"<div class=\"draft-note\">.*?</div>", re.S)
TAG_RE = re.compile(r"<[^>]+>")
BADGE_RE = re.compile(r'<span class="badge[^"]*">.*?</span>')
LINK_BLOCK_RE = re.compile(r"<a\b[^>]*>.*?</a>", re.S)


def slugify(text: str) -> str:
    text = html.unescape(TAG_RE.sub("", text)).lower()
    return re.sub(r"[^a-z0-9]+", "-", text).strip("-")


def substitute(text: str, config: dict) -> str:
    for key in ("project", "package", "repo_url", "version", "pip_name"):
        text = text.replace("{{" + key + "}}", str(config.get(key, "")))
    return text


def parse_page(path: Path) -> tuple[dict, str]:
    raw = path.read_text(encoding="utf-8")
    meta = {}
    for match in META_RE.finditer(raw[:1500]):
        meta[match.group(1)] = match.group(2)
    body = META_RE.sub("", raw, count=len(meta)).strip()
    body = INCLUDE_RE.sub(
        lambda m: (PARTIALS / m.group(1)).read_text(encoding="utf-8"), body
    )
    return meta, body


def escape_code(body: str) -> str:
    def repl(m: re.Match) -> str:
        code = m.group(3).strip("\n")
        return m.group(1) + html.escape(code, quote=False) + m.group(4)

    return CODE_RE.sub(repl, body)


def add_heading_ids(body: str) -> tuple[str, list[tuple[int, str, str]]]:
    toc: list[tuple[int, str, str]] = []
    seen: dict[str, int] = {}
    link_spans = [m.span() for m in LINK_BLOCK_RE.finditer(body)]

    def repl(m: re.Match) -> str:
        if any(start < m.start() < end for start, end in link_spans):
            return m.group(0)
        level, given, inner = int(m.group(1)), m.group(2), m.group(3)
        anchor = given or slugify(inner)
        if anchor in seen:
            seen[anchor] += 1
            anchor = f"{anchor}-{seen[anchor]}"
        else:
            seen[anchor] = 0
        toc.append((level, anchor, TAG_RE.sub("", inner)))
        return (
            f'<h{level} id="{anchor}">{inner}'
            f'<a class="anchor" href="#{anchor}" aria-label="Link to this section">#</a></h{level}>'
        )

    return HEADING_RE.sub(repl, body), toc


def render_toc(toc: list[tuple[int, str, str]]) -> str:
    if not toc:
        return ""
    items = "".join(
        f'<li class="toc-l{level}"><a href="#{anchor}">{text}</a></li>'
        for level, anchor, text in toc
    )
    return f'<nav class="toc"><div class="toc-title">On this page</div><ul>{items}</ul></nav>'


def wide_layout(layout: str) -> bool:
    return layout in ("wide", "blog-index")


def section_pages(section: dict) -> list[str]:
    """A section's pages in reading order: its overview (in the reading order and breadcrumbs, not listed
    in the sidebar), its own, then each subsection's."""
    return (
        section.get("overview", [])
        + section["pages"]
        + [s for sub in section.get("sections", []) for s in section_pages(sub)]
    )


def section_titles(nav: list[dict], prefix: str = "") -> dict[str, str]:
    """Breadcrumb text for every page, e.g. "Models / Point estimators"."""
    out = {}
    for section in nav:
        title = prefix + section["title"]
        out.update(
            {slug: title for slug in section.get("overview", []) + section["pages"]}
        )
        out.update(section_titles(section.get("sections", []), title + " / "))
    return out


def render_nav(
    nav: list[dict], current: str, titles: dict[str, str], sub: bool = False
) -> str:
    active = ' class="active" aria-current="page"'
    out = []
    for section in nav:
        if (
            section.get("overview")
            and not section["pages"]
            and not section.get("sections")
        ):
            # a section that is only its overview page is one link, not a heading over a single entry
            slug = section["overview"][0]
            if sub:
                # inside a section it sits beside the subsection headings, styled like them
                cls = (
                    active.replace('class="active"', 'class="nav-sub-link active"')
                    if slug == current
                    else ' class="nav-sub-link"'
                )
                out.append(f'<a href="{slug}.html"{cls}>{section["title"]}</a>')
                continue
            here = ' aria-current="page"' if slug == current else ""
            out.append(
                f'<a class="nav-link" href="{slug}.html"{here}>{section["title"]}</a>'
            )
            continue
        is_open = current in section_pages(section)
        here = ' aria-current="page"' if current in section.get("overview", []) else ""
        links = "".join(
            f'<li><a href="{slug}.html"{active if slug == current else ""}>{titles[slug]}</a></li>'
            for slug in section["pages"]
        )
        nested = render_nav(section.get("sections", []), current, titles, sub=True)
        out.append(
            f'<details class="nav-section{" nav-sub" if sub else ""}"{" open" if is_open else ""}>'
            f"<summary{here}>{section['title']}</summary>{f'<ul>{links}</ul>' if links else ''}{nested}</details>"
        )
    return "".join(out)


def plain_text(body: str) -> str:
    text = re.sub(r"<pre>.*?</pre>", " ", body, flags=re.S)
    text = html.unescape(TAG_RE.sub(" ", text))
    return re.sub(r"\s+", " ", text).strip()


def embed_icons(template: str) -> str:
    """Inline the tab icons as data URIs so they also show when pages are opened from disk."""

    def data(name: str, mime: str) -> str:
        path = ASSETS / name
        if not path.exists():
            return f"assets/{name}"
        if mime == "image/svg+xml":
            return "data:image/svg+xml," + urllib.parse.quote(
                path.read_text(encoding="utf-8")
            )
        return f"data:{mime};base64," + base64.b64encode(path.read_bytes()).decode()

    return (
        template.replace("{{icon_png32}}", data("favicon-32.png", "image/png"))
        .replace("{{icon_png16}}", data("favicon-16.png", "image/png"))
        .replace("{{icon_svg}}", data("favicon.svg", "image/svg+xml"))
    )


def blog_posts(
    pages: dict[str, tuple[dict, str]], config: dict, release: bool
) -> dict[str, dict]:
    """Blog posts (pages with a <!-- date: YYYY-MM-DD --> line), newest first, with what their previews need."""
    posts = {}
    for slug, (meta, body) in pages.items():
        if not meta.get("date"):
            continue
        text = substitute(DRAFT_RE.sub("", body) if release else body, config)
        first = re.search(r"<p>(.*?)</p>", text, re.S)
        excerpt = plain_text(first.group(1)) if first else ""
        if len(excerpt) > 320:
            excerpt = excerpt[:320].rsplit(" ", 1)[0].rstrip(",.;:") + "\u2026"
        registry = config.get("blog", {}).get("authors", {})
        ids = [a.strip() for a in meta.get("authors", "").split(",") if a.strip()]
        unknown = [a for a in ids if a not in registry]
        if unknown:
            raise SystemExit(
                f"{slug}: authors not in site.json blog.authors: {unknown}"
            )
        posts[slug] = {
            "slug": slug,
            "date": meta["date"],
            "title": substitute(meta.get("title", slug), config),
            "authors": [
                {
                    "id": a,
                    **{k: substitute(str(v), config) for k, v in registry[a].items()},
                }
                for a in ids
            ],
            "links": config.get("blog", {}).get("author_links", "none"),
            "tags": [t.strip() for t in meta.get("tags", "").split(",") if t.strip()],
            "minutes": max(1, round(len(plain_text(text).split()) / 230)),
            "cta": meta.get("cta", ""),
            "excerpt": excerpt,
        }
    return dict(sorted(posts.items(), key=lambda kv: kv[1]["date"], reverse=True))


MONTHS = "January February March April May June July August September October November December".split()
ARROW = '<svg viewBox="0 0 16 16" width="14" height="14" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3 8h9.5M8.5 4l4 4-4 4"/></svg>'
BACK = '<svg viewBox="0 0 16 16" width="14" height="14" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M13 8H3.5M7.5 4 3.5 8l4 4"/></svg>'
LINK = '<svg viewBox="0 0 16 16" width="15" height="15" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M6.6 9.4a3 3 0 0 0 4.2 0l2.1-2.1a3 3 0 0 0-4.2-4.2l-.9.9"/><path d="M9.4 6.6a3 3 0 0 0-4.2 0L3.1 8.7a3 3 0 0 0 4.2 4.2l.9-.9"/></svg>'


def long_date(iso: str) -> str:
    y, m, d = (int(x) for x in iso.split("-"))
    return f"{MONTHS[m - 1]} {d}, {y}"


def tag_style(tag: str, config: dict) -> str:
    """A tag's colour and dot-map crop from site.json blog.tags, as CSS variables; other tags use the defaults."""
    spec = config.get("blog", {}).get("tags", {}).get(tag, {})
    css = "".join(
        f"{var}:{spec[key]};"
        for var, key in (("--tag", "color"), ("--mx", "x"), ("--my", "y"))
        if key in spec
    )
    return f' style="{html.escape(css)}"' if css else ""


def chip(tag: str, config: dict) -> str:
    return f'<span class="chip"{tag_style(tag, config)}>{html.escape(tag)}</span>'


def avatar(author: dict) -> str:
    """An author's avatar: an image from assets/, else their initials."""
    if author.get("avatar"):
        return f'<img class="avatar" src="assets/{html.escape(author["avatar"], quote=True)}" alt="">'
    initials = "".join(w[0] for w in author["name"].split()[:2]).upper()
    return f'<span class="avatar">{html.escape(initials)}</span>'


def byline(post: dict) -> str:
    names = ", ".join(html.escape(a["name"]) for a in post["authors"])
    when = (
        f'<time datetime="{post["date"]}">{long_date(post["date"])}</time>'
        f'<span class="dot" aria-hidden="true"></span><span>{post["minutes"]} min read</span>'
    )
    return (
        f'<div class="byline">{"".join(avatar(a) for a in post["authors"][:3])}'
        f'<div class="byline-text"><span class="byline-name">{names}</span><span class="byline-when">{when}</span></div></div>'
    )


def render_band(title: str, dek: str, config: dict, post: dict | None = None) -> str:
    """The navy header band over the dot map: the blog index's, or a post's with its back link, tags, byline
    and, with <!-- cta: install --> on the post, the install command and links to start."""
    art = '<div class="band-art" aria-hidden="true"><canvas class="blog-map" data-fit="texture"></canvas></div>'
    dek_html = f'<p class="band-dek">{dek}</p>' if dek else ""
    if post is None:
        return f'<header class="post-band band-index">{art}<div class="band-inner"><h1 class="band-title">{title}</h1>{dek_html}</div></header>'
    cta = ""
    if post["cta"] == "install":
        repo = config.get("repo_url") or ""
        cta = (
            '<div class="band-cta"><div class="band-pip"><code><span aria-hidden="true">$ </span>pip install {{pip_name}}</code>'
            '<button type="button" data-copy="pip install {{pip_name}}">Copy</button></div>'
            f'<a class="band-btn primary" href="quickstart.html">Quick start{ARROW}</a>'
            + (f'<a class="band-btn" href="{repo}">GitHub</a>' if repo else "")
            + "</div>"
        )
    return (
        '<div class="post-progress" aria-hidden="true"><span></span></div>'
        f'<header class="post-band band-post">{art}<div class="band-inner">'
        f'<a class="band-back" href="blog.html">{BACK}<span>Blog</span></a>'
        f'<div class="band-tags">{"".join(chip(t, config) for t in post["tags"])}</div>'
        f'<div class="band-main"><h1 class="band-title">{title}</h1>{dek_html}{byline(post)}{cta}</div>'
        "</div></header>"
    )


def render_rail(toc: list[tuple[int, str, str]]) -> tuple[str, str]:
    """A post's sections as the sticky "In this post" rail (class toc, so app.js marks the current section)
    and as a collapsible list for narrow screens."""
    items = "".join(
        f'<li><a href="#{anchor}">{text}</a></li>'
        for level, anchor, text in toc
        if level == 2
    )
    if not items:
        return "", ""
    return (
        f'<nav class="toc post-rail" aria-label="In this post"><div class="toc-title">In this post</div><ol>{items}</ol></nav>',
        f'<details class="post-toc"><summary>In this post</summary><ol>{items}</ol></details>',
    )


def post_card(post: dict, config: dict, feature: bool = False) -> str:
    """A post as a card: a dot-map thumbnail toned in its first tag's colour, its tags, title, excerpt and byline."""
    first = post["tags"][0] if post["tags"] else ""
    label = f'<span class="thumb-tag">{html.escape(first)}</span>' if first else ""
    names = ", ".join(html.escape(a["name"]) for a in post["authors"])
    read = f'<span class="read-more">Read post{ARROW}</span>' if feature else ""
    return (
        f'<a class="post-card{" post-card-feature" if feature else ""}" href="{post["slug"]}.html">'
        f'<div class="post-thumb"{tag_style(first, config)}>{label}</div><div class="card-body">'
        f'<div class="card-tags">{"".join(chip(t, config) for t in post["tags"])}</div>'
        f'<h3 class="card-title">{post["title"]}</h3><p class="card-excerpt">{html.escape(post["excerpt"])}</p>'
        f'<div class="card-foot">{"".join(avatar(a) for a in post["authors"][:3])}<span class="card-author">{names}</span>'
        f'<span class="card-when"><time datetime="{post["date"]}">{long_date(post["date"])}</time>'
        f'<span class="dot" aria-hidden="true"></span>{post["minutes"]} min read</span></div>{read}</div></a>'
    )


def render_post_end(post: dict, config: dict) -> str:
    """The end of a post: its tags and a Copy link button, then a card for each author."""
    repo = config.get("repo_url") or ""
    cards = []
    for n, a in enumerate(post["authors"], 1):
        name = html.escape(a["name"])
        if post["links"] == "profile" and a.get("link"):
            name = f'<a href="{html.escape(a["link"], quote=True)}">{name}</a>'
        bio = (
            f'<p class="author-bio">{html.escape(a["bio"])}</p>' if a.get("bio") else ""
        )
        links = (  # once, on the last card
            '<div class="author-links"><a href="blog.html">All posts</a>'
            + (f'<a href="{repo}">GitHub</a>' if repo else "")
            + "</div>"
            if n == len(post["authors"])
            else ""
        )
        cards.append(
            f'<div class="author-card">{avatar(a)}<div><div class="eyebrow">Written by</div>'
            f'<div class="author-name">{name}</div>{bio}{links}</div></div>'
        )
    return (
        f'<footer class="post-end"><div class="post-share"><span class="post-share-tags">'
        f"{''.join(chip(t, config) for t in post['tags'])}</span>"
        f'<button class="post-copy" type="button">{LINK}<span>Copy link</span></button></div>{"".join(cards)}</footer>'
    )


def render_more_posts(post: dict, posts: dict[str, dict], config: dict) -> str:
    """Up to three other posts, newest first, under a post; nothing when there are none."""
    others = [p for slug, p in posts.items() if slug != post["slug"]][:3]
    if not others:
        return ""
    return (
        '<section class="more-posts"><div class="section-head"><h2 class="section-title">More from the blog</h2>'
        f'<a class="all-posts" href="blog.html">All posts{ARROW}</a></div>'
        f'<div class="post-cards three">{"".join(post_card(p, config) for p in others)}</div></section>'
    )


def render_post_list(posts: dict[str, dict], config: dict) -> str:
    """The blog index: the newest post as a feature card, the others in a grid below it."""
    items = list(posts.values())
    if not items:
        return ""
    out = (
        '<section class="post-index"><div class="section-head"><h2 class="section-title">Latest</h2></div>'
        f'<div class="post-cards">{post_card(items[0], config, feature=True)}</div></section>'
    )
    if len(items) > 1:
        out += (
            '<section class="post-index"><div class="section-head"><h2 class="section-title">More posts</h2></div>'
            f'<div class="post-cards three">{"".join(post_card(p, config) for p in items[1:])}</div></section>'
        )
    return out


def build(release: bool, cache_bust: bool = False) -> None:
    config = json.loads((ROOT / "site.json").read_text(encoding="utf-8"))
    template = (SRC / "template.html").read_text(encoding="utf-8")
    template = embed_icons(template)
    nav = config["nav"]
    order = [slug for section in nav for slug in section_pages(section)]

    pages: dict[str, tuple[dict, str]] = {}
    for path in sorted(PAGES.glob("*.html")):
        pages[path.stem] = parse_page(path)

    missing = [slug for slug in order + ["index"] if slug not in pages]
    if missing:
        raise SystemExit(
            f"Pages listed in site.json but missing in src/pages: {missing}"
        )
    # pages outside the sidebar that belong to a top-bar section, e.g. the blog: <!-- section: Blog -->
    standalone = {
        slug: m["section"] for slug, (m, _) in pages.items() if m.get("section")
    }
    orphans = sorted(set(pages) - set(order) - {"index"} - set(standalone))
    if orphans:
        print(f"warning: pages not in nav: {orphans}")

    titles = {
        slug: pages[slug][0].get("nav_title", pages[slug][0].get("title", slug))
        for slug in pages
    }
    section_of = section_titles(nav) | standalone
    top_section = {
        slug: section["title"] for section in nav for slug in section_pages(section)
    } | standalone
    posts = blog_posts(pages, config, release)

    build_stamp = format(int(time.time()), "x")
    if OUT.exists():
        shutil.rmtree(OUT)
    shutil.copytree(ASSETS, OUT / "assets")

    search_index = []
    for slug, (meta, body) in pages.items():
        body = substitute(body, config)
        if release:
            body = DRAFT_RE.sub("", body)
        body = body.replace("<!-- blog-posts -->", render_post_list(posts, config))
        body = escape_code(body)
        body, toc = add_heading_ids(body)
        search_text = plain_text(body)[:6000]
        is_home = slug == "index"
        layout = meta.get("layout", "")
        if slug in posts and not layout.startswith("blog"):  # a dated page is a post
            layout = "blog"

        prev_next = ""
        if slug in order:
            i = order.index(slug)
            prev_link = (
                f'<a class="pn prev" href="{order[i - 1]}.html"><span>Previous</span>{titles[order[i - 1]]}</a>'
                if i > 0
                else "<span></span>"
            )
            next_link = (
                f'<a class="pn next" href="{order[i + 1]}.html"><span>Next</span>{titles[order[i + 1]]}</a>'
                if i + 1 < len(order)
                else "<span></span>"
            )
            prev_next = f'<nav class="prev-next">{prev_link}{next_link}</nav>'

        title = meta.get("title", slug)
        header = ""
        if (
            not is_home and layout != "blog-index"
        ):  # the blog index draws its own masthead
            crumb = section_of.get(slug, "")
            header = (
                f'<div class="breadcrumb"><a href="index.html">{config["project"]}</a>'
                f"{' / ' + crumb if crumb else ''}</div><h1>{title}</h1>"
            )
            if meta.get("description"):
                header += (
                    f'<p class="lede">{substitute(meta["description"], config)}</p>'
                )

        band, toc_html = "", ("" if is_home or wide_layout(layout) else render_toc(toc))
        if layout == "blog-index":
            band = render_band(
                f"{config['project']} {title}",
                substitute(meta.get("description", ""), config),
                config,
            )
        elif (
            slug in posts
        ):  # a post: the band replaces the docs header, the rail the table of contents
            post = posts[slug]
            header = ""
            band = render_band(
                post["title"],
                substitute(meta.get("description", ""), config),
                config,
                post,
            )
            toc_html, toc_details = render_rail(toc)
            draft = re.search(r'<div class="post-draft">.*?</div>', body, re.S)
            at = draft.end() if draft else 0
            body = body[:at] + toc_details + body[at:] + render_post_end(post, config)
            prev_next = render_more_posts(post, posts, config)

        repo = config.get("repo_url") or ""
        repo_link = (
            f'<a class="gh" href="{repo}">GitHub</a>'
            if repo
            else '<span class="gh disabled" title="Repository link not set (site.json: repo_url)">GitHub</span>'
        )
        draft_banner = (
            ""
            if release
            else '<div class="draft-banner">Draft build: highlighted notes are open questions. Build without <code>--draft</code> to hide them.</div>'
        )

        # optional per-page assets: <!-- styles: a.css, b.css --> and <!-- scripts: a.js, b.js -->
        def asset_list(key: str, meta: dict = meta) -> list[str]:
            return [a.strip() for a in meta.get(key, "").split(",") if a.strip()]

        page_styles = "".join(
            f'<link rel="stylesheet" href="assets/{a}">' for a in asset_list("styles")
        )
        scripts = asset_list("scripts")
        if layout.startswith("blog") and "blog-masthead.js" not in scripts:
            scripts.append("blog-masthead.js")
        page_scripts = "".join(f'<script src="assets/{a}"></script>' for a in scripts)
        wide = wide_layout(layout)
        body_class = "home" if is_home else ("doc wide" if wide else "doc")
        if layout.startswith("blog"):
            body_class += " blog"

        # the home page's tab reads "<project> Docs"; other pages "<page> · <project>"
        page_template = (
            template.replace(
                "<title>{{title}} · {{project}}</title>",
                "<title>{{project}} Docs</title>",
            )
            if is_home
            else template
        )
        page_html = (
            page_template.replace(
                "{{title}}",
                html.escape(TAG_RE.sub("", BADGE_RE.sub("", title)).strip()),
            )
            .replace("{{nav}}", render_nav(nav, slug, titles))
            .replace("{{toc}}", toc_html)
            .replace("{{band}}", band)
            .replace("{{page_styles}}", page_styles)
            .replace("{{page_scripts}}", page_scripts)
            .replace("{{header}}", header)
            .replace("{{content}}", body)
            .replace("{{prev_next}}", prev_next)
            .replace("{{repo_link}}", repo_link)
            .replace("{{draft_banner}}", draft_banner)
            .replace("{{body_class}}", body_class)
        )
        page_html = substitute(page_html, config)
        if slug in top_section:  # the top-bar item for this page's sidebar section
            page_html = page_html.replace(
                f'data-section="{top_section[slug]}">',
                f'data-section="{top_section[slug]}" class="on" aria-current="true">',
                1,
            )
        # for the local dev server, a new ?v= on CSS and JS links makes the browser fetch rebuilt files;
        # published builds keep plain asset URLs (Static Docs allows only a few query parameters)
        if cache_bust:
            page_html = ASSET_LINK_RE.sub(
                lambda m: f'{m.group(1)}="{m.group(2)}?v={build_stamp}"', page_html
            )
        (OUT / f"{slug}.html").write_text(page_html, encoding="utf-8")

        search_index.append(
            {
                "u": f"{slug}.html",
                "t": TAG_RE.sub("", substitute(title, config)),
                "s": section_of.get(slug, ""),
                "h": [[a, t] for _, a, t in toc],
                "x": search_text,
            }
        )

    problems = check_pages(pages, set(order) | {"index"} | set(standalone))
    for problem in problems:
        print(f"warning: {problem}")

    (OUT / "assets" / "search-index.js").write_text(
        "window.SEARCH_INDEX=" + json.dumps(search_index, separators=(",", ":")) + ";",
        encoding="utf-8",
    )
    print(f"Built {len(pages)} pages -> {OUT}{' (release)' if release else ''}")


ASSET_LINK_RE = re.compile(r'(href|src)="(assets/[^"?]+\.(?:css|js))"')
LINK_RE = re.compile(r'href="([a-z0-9-]+)\.html(?:#([^"]*))?"')
ID_RE = re.compile(r'\sid="([^"]+)"')
# Text that should never appear on the public site: one regular expression per line in internal/private_patterns.txt,
# a folder that isn't published. A checkout without internal/ (the public copy) skips the check; one with internal/
# but no patterns file stops, so the check can't silently go missing where it should run.
INTERNAL = Path(__file__).resolve().parent / "internal"


@functools.lru_cache(maxsize=None)
def private_re():
    patterns = INTERNAL / "private_patterns.txt"
    if not INTERNAL.is_dir():
        return None
    if not patterns.exists():
        raise SystemExit(
            f"{patterns} is missing, so the check for private text can't run"
        )
    lines = [
        line.strip()
        for line in patterns.read_text().splitlines()
        if line.strip() and not line.startswith("#")
    ]
    if not lines:
        raise SystemExit(
            f"{patterns} has no patterns, so the check for private text can't run"
        )
    return re.compile("|".join(lines), re.I)


def check_pages(pages: dict[str, tuple[dict, str]], known: set[str]) -> list[str]:
    problems = []
    private = private_re()
    anchors_of = {}
    for slug, (_, body) in pages.items():
        _, toc = add_heading_ids(escape_code(body))
        anchors_of[slug] = {a for _, a, _ in toc} | set(ID_RE.findall(body))
    for slug, (_, body) in sorted(pages.items()):
        for target, anchor in LINK_RE.findall(body):
            if target not in known:
                problems.append(f"{slug}.html links to missing page {target}.html")
            elif anchor and anchor not in anchors_of.get(target, set()):
                problems.append(
                    f"{slug}.html links to missing anchor {target}.html#{anchor}"
                )
        for match in private.finditer(body) if private else ():
            line = body.count("\n", 0, match.start()) + 1
            problems.append(
                f"{slug}.html:{line} contains internal-looking text {match.group(0)!r}"
            )
    return problems


def serve(port: int, open_browser: bool = True) -> None:
    """Serve site/ over HTTP, which the fast in-place navigation (assets/nav.js) needs; browsers block
    it for file:// pages. Tries the next ports if `port` is busy, and opens the site in the browser."""

    class NoCache(http.server.SimpleHTTPRequestHandler):
        def end_headers(self) -> None:
            self.send_header(
                "Cache-Control", "no-store"
            )  # always show the latest build
            super().end_headers()

    handler = functools.partial(NoCache, directory=str(OUT))
    socketserver.TCPServer.allow_reuse_address = True
    for p in range(port, port + 20):
        try:
            httpd = socketserver.TCPServer(("", p), handler)
            break
        except OSError:
            continue
    else:
        raise SystemExit(f"No free port in {port}-{port + 19}")
    url = f"http://localhost:{p}/index.html"
    with httpd:
        print(f"Serving {OUT} at {url}  (Ctrl+C to stop)", flush=True)
        if open_browser:
            threading.Timer(0.3, webbrowser.open, args=(url,)).start()
        httpd.serve_forever()


def main() -> None:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "--draft",
        action="store_true",
        help="show draft notes (open questions) and the draft banner",
    )
    parser.add_argument(
        "--serve", action="store_true", help="serve site/ after building"
    )
    parser.add_argument("--port", type=int, default=8000)
    parser.add_argument(
        "--no-open", action="store_true", help="with --serve, don't open the browser"
    )
    args = parser.parse_args()
    build(release=not args.draft, cache_bust=args.serve)
    if args.serve:
        serve(args.port, open_browser=not args.no_open)


if __name__ == "__main__":
    main()
