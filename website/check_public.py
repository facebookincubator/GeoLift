#!/usr/bin/env python3
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Refuse to publish the docs site openly while a page is unfinished.

    python3 check_public.py SITE_DIR

Exits with an error if any built page in SITE_DIR has an element whose classes include `post-draft` (a blog
post's draft banner) or `tbd` (a placeholder). It reads the class tokens with an HTML parser, so any valid
spelling of the attribute counts, and checking the built pages covers content included from partials.
"""

from __future__ import annotations

import sys
from html.parser import HTMLParser
from pathlib import Path

UNFINISHED = {"post-draft", "tbd"}


class _Classes(HTMLParser):
    def __init__(self) -> None:
        super().__init__()
        self.found: set[str] = set()

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        for name, value in attrs:
            if name == "class" and value:
                self.found |= UNFINISHED & set(value.split())


def unfinished(page: Path) -> set[str]:
    parser = _Classes()
    parser.feed(page.read_text(encoding="utf-8"))
    return parser.found


def main() -> None:
    site = Path(sys.argv[1])
    found = {p.name: unfinished(p) for p in sorted(site.glob("*.html"))}
    found = {name: classes for name, classes in found.items() if classes}
    for name, classes in found.items():
        print(f"{name}: {', '.join(sorted(classes))}", file=sys.stderr)
    if found:
        raise SystemExit(
            "A page still has a draft banner or placeholder, so the site can't be published openly."
        )


if __name__ == "__main__":
    main()
