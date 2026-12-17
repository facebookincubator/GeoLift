#!/usr/bin/env python3
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Put the docs site behind a password until launch.

    SITE_PASSWORD=... python3 gate.py BUNDLE.html OUT_DIR

Encrypts the single-page bundle from `bundle_spa.py --history` with AES-256-GCM, under a key derived from
SITE_PASSWORD with PBKDF2-HMAC-SHA256, into OUT_DIR/site.enc, and writes an "Updates coming" page at every page's
URL (index.html, install.html, ...). The right password decrypts the site in the browser with Web Crypto and opens
the page the URL names; from there each page keeps its own URL. Nothing is stored in the browser, so the password is
asked once per visit. Also writes OUT_DIR/404.html, which sends every other path to the site's root. Needs the
cryptography package.
"""

from __future__ import annotations

import base64
import json
import os
import re
import sys
from pathlib import Path

from cryptography.hazmat.primitives import hashes
from cryptography.hazmat.primitives.ciphers.aead import AESGCM
from cryptography.hazmat.primitives.kdf.pbkdf2 import PBKDF2HMAC

ITERATIONS = 600_000
SALT = b"GeoLift docs gate v1"
# The site's root: a private repo's Pages site lives at the root of a *.pages.github.io host, a public repo's
# under /GeoLift/ on facebookincubator.github.io.
PUBLIC_PATH = "/GeoLift/"

PAGE = """<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta name="robots" content="noindex, nofollow">
<title>GeoLift</title>
<style>
  body { margin: 0; font-family: system-ui, -apple-system, "Segoe UI", Roboto, Helvetica, Arial, sans-serif; color: #1c2b33; background: #fff; }
  main { max-width: 420px; margin: 22vh auto 0; padding: 0 24px; text-align: center; }
  h1 { font-size: 30px; margin: 0 0 8px; letter-spacing: -0.02em; }
  p { margin: 0 0 28px; color: #5b6770; }
  form { display: flex; gap: 8px; justify-content: center; }
  input { flex: 1; max-width: 240px; padding: 9px 12px; font: inherit; border: 1px solid #c9d0d6; border-radius: 8px; }
  button { padding: 9px 16px; font: inherit; font-weight: 600; color: #fff; background: #1c2b33; border: 0; border-radius: 8px; cursor: pointer; }
  #err { margin: 14px 0 0; color: #c0392b; font-size: 14px; }
  @media (prefers-color-scheme: dark) {
    body { color: #e6e9ee; background: #0f1117; } p { color: #9aa4ad; }
    input { color: #e6e9ee; background: #161a22; border-color: #2c3440; } button { color: #0f1117; background: #e6e9ee; }
  }
</style>
</head>
<body>
<main>
  <h1>GeoLift</h1>
  <p>Updates coming.</p>
  <form id="gate">
    <input id="pw" type="password" autocomplete="current-password" aria-label="Password" placeholder="Password" required>
    <button type="submit">Enter</button>
  </form>
  <p id="err" role="alert" hidden>That password didn't work.</p>
</main>
<script>
(function () {
  // Nothing is stored: every facebookincubator Pages site shares this origin, so the key stays in memory.
  // Every page's URL serves this same page; the site itself is one encrypted file next to it.
  var site = fetch("site.enc").then(function (r) { if (!r.ok) throw new Error("site.enc " + r.status); return r.json(); });
  var P = null;
  site.catch(function () {});
  function bytes(b64) { return Uint8Array.from(atob(b64), function (c) { return c.charCodeAt(0); }); }
  function unlock(key) {
    return crypto.subtle.decrypt({ name: "AES-GCM", iv: bytes(P.iv) }, key, bytes(P.ct))
      .then(function (buf) { return new TextDecoder().decode(buf); });
  }
  function show(markup) { document.open(); document.write(markup); document.close(); }
  document.getElementById("gate").addEventListener("submit", function (e) {
    e.preventDefault();
    var err = document.getElementById("err");
    err.hidden = true;
    var pw = new TextEncoder().encode(document.getElementById("pw").value);
    site
      .then(function (payload) { P = payload; return crypto.subtle.importKey("raw", pw, "PBKDF2", false, ["deriveKey"]); })
      .then(function (base) {
        return crypto.subtle.deriveKey({ name: "PBKDF2", salt: bytes(P.salt), iterations: P.iter, hash: "SHA-256" },
          base, { name: "AES-GCM", length: 256 }, false, ["decrypt"]);
      })
      .then(unlock)
      .then(show)
      .catch(function () {
        err.textContent = P ? "That password didn't work." : "The site didn't load. Refresh and try again.";
        err.hidden = false;
      });
  });
})();
</script>
</body>
</html>
"""

NOT_FOUND = f"""<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="robots" content="noindex, nofollow">
<title>GeoLift</title>
</head>
<body>
<p><a id="home" href="{PUBLIC_PATH}">GeoLift</a></p>
<script>
  var home = location.hostname.endsWith(".pages.github.io") ? "/" : "{PUBLIC_PATH}";
  document.getElementById("home").href = home;
  location.replace(home);
</script>
</body>
</html>
"""


def main() -> None:
    bundle, out = Path(sys.argv[1]), Path(sys.argv[2])
    password = os.environ.get("SITE_PASSWORD", "")
    if not password:
        raise SystemExit("SITE_PASSWORD is not set")
    kdf = PBKDF2HMAC(
        algorithm=hashes.SHA256(), length=32, salt=SALT, iterations=ITERATIONS
    )
    key = kdf.derive(password.encode("utf-8"))
    iv = os.urandom(12)
    ciphertext = AESGCM(key).encrypt(iv, bundle.read_bytes(), None)
    payload = json.dumps(
        {
            "iv": base64.b64encode(iv).decode(),
            "salt": base64.b64encode(SALT).decode(),
            "iter": ITERATIONS,
            "ct": base64.b64encode(ciphertext).decode(),
        },
        separators=(",", ":"),
    )
    out.mkdir(parents=True, exist_ok=True)
    (out / "site.enc").write_text(payload, encoding="utf-8")
    slugs = re.findall(
        r'<template data-slug="([a-z0-9-]+)"', bundle.read_text(encoding="utf-8")
    )
    for slug in slugs:
        (out / f"{slug}.html").write_text(PAGE, encoding="utf-8")
    (out / "404.html").write_text(NOT_FOUND, encoding="utf-8")
    print(
        f"wrote {out / 'site.enc'} ({len(payload) // 1024} KB encrypted), {len(slugs)} page loaders and 404.html"
    )


if __name__ == "__main__":
    main()
