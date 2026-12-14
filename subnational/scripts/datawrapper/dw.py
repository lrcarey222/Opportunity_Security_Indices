"""Minimal Datawrapper API v3 client. The token is read from the DATAWRAPPER_API_KEY environment variable
only; it is never printed or written to disk."""
from __future__ import annotations

import os

import requests

API = "https://api.datawrapper.de/v3"


class DW:
    def __init__(self):
        tok = os.environ.get("DATAWRAPPER_API_KEY")
        if not tok:
            raise SystemExit("Set DATAWRAPPER_API_KEY to a Datawrapper API token (scopes: chart:read, chart:write, "
                             "folder:read, folder:write, theme:read, visualization:read).")
        self.s = requests.Session()
        self.s.headers.update({"Authorization": f"Bearer {tok}", "User-Agent": "aiz-landscape-charts/1.0"})
        r = self.s.get(f"{API}/me", timeout=30)
        if not r.ok:
            raise SystemExit(f"Datawrapper rejected the token ({r.status_code}).")
        self.me = r.json()

    def req(self, method, path, **kw):
        r = self.s.request(method, f"{API}{path}", timeout=120, **kw)
        if not r.ok:
            raise RuntimeError(f"{method} {path} -> {r.status_code}: {r.text[:400]}")
        if r.content and "json" in r.headers.get("content-type", ""):
            return r.json()
        return r.content

    def upload(self, chart_id, csv_text):
        r = self.s.put(f"{API}/charts/{chart_id}/data", data=csv_text.encode("utf-8"),
                       headers={"Content-Type": "text/csv"}, timeout=120)
        if not r.ok:
            raise RuntimeError(f"upload {chart_id} -> {r.status_code}: {r.text[:300]}")
