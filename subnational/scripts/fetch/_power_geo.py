"""County-matching helpers shared by the power fetch scripts (eia_860m, lbnl_queue, eia_861).

Kept here (not in scripts/common.py) so the shared module stays untouched. Two resolvers:

* ``resolve_fips(code)``  -> list of current county FIPS for a (possibly retired) FIPS code.
* ``resolve_name(state, county_name)`` -> list of current county FIPS for a state + county name.

Both return a list because some retired geographies map to several current counties
(Connecticut's eight old counties -> nine planning regions; Valdez-Cordova -> Chugach + Copper
River, etc.). Callers split values equally across the list (documented in each source manifest).

Connecticut follows docs/data_conventions.md: each old county is assigned to the planning
regions that use it in ``build_geography.PEA_LOOKUP_ALIAS`` (reverse lookup). Tolland County is
not the alias of any region, so it is assigned to Capitol Planning Region (09110), which holds
most of its towns; this extension is documented in the manifests.
"""
from __future__ import annotations

import re
import sys
import unicodedata
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, to_ecef_km  # noqa: E402

# Old Connecticut county FIPS -> planning regions (reverse of PEA_LOOKUP_ALIAS, + Tolland).
CT_OLD = {
    "09001": ["09120", "09190"],  # Fairfield
    "09003": ["09110"],           # Hartford
    "09005": ["09160"],           # Litchfield
    "09007": ["09130"],           # Middlesex
    "09009": ["09140", "09170"],  # New Haven
    "09011": ["09180"],           # New London
    "09013": ["09110"],           # Tolland (not an alias target; most towns are in Capitol region)
    "09015": ["09150"],           # Windham
}
CT_OLD_NAMES = {"fairfield": "09001", "hartford": "09003", "litchfield": "09005", "middlesex": "09007",
                "newhaven": "09009", "newlondon": "09011", "tolland": "09013", "windham": "09015"}
RENAMED = {
    "02261": ["02063", "02066"],  # Valdez-Cordova -> Chugach, Copper River
    "02270": ["02158"],           # Wade Hampton -> Kusilvak
    "46113": ["46102"],           # Shannon -> Oglala Lakota
    "51515": ["51019"],           # Bedford city -> Bedford County
    "02201": ["02198"],           # Prince of Wales-Outer Ketchikan -> Prince of Wales-Hyder
    "02232": ["02105", "02230"],  # Skagway-Hoonah-Angoon -> Hoonah-Angoon, Skagway
    "02280": ["02275", "02195"],  # Wrangell-Petersburg -> Wrangell, Petersburg
    "12025": ["12086"],           # Dade -> Miami-Dade
    **CT_OLD,
}
# Name aliases (normalised name -> list of FIPS), checked before the frame lookup.
NAME_ALIAS = {
    ("AK", "valdezcordova"): ["02063", "02066"],
    ("AK", "princeofwalesketchikan"): ["02198"],
    ("AK", "princeofwalesouterketchikan"): ["02198"],
    ("AK", "princeofwaleshyder"): ["02198"],
    ("AK", "skagwayhoonahangoon"): ["02105", "02230"],
    ("AK", "wrangellpetersburg"): ["02275", "02195"],
    ("AK", "wadehampton"): ["02158"],
    ("AK", "anchorage"): ["02020"],
    ("SD", "shannon"): ["46102"],
    ("VA", "bedfordcity"): ["51019"],
    ("FL", "dade"): ["12086"],
    ("NM", "debaca"): ["35011"],
    ("LA", "lasalle"): ["22059"],
    ("IL", "lasalle"): ["17099"],
    ("IN", "lagrange"): ["18087"],
    ("IN", "laporte"): ["18091"],
}
_SUFFIX = re.compile(r"\s+(county|parish|borough|census area|city and borough|municipality|planning region)$")

_FRAME = None


def norm(name: str) -> str:
    s = unicodedata.normalize("NFKD", str(name)).encode("ascii", "ignore").decode().lower().strip()
    s = s.replace("&", " and ")
    s = _SUFFIX.sub("", s)
    s = re.sub(r"\bsaint\b", "st", s)
    s = re.sub(r"\bste\.?\b", "ste", s)
    s = re.sub(r"\bst\.?\b", "st", s)
    return re.sub(r"[^a-z0-9]", "", s)


def frame():
    global _FRAME
    if _FRAME is None:
        g = counties()
        lut = {}
        for r in g.itertuples():
            lut.setdefault((r.state, norm(r.county_name)), []).append(r.county_fips)
        _FRAME = (g, set(g.county_fips), lut)
    return _FRAME


def resolve_fips(code) -> list[str]:
    g, valid, _ = frame()
    if code is None or (isinstance(code, float) and np.isnan(code)):
        return []
    c = str(code).strip()
    if c.endswith(".0"):
        c = c[:-2]
    if not c.isdigit() or len(c) > 5:
        return []
    c = c.zfill(5)
    if c in valid:
        return [c]
    return RENAMED.get(c, [])


def resolve_name(state: str, name) -> list[str]:
    g, valid, lut = frame()
    if name is None or (isinstance(name, float) and np.isnan(name)) or not str(name).strip():
        return []
    st = str(state).strip().upper()
    n = norm(name)
    if (st, n) in NAME_ALIAS:
        return NAME_ALIAS[(st, n)]
    if st == "CT" and n in CT_OLD_NAMES:
        return CT_OLD[CT_OLD_NAMES[n]]
    if (st, n) in lut:
        return lut[(st, n)]
    if (st, n + "city") in lut:          # independent city written without "city"
        return lut[(st, n + "city")]
    if n.endswith("city") and (st, n[:-4]) in lut:   # "X City" where the frame has the county
        return lut[(st, n[:-4])]
    return []


_TREE = None


def nearest_county(lat, lon, state: str | None = None) -> str | None:
    """Nearest county internal point (optionally restricted to a state) for points outside all polygons."""
    from scipy.spatial import cKDTree

    global _TREE
    g = frame()[0]
    if _TREE is None:
        _TREE = {}
    key = state or "*"
    if key not in _TREE:
        sub = g if state is None or state not in set(g.state) else g[g.state == state]
        _TREE[key] = (cKDTree(to_ecef_km(sub.lat.values, sub.lon.values)), sub.county_fips.values)
    tree, fips = _TREE[key]
    _, i = tree.query(to_ecef_km([lat], [lon])[0])
    return str(fips[i])
