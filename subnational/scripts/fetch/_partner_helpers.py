"""Helpers shared by the partner/community fetch scripts (state_policy, federal_place_programs,
energy_communities, ej_index, eda_edd, partner_research). Kept here rather than in common.py,
which other agents read concurrently."""
from __future__ import annotations

import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, county_of, to_ecef_km  # noqa: E402

UA = "aiz-landscape-pilot/0.1 (research)"
BROWSER_UA = ("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 "
              "(KHTML, like Gecko) Chrome/126.0 Safari/537.36")

# Old county FIPS -> current county FIPS (one-to-many splits included). Connecticut follows the
# reverse of build_geography.PEA_LOOKUP_ALIAS (each 2022 planning region <- the old county holding
# most of it), so every planning region inherits the value of its dominant old county.
OLD_TO_NEW = {
    "02261": ["02063", "02066"],
    "02270": ["02158"],
    "46113": ["46102"],
    "51515": ["51019"],
    "09001": ["09120", "09190"],
    "09003": ["09110"],
    "09005": ["09160"],
    "09007": ["09130"],
    "09009": ["09140", "09170"],
    "09011": ["09180"],
    "09015": ["09150"],
    "09013": [],  # Tolland: no planning region is majority-Tolland; its tracts are dropped in rate re-keys
}


def download(url: str, path: Path, browser: bool = False, timeout: int = 300, tries: int = 3) -> Path:
    """Cached download: reuse path if it exists and is non-empty."""
    if path.exists() and path.stat().st_size > 0:
        return path
    path.parent.mkdir(parents=True, exist_ok=True)
    last = None
    for i in range(tries):
        try:
            r = requests.get(url, headers={"User-Agent": BROWSER_UA if browser else UA}, timeout=timeout, stream=True)
            r.raise_for_status()
            tmp = path.with_suffix(path.suffix + ".part")
            with open(tmp, "wb") as f:
                for chunk in r.iter_content(1 << 20):
                    f.write(chunk)
            tmp.replace(path)
            return path
        except Exception as e:  # noqa: BLE001
            last = e
            time.sleep(2 * (i + 1))
    raise RuntimeError(f"download failed {url}: {last}")


def county_frame() -> pd.DataFrame:
    return counties()


def assign_county(lat, lon) -> str | None:
    """County containing the point, else the nearest county internal point (offshore etc.)."""
    if lat is None or lon is None or pd.isna(lat) or pd.isna(lon):
        return None
    f = county_of(float(lat), float(lon))
    if f:
        return f
    from scipy.spatial import cKDTree

    c = counties()
    tree = cKDTree(to_ecef_km(c.lat.values, c.lon.values))
    d, i = tree.query(to_ecef_km([lat], [lon]))
    return c.county_fips.iloc[int(i[0])] if d[0] < 60 else None


def rekey_rate(df: pd.DataFrame, fips_col: str, num_col: str, den_col: str) -> pd.DataFrame:
    """Re-key county numerator/denominator pairs from old FIPS to the current frame.
    Renames and merges (02270, 46113, 51515) are summed. Splits (02261, Connecticut) give each
    new county the old county's rate; the numerator is then rescaled to the new county's
    population (approximation, flagged in `rekeyed`)."""
    pop = counties().set_index("county_fips")["population"]
    out = []
    for _, r in df.iterrows():
        f = r[fips_col]
        if f in OLD_TO_NEW:
            news = OLD_TO_NEW[f]
            if len(news) == 1 and not f.startswith("09") and f != "02261":
                out.append({fips_col: news[0], num_col: r[num_col], den_col: r[den_col], "rekeyed": "renamed"})
            else:
                rate = r[num_col] / r[den_col] if r[den_col] else np.nan
                for n in news:
                    p = float(pop.get(n, np.nan))
                    out.append({fips_col: n, num_col: rate * p, den_col: p, "rekeyed": f"split from {f}"})
        else:
            out.append({fips_col: f, num_col: r[num_col], den_col: r[den_col], "rekeyed": ""})
    o = pd.DataFrame(out)
    return (o.groupby(fips_col, as_index=False)
             .agg({num_col: "sum", den_col: "sum", "rekeyed": lambda s: ";".join(sorted({x for x in s if x}))}))


def rekey_flag(fips: pd.Series) -> pd.Series:
    """Map a set of old FIPS (flags) to current FIPS: splits propagate the flag to every new county."""
    out = []
    for f in fips:
        out.extend(OLD_TO_NEW.get(f, [f]))
    return pd.Series(sorted(set(out)), dtype=str)


def long_metrics(df: pd.DataFrame, value_cols: dict, vintage: str, tag: str, notes: dict | None = None) -> pd.DataFrame:
    """Wide county frame -> long metrics rows. value_cols: {column: (metric_id, unit)}."""
    notes = notes or {}
    rows = []
    for col, (mid, unit) in value_cols.items():
        sub = df[["county_fips", col]].dropna()
        rows.append(pd.DataFrame({"county_fips": sub.county_fips, "metric_id": mid, "value": sub[col].values,
                                  "unit": unit, "vintage": vintage, "tag": tag, "notes": notes.get(mid, "")}))
    return pd.concat(rows, ignore_index=True)
