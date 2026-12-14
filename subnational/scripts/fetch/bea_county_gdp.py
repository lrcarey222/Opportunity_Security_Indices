"""BEA GDP by county and industry (CAGDP2 current dollars, CAGDP9 real chained 2017 dollars) -> county metrics.

Reads the cached zips in place from the readiness system (../Electro-Industrial-Geos/data/raw_cache/bea);
falls back to downloading them from apps.bea.gov into data/raw/bea_county_gdp/ if the cache is absent.

Run: python scripts/fetch/bea_county_gdp.py
"""
from __future__ import annotations

import re
import sys
import zipfile
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, counties, raw_dir, write_county_metrics, write_source  # noqa: E402

SOURCE_ID = "bea_county_gdp"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
LATEST, BASE = 2024, 2019
# Old county codes BEA may still use -> current frame counties (share by population)
OLD_CODES = {"02261": ["02063", "02066"], "02270": ["02158"], "46113": ["46102"], "51515": ["51019"]}
CT_OLD = {f"090{c:02d}" for c in range(1, 16, 2)}


def zip_path(table: str) -> Path:
    p = EIG / "data/raw_cache/bea" / f"{table}.zip"
    if p.exists():
        return p
    q = raw_dir(SOURCE_ID) / f"{table}.zip"
    if not q.exists():
        r = requests.get(f"https://apps.bea.gov/regional/zip/{table}.zip", headers=UA, timeout=600)
        r.raise_for_status()
        q.write_bytes(r.content)
    return q


def read_table(table: str) -> pd.DataFrame:
    with zipfile.ZipFile(zip_path(table)) as z:
        name = next(n for n in z.namelist() if "ALL_AREAS" in n)
        df = pd.read_csv(z.open(name), dtype=str, encoding="latin1")
    df = df[df.LineCode.notna()].copy()
    df["GeoFIPS"] = df.GeoFIPS.str.strip().str.strip('"').str.strip()
    df["GeoName"] = df.GeoName.str.strip()
    df["LineCode"] = df.LineCode.str.strip()
    return df


def component_map(names: pd.DataFrame, geo: pd.DataFrame) -> dict[str, list[str]]:
    """BEA combined areas (Virginia county + independent cities, Maui + Kalawao) -> component county FIPS."""
    out = {}
    for _, r in names.iterrows():
        f, nm = r.GeoFIPS, r.GeoName
        if "+" not in nm:
            continue
        st = f[:2]
        body = re.sub(r",\s*[A-Z]{2}\*?$", "", nm).strip()
        parts = [p.strip() for p in re.split(r"\s*\+\s*|\s*,\s*", body) if p.strip()]
        g = geo[geo.state_fips.astype(str).str.zfill(2) == st]
        comps = []
        for k, p in enumerate(parts):
            base = re.sub(r"\s+City$", "", p)
            cands = ([f"{p} County", f"{base} city", f"{base} County"] if k == 0
                     else [f"{base} city", f"{p} County", f"{base} County"]) + [p]
            hit = next((g.county_fips[g.county_name == c].iloc[0] for c in cands if (g.county_name == c).any()), None)
            if hit is None:
                raise ValueError(f"cannot resolve '{p}' in BEA area {f} {nm}")
            comps.append(hit)
        out[f] = comps
    return out


def to_county(series: pd.Series, combos: dict, geo: pd.DataFrame, level: bool) -> tuple[pd.Series, set]:
    """Map a BEA-area series onto frame counties. Levels split by population share; rates copied."""
    pop = geo.set_index("county_fips").population.astype(float)
    frame = set(geo.county_fips)
    vals, split = {}, set()
    for f, v in series.items():
        if f in frame:
            vals[f] = v
            continue
        comps = combos.get(f) or OLD_CODES.get(f)
        if comps is None:
            continue
        w = pop.reindex(comps).fillna(0)
        w = w / w.sum() if w.sum() > 0 else pd.Series(1 / len(comps), index=comps)
        for c in comps:
            vals[c] = v * w[c] if level else v
            split.add(c)
    return pd.Series(vals, dtype=float), split


def main() -> None:
    geo = counties()
    c2 = read_table("CAGDP2")
    c9 = read_table("CAGDP9")
    frame = set(geo.county_fips)
    county_rows = c2[(c2.GeoFIPS.str.len() == 5) & ~c2.GeoFIPS.str.endswith("000")]
    names = county_rows[["GeoFIPS", "GeoName"]].drop_duplicates()
    combos = component_map(names, geo)
    covered = set(names.GeoFIPS) & frame | {c for v in combos.values() for c in v} | {c for v in OLD_CODES.values() for c in v}
    ct_new = sorted(f for f in names.GeoFIPS if f.startswith("091"))
    print(f"BEA county areas {len(names)}; combos {len(combos)}; CT planning regions present: {len(ct_new)}; "
          f"frame counties uncovered: {sorted(frame - covered)[:10]}")

    def pick(df, line, year):
        s = df[df.LineCode == line].set_index("GeoFIPS")[str(year)].str.strip()
        sup = s[~s.str.match(r"^-?[\d.]+$")]
        return pd.to_numeric(s, errors="coerce"), sup

    mfg, mfg_sup = pick(c2, "12", LATEST)
    tot, _ = pick(c2, "1", LATEST)
    r_now, r_sup_now = pick(c9, "12", LATEST)
    r_base, r_sup_base = pick(c9, "12", BASE)
    areas = names.GeoFIPS
    mfg, tot, r_now, r_base = (s.reindex(areas) for s in (mfg, tot, r_now, r_base))
    print("suppressed mfg GDP cells (latest):", mfg_sup.reindex(areas).dropna().value_counts().to_dict())

    vint_c, vint_r = f"{LATEST} (CAGDP2, BEA file dated 2026-01-29)", f"{BASE}-{LATEST} (CAGDP9, chained 2017$)"
    out = []

    def add(mid, s, unit, vint, note, level):
        s = s.dropna()
        v, split = to_county(s, combos, geo, level)
        notes = pd.Series(note, index=v.index)
        notes[notes.index.isin(split)] = note + ("; BEA combined area split to component counties by 2023 population share"
                                                  if level else "; value of BEA combined area applied to each component county")
        out.append(pd.DataFrame({"county_fips": v.index, "metric_id": mid, "value": v.values, "unit": unit,
                                 "vintage": vint, "notes": notes.values}))

    add("comp_mfg_gdp_musd", mfg / 1000, "USD million (current)", vint_c,
        "BEA CAGDP2 line 12 Manufacturing GDP; (D)-suppressed counties omitted", True)
    add("ctx_gdp_total_musd", tot / 1000, "USD million (current)", vint_c, "BEA CAGDP2 line 1 All-industry GDP", True)
    share = (100 * mfg / tot).where(tot > 0)
    add("comp_mfg_gdp_share", share, "percent", vint_c,
        "Manufacturing share of county GDP (current $); aggregate as sum(comp_mfg_gdp_musd)/sum(ctx_gdp_total_musd)", False)
    growth = (100 * (r_now / r_base - 1)).where(r_base > 0)
    add("comp_mfg_gdp_growth_5yr_pct", growth, "percent", vint_r,
        f"Real manufacturing GDP growth {BASE}-{LATEST} (CAGDP9 line 12, chained 2017$); omitted where either year is (D) "
        "or base <= 0; aggregate from comp_mfg_real_gdp_* levels (chained-dollar sums are approximate)", False)
    add(f"comp_mfg_real_gdp_{BASE}_musd", r_base / 1000, "USD million (chained 2017$)", vint_r,
        "BEA CAGDP9 line 12 real manufacturing GDP, base year", True)
    add(f"comp_mfg_real_gdp_{LATEST}_musd", r_now / 1000, "USD million (chained 2017$)", vint_r,
        "BEA CAGDP9 line 12 real manufacturing GDP, latest year", True)
    m = pd.concat(out, ignore_index=True)
    m = m[m.county_fips.isin(frame)]
    m["value"] = m.value.round(4)
    m["tag"] = "P"
    write_county_metrics(SOURCE_ID, m)

    # state residual of suppressed manufacturing GDP (context for the gap)
    st = c2[(c2.LineCode == "12") & c2.GeoFIPS.str.endswith("000") & c2.GeoFIPS.str[:2].between("01", "56")].set_index("GeoFIPS")[str(LATEST)]
    st = pd.to_numeric(st, errors="coerce") / 1000
    disclosed = (mfg / 1000).groupby(mfg.index.str[:2]).sum()
    resid = (st.groupby(st.index.str[:2]).sum() - disclosed).clip(lower=0)
    tot_res = float(resid.sum())
    print(f"Manufacturing GDP in suppressed counties (state minus disclosed): ${tot_res/1000:,.1f}B of ${st.sum()/1000:,.1f}B")

    n_sup = int(mfg_sup.reindex(areas).notna().sum())
    write_source(
        SOURCE_ID,
        name="BEA GDP by county and metropolitan area: CAGDP2 (current $) and CAGDP9 (real, chained 2017 $)",
        publisher="U.S. Bureau of Economic Analysis",
        url="https://apps.bea.gov/regional/downloadzip.htm",
        license="Public domain (US Government work)",
        vintage=f"{LATEST} (BEA files dated 2026-01-29; real growth {BASE}-{LATEST})",
        tag="P",
        geography=f"county ({len(names)} BEA areas; {len(combos)} combined areas split to components)",
        method=("Manufacturing = line 12. Levels in USD million. Share = manufacturing / all-industry GDP (current $). "
                f"5-yr growth = real manufacturing GDP {LATEST} vs {BASE}. BEA combined areas (Virginia counties merged with "
                "independent cities, Maui + Kalawao) are split to component counties by 2023 population share for levels; "
                "rates are copied to each component. Old county codes (if present) mapped to successors."),
        limitations=(f"{n_sup} county manufacturing GDP cells are suppressed ((D)) in {LATEST}; those counties have no "
                     f"comp_mfg_gdp_musd row (about ${tot_res/1000:,.0f}B of manufacturing GDP nationally sits in suppressed "
                     "counties). Suppression is concentrated in small and single-plant counties, so it is not missing at random. "
                     "Population-share splitting of Virginia combined areas is an approximation (plants are not where people "
                     "live). Real chained-dollar values are not strictly additive. GDP is by place of production; "
                     "large single plants can make small-county growth rates volatile - interpret growth for counties with "
                     "small manufacturing bases with care."),
    )
    print(m.groupby("metric_id").value.describe()[["count", "mean", "50%", "max"]])


if __name__ == "__main__":
    main()
