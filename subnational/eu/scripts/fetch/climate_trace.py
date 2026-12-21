"""Heavy-industry emitters by NUTS3 from Climate TRACE assets -> data/interim/climate_trace__{points,nuts3}.csv.

source_id: climate_trace   (Phase 1 industrial-opportunity screen; US pilot: EPA GHGRP direct emitters)

The open European facility register with coordinates (EEA Industrial Emissions Portal / E-PRTR) was
unavailable (EEA services returned 503 on 2026-12-11), and the EU ETS registry gives operator contact
addresses, often a head office, not plant locations. Climate TRACE publishes geolocated asset-level
estimates under CC BY 4.0: every asset in its 'manufacturing' sector (steel, cement, lime, glass,
chemicals, petrochemicals, aluminium, other metals, pulp and paper, food, textiles) plus oil and gas
refining, CO2e (100-year GWP) for the reference year, located by point-in-polygon to NUTS3.

QA: country totals are compared with EU ETS verified emissions of industrial installations (all
activities except aviation, maritime and fuel combustion), written to climate_trace__qa_ets.csv. Climate
TRACE covers fewer chemical plants than the ETS, so NUTS3 totals understate chemical clusters.
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from eu_common import COUNTRIES, INTERIM, UA, log, nuts3_of, raw_dir, read_excel_safe, write_source  # noqa: E402

YEAR = 2024
API = "https://api.climatetrace.org/v6/assets"
ISO3 = {"DE": "DEU", "FR": "FRA", "IT": "ITA", "ES": "ESP", "PL": "POL", "NL": "NLD", "SE": "SWE", "CZ": "CZE",
        "AT": "AUT", "BE": "BEL", "PT": "PRT", "RO": "ROU", "HU": "HUN", "SK": "SVK", "FI": "FIN", "DK": "DNK"}
ETS_URL = ("https://climate.ec.europa.eu/document/download/53018483-62b3-499e-9ab9-b4a831cc44f4_en"
           "?filename=verified_emissions_2025_en.xlsx")
ETS_NONINDUSTRIAL = {1, 10, 20, 50}   # combustion (old/new codes), aviation, maritime


def fetch(cc: str, sector: str) -> list[dict]:
    fp = raw_dir("climate_trace") / f"{ISO3[cc]}_{sector}_{YEAR}.json"
    if fp.exists():
        return json.loads(fp.read_text(encoding="utf-8"))
    out, off = [], 0
    while True:
        r = requests.get(API, params={"countries": ISO3[cc], "sectors": sector, "year": YEAR, "limit": 1000,
                                      "offset": off}, headers={"User-Agent": UA}, timeout=180)
        r.raise_for_status()
        a = r.json().get("assets") or []
        out += a
        if len(a) < 1000:
            break
        off += 1000
    fp.write_text(json.dumps(out), encoding="utf-8")
    return out


def ets_qa(ct: pd.DataFrame) -> pd.DataFrame:
    fp = raw_dir("eu_ets") / "verified_emissions_2025_en.xlsx"
    if not fp.exists():
        fp.write_bytes(requests.get(ETS_URL, headers={"User-Agent": UA}, timeout=300).content)
    e = read_excel_safe(fp, sheet_name="data", header=2)
    col = f"VERIFIED_EMISSIONS_{YEAR}"
    e = e[e.REGISTRY_CODE.isin(COUNTRIES) & ~e.MAIN_ACTIVITY_TYPE_CODE.isin(ETS_NONINDUSTRIAL)]
    e[col] = pd.to_numeric(e[col], errors="coerce")
    ets = e.groupby("REGISTRY_CODE")[col].sum() / 1e6
    ctc = ct.groupby("country").tco2e.sum() / 1e6
    qa = pd.DataFrame({"climate_trace_mt": ctc, "ets_industrial_mt": ets}).round(1)
    qa["ratio"] = (qa.climate_trace_mt / qa.ets_industrial_mt).round(2)
    qa.index.name = "country"
    return qa.reset_index()


def main() -> None:
    rows = []
    for cc in COUNTRIES:
        for sector in ("manufacturing", "fossil-fuel-operations"):
            for a in fetch(cc, sector):
                if sector == "fossil-fuel-operations" and a.get("Sector") != "oil-and-gas-refining":
                    continue
                es = [x for x in (a.get("EmissionsSummary") or []) if x.get("Gas") == "co2e_100yr"]
                q = es[0].get("EmissionsQuantity") if es else None
                g = (a.get("Centroid") or {}).get("Geometry") or [None, None]
                rows.append({"asset_id": a["Id"], "name": a.get("Name"), "country": cc, "sector": a.get("Sector"),
                             "asset_type": a.get("AssetType"), "tco2e": q, "lon": g[0], "lat": g[1]})
        log(f"{cc}: {sum(r['country'] == cc for r in rows)} assets")
    pts = pd.DataFrame(rows).dropna(subset=["lat", "lon"])
    pts["tco2e"] = pd.to_numeric(pts.tco2e, errors="coerce").fillna(0)
    pts["nuts3"] = nuts3_of(pts.lat.values, pts.lon.values)
    unloc = pts.nuts3.isna()
    log(f"assets {len(pts)}, {pts.tco2e.sum()/1e6:.0f} Mt CO2e; not located in a pilot NUTS3: {unloc.sum()} "
        f"({pts.loc[unloc, 'tco2e'].sum()/1e6:.1f} Mt)")
    pts.to_csv(INTERIM / "climate_trace__points.csv", index=False)
    n3 = pts[~unloc].groupby("nuts3").agg(industrial_tco2e=("tco2e", "sum"), industrial_assets_n=("asset_id", "count"))
    n3.reset_index().to_csv(INTERIM / "climate_trace__nuts3.csv", index=False)
    qa = ets_qa(pts)
    qa.to_csv(INTERIM / "climate_trace__qa_ets.csv", index=False)
    print(qa.to_string(index=False))
    write_source("climate_trace", name="Climate TRACE asset-level emissions: manufacturing and oil & gas refining",
                 publisher="Climate TRACE", url="https://api.climatetrace.org/v6/assets",
                 license="CC BY 4.0 (Climate TRACE)", vintage=f"{YEAR} estimates (API v6)", tag="P",
                 geography="assets -> NUTS3", method=__doc__.strip().split("\n\n")[2],
                 limitations="Modelled estimates, not reported emissions; chemical plants are under-covered. "
                             "QA against EU ETS verified emissions in climate_trace__qa_ets.csv.")


if __name__ == "__main__":
    main()
