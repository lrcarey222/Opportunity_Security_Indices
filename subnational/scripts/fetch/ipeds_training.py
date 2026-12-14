"""IPEDS training institutions and technical completions (People readiness).

Source: NCES Integrated Postsecondary Education Data System, complete data files
(https://nces.ed.gov/ipeds/datacenter/data/): institutional characteristics HD<year>.zip and
completions by CIP C<year>_A.zip. The newest year published as a complete file is used.

County metrics
  people_community_colleges_n        public 2-year colleges, public less-than-2-year technical centres and public
                                     "4-year" colleges that are associate-dominant (Carnegie 2025 IC Associate /
                                     Associate-Baccalaureate classes, or 2021 basic class 14)
  people_research_universities_n     Carnegie 2025 research designation R1 or R2 (any control)
  people_skilled_trades_completions  sub-baccalaureate awards (certificates + associate's) in CIP 15 engineering
                                     technologies, 46 construction trades, 47 mechanic & repair, 48 precision
                                     production, all Title IV institutions (incl. private for-profit trade schools)
  people_engineering_completions     all awards in CIP 14 engineering, all institutions
Point layer 'training_institution': community/technical colleges and R1/R2 universities.

Outputs: data/interim/ipeds_training__county_metrics.csv, __points.csv, __source.json
"""
from __future__ import annotations

import sys
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
import requests
from scipy.spatial import cKDTree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, county_of, raw_dir, to_ecef_km, write_county_metrics, write_points, write_source  # noqa: E402

SOURCE_ID = "ipeds_training"
BASE = "https://nces.ed.gov/ipeds/datacenter/data/"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
YEARS = [2025, 2024, 2023]
TRADES_CIP2 = {"15", "46", "47", "48"}
SUBBACC = {"1", "2", "3", "4", "20", "21"}  # certificates < 4 yrs and associate's degrees
PUBLIC_4YR_ASSOC_IC = {"1", "2", "3", "4", "11", "12", "13"}  # Carnegie 2025 institutional classes, associate-led
NON_STATES = {"PR", "GU", "VI", "AS", "MP", "FM", "MH", "PW"}


def get_zip(name: str) -> Path | None:
    p = raw_dir(SOURCE_ID) / f"{name}.zip"
    if p.exists() and p.stat().st_size > 10_000:
        return p
    for attempt in range(3):
        try:
            r = requests.get(BASE + f"{name}.zip", headers=UA, timeout=300)
            if r.status_code == 404:
                return None
            r.raise_for_status()
            p.write_bytes(r.content)
            return p
        except requests.RequestException as e:
            print(f"  attempt {attempt+1} {name}: {e}")
    return None


def read_zip_csv(p: Path) -> pd.DataFrame:
    z = zipfile.ZipFile(p)
    names = [n for n in z.namelist() if n.lower().endswith(".csv")]
    # NCES sometimes ships a revised '_rv' file alongside the original: prefer it
    name = sorted(names, key=lambda n: ("_rv" not in n.lower(), n))[0]
    d = pd.read_csv(z.open(name), dtype=str, encoding="latin-1")
    d.columns = [c.replace("﻿", "").replace("ï»¿", "").strip() for c in d.columns]
    return d


def main() -> None:
    year = next(y for y in YEARS if get_zip(f"HD{y}") is not None and get_zip(f"C{y}_A") is not None)
    hd = read_zip_csv(get_zip(f"HD{year}"))
    comp = read_zip_csv(get_zip(f"C{year}_A"))
    print(f"IPEDS {year}: HD {len(hd)} institutions, completions {len(comp)} rows")

    geo = counties()
    frame = pd.Index(geo.county_fips)
    hd = hd[(hd.CYACTIVE == "1") & ~hd.SECTOR.isin(["0", "99"]) & ~hd.STABBR.isin(NON_STATES)].copy()
    hd["lat"] = pd.to_numeric(hd.LATITUDE, errors="coerce")
    hd["lon"] = pd.to_numeric(hd.LONGITUD, errors="coerce")

    # county: point-in-polygon (handles Connecticut planning regions), else IPEDS COUNTYCD, else nearest centroid
    hd["county_fips"] = [county_of(a, b) if pd.notna(a) and pd.notna(b) else None for a, b in zip(hd.lat, hd.lon)]
    cc = hd.COUNTYCD.fillna("").str.zfill(5)
    fill = hd.county_fips.isna() & cc.isin(frame)
    hd.loc[fill, "county_fips"] = cc[fill]
    need = hd.county_fips.isna() & hd.lat.notna()
    if need.any():
        tree = cKDTree(to_ecef_km(geo.lat.values, geo.lon.values))
        _, idx = tree.query(to_ecef_km(hd.loc[need, "lat"].values, hd.loc[need, "lon"].values))
        hd.loc[need, "county_fips"] = geo.county_fips.values[idx]
    print(f"county assignment: {hd.county_fips.notna().sum()}/{len(hd)} "
          f"(point-in-polygon {(~fill & ~need & hd.county_fips.notna()).sum()}, COUNTYCD {fill.sum()}, nearest {need.sum()})")
    hd = hd[hd.county_fips.notna()]

    # institution types
    public = hd.CONTROL == "1"
    is_cc = public & (hd.SECTOR.isin(["4", "7"]) | ((hd.SECTOR == "1") & (hd.CARNEGIEIC.isin(PUBLIC_4YR_ASSOC_IC)
                                                                         | (hd.C21BASIC == "14"))))
    is_ru = hd.CARNEGIERSCH.isin(["1", "2"])
    hd["subtype"] = np.select(
        [is_ru & (hd.CARNEGIERSCH == "1"), is_ru, hd.SECTOR == "4", hd.SECTOR == "7", is_cc],
        ["R1", "R2", "public_2yr", "public_lt2yr_technical_centre", "public_4yr_associate_dominant"], "")
    hd["type"] = np.where(is_ru, "research_university", np.where(is_cc, "community_technical_college", ""))

    # completions: first major only, drop the CIP '99' grand total
    c = comp[(comp.MAJORNUM == "1") & (comp.CIPCODE != "99")].copy()
    c["n"] = pd.to_numeric(c.CTOTALT, errors="coerce").fillna(0)
    c["cip2"] = c.CIPCODE.str.split(".").str[0].str.zfill(2)
    c["subbacc"] = c.AWLEVEL.isin(SUBBACC)
    by = pd.DataFrame({
        "trades_subbacc": c[c.cip2.isin(TRADES_CIP2) & c.subbacc].groupby("UNITID").n.sum(),
        "trades_all": c[c.cip2.isin(TRADES_CIP2)].groupby("UNITID").n.sum(),
        "engineering": c[c.cip2 == "14"].groupby("UNITID").n.sum(),
        "total": c.groupby("UNITID").n.sum(),
    }).fillna(0)
    hd = hd.merge(by, left_on="UNITID", right_index=True, how="left")
    hd[by.columns] = hd[by.columns].fillna(0)
    unmatched = set(by.index) - set(hd.UNITID)
    print(f"completions: {by.total.sum():,.0f} first-major awards; {len(unmatched)} reporting units not in the "
          f"50-state active frame ({by.loc[list(unmatched)].total.sum():,.0f} awards)")

    vint = f"IPEDS {year} (academic year {year-1}-{str(year)[2:]}; HD{year}, C{year}_A)"
    agg = hd.groupby("county_fips")
    metrics = {
        "people_community_colleges_n": (agg.apply(lambda g: (g.type == "community_technical_college").sum()),
                                        "institutions",
                                        "Public 2-year colleges, public <2-year technical centres and associate-dominant "
                                        "public 4-year colleges (IPEDS reporting units; multi-campus districts may report once)"),
        "people_research_universities_n": (agg.apply(lambda g: (g.type == "research_university").sum()),
                                           "institutions", "Carnegie 2025 research designation R1 or R2, any control"),
        "people_skilled_trades_completions": (agg.trades_subbacc.sum(), "awards",
                                              "Sub-baccalaureate awards (certificates + associate's), first major, CIP 15/46/47/48, "
                                              "all Title IV institutions incl. private for-profit; counted at the reporting campus"),
        "people_engineering_completions": (agg.engineering.sum(), "awards",
                                           "All awards (mostly bachelor's+) in CIP 14 engineering, first major, all institutions"),
    }
    rows = []
    for mid, (s, unit, note) in metrics.items():
        s = s.reindex(frame).fillna(0)  # IPEDS is a census of Title IV institutions: no institution -> 0
        rows.append(pd.DataFrame({"county_fips": frame, "metric_id": mid, "value": s.values, "unit": unit,
                                  "vintage": vint, "tag": "P", "notes": note}))
    out = pd.concat(rows, ignore_index=True)
    print(write_county_metrics(SOURCE_ID, out), len(out))
    print(out.groupby("metric_id").value.agg(["sum", "max", lambda v: (v > 0).sum()]))

    pts = hd[hd.type != ""].copy()
    pts = pd.DataFrame({
        "point_id": "ipeds_" + pts.UNITID, "layer": "training_institution", "name": pts.INSTNM,
        "lat": pts.lat, "lon": pts.lon, "county_fips": pts.county_fips, "type": pts.type, "subtype": pts.subtype,
        "unitid": pts.UNITID, "city": pts.CITY, "state": pts.STABBR, "sector": pts.SECTOR,
        "carnegie_ic_2025": pts.CARNEGIEIC, "carnegie_research_2025": pts.CARNEGIERSCH,
        "land_grant": (pts.LANDGRNT == "1").astype(int), "system": pts.F1SYSNAM.replace("-2", ""),
        "skilled_trades_subbacc_completions": pts.trades_subbacc, "skilled_trades_all_completions": pts.trades_all,
        "engineering_completions": pts.engineering, "total_completions": pts.total,
    })
    print(write_points(SOURCE_ID, pts), len(pts), pts.groupby(["type", "subtype"]).size().to_dict())

    write_source(
        SOURCE_ID,
        name="IPEDS institutional characteristics and completions by CIP",
        publisher="US Department of Education, National Center for Education Statistics (NCES)",
        url=f"{BASE}HD{year}.zip ; {BASE}C{year}_A.zip",
        license="Public domain (US Government work)",
        vintage=vint,
        tag="P",
        geography="Institution points (lat/lon) assigned to 2023 counties by point-in-polygon; 50 states + DC",
        method=(
            "Active institutions (CYACTIVE=1, excluding administrative units) in the 50 states + DC. County from "
            "point-in-polygon on IPEDS lat/lon (handles Connecticut planning regions), else COUNTYCD, else nearest "
            "county centroid. Community/technical colleges: public (CONTROL=1) and SECTOR 4 (2-year) or 7 "
            "(<2-year, mostly career-technical centres) or SECTOR 1 with an associate-led Carnegie 2025 "
            "institutional class (IC 1-4, 11-13) or 2021 basic class 14. Research universities: Carnegie 2025 "
            "research designation R1/R2 (CARNEGIERSCH 1-2). Completions: C_A file, first major only, CIP grand "
            "total '99' dropped; skilled trades = CIP 15, 46, 47, 48 at award levels 1, 2, 3, 4, 20, 21 "
            "(certificates and associate's); engineering = CIP 14 all levels. Counties without institutions = 0."),
        limitations=(
            "IPEDS covers Title IV institutions only: non-credit workforce training, union/JATC apprenticeship "
            "classroom instruction, employer academies and many short-term industry certifications are missing, "
            "so trades training capacity is understated (more so where community colleges deliver it non-credit). "
            "Completions are reported by the reporting unit, so multi-campus districts and systems (e.g. Ivy Tech, "
            "some state technical college systems) appear at the main campus county; institution counts are "
            "reporting units, not campuses. Online completions are attributed to the institution's home county. "
            "Completions measure supply of new credentials, not retention in the local labour market. Program "
            "quality, employer alignment and capacity to scale need workforce-board/college engagement (S)."),
    )


if __name__ == "__main__":
    main()
