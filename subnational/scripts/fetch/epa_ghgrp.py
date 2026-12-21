"""EPA Greenhouse Gas Reporting Program (GHGRP) facility-level direct emissions -> county metrics + points.

Latest published reporting year is RY2023 (released Oct 2024; the EPA data-sets page and Envirofacts
had no RY2024 facility data when this was run). Uses the 'Direct Point Emitters' sheet of
ghgp_data_2023.xlsx (2023_data_summary_spreadsheets.zip). Basin-level onshore production / gathering
& boosting, transmission pipelines, LDCs, SF6 users and fuel suppliers are not facility points and are
excluded.

Run: python scripts/fetch/epa_ghgrp.py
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

SOURCE_ID = "epa_ghgrp"
RY = 2023
ZIP_URL = "https://www.epa.gov/system/files/other-files/2024-10/2023_data_summary_spreadsheets.zip"
UA = {"User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) "
                    "Chrome/124.0 Safari/537.36 aiz-landscape-pilot/0.1 (research)"}

HEAVY_SECTORS = ("Refineries", "Chemicals", "Minerals", "Metals", "Pulp and Paper")


def fetch() -> Path:
    d = raw_dir(SOURCE_ID)
    xl = d / f"ghgp_data_{RY}.xlsx"
    if not xl.exists():
        z = d / "2023_data_summary_spreadsheets.zip"
        if not z.exists():
            r = requests.get(ZIP_URL, headers=UA, timeout=300)
            r.raise_for_status()
            z.write_bytes(r.content)
        with zipfile.ZipFile(z) as zf:
            zf.extract(f"ghgp_data_{RY}.xlsx", d)
    return xl


def subsector(naics: str) -> str:
    n = naics or ""
    if n.startswith("324"):
        return "refining_petroleum_products"
    if n.startswith("325"):
        return "chemicals"
    if n.startswith("327") or n.startswith("2123") or n.startswith("21239"):
        return "minerals_cement_lime_glass"
    if n.startswith("331") or n.startswith("2122"):
        return "metals"
    if n.startswith("322") or n.startswith("321"):
        return "pulp_paper_wood"
    if n.startswith("311") or n.startswith("312"):
        return "food_beverage"
    return "other_manufacturing"


def classify(naics: str, sectors: str) -> str:
    n = naics or ""
    s = sectors or ""
    if n.startswith("2211"):
        return "power"
    if n[:3] in {"211", "213", "486"} or n.startswith("2212") or n.startswith("4247"):
        return "oil_gas"
    if n.startswith("562"):
        return "waste"
    if n[:2] in {"31", "32", "33"} or n[:4] in {"2122", "2123"}:  # incl. metal-ore / soda-ash / mineral processing
        return "industrial"
    if any(h in s for h in HEAVY_SECTORS):  # e.g. soda ash / ore processing coded to mining NAICS
        return "industrial"
    if "Power Plants" in s:
        return "power"
    if "Petroleum and Natural Gas Systems" in s:
        return "oil_gas"
    if "Waste" in s:
        return "waste"
    return "other"  # universities, hospitals, military bases, coal mines, commercial, government


def main() -> None:
    xl = fetch()
    df = pd.read_excel(xl, sheet_name="Direct Point Emitters", header=3, dtype={"Primary NAICS Code": str, "Zip Code": str})
    df.columns = [str(c).strip() for c in df.columns]
    df = df[df["Facility Id"].notna()].copy()
    df["naics"] = df["Primary NAICS Code"].fillna("").astype(str).str.replace(r"\.0$", "", regex=True)
    df["sectors"] = df["Industry Type (sectors)"].fillna("").astype(str)
    df["emis"] = pd.to_numeric(df["Total reported direct emissions"], errors="coerce").fillna(0.0)
    df["bio"] = pd.to_numeric(df["Biogenic CO2 emissions (metric tons)"], errors="coerce")
    df["cls"] = [classify(n, s) for n, s in zip(df.naics, df.sectors)]
    df["subsector"] = np.where(df.cls.eq("industrial"), df.naics.map(subsector), "")

    geo = counties()
    states = set(geo.state)
    df = df[df["State"].isin(states)].copy()  # drop territories (PR, GU, VI, AS, MP)
    df["county_fips"] = [county_of(float(a), float(o)) if pd.notna(a) and pd.notna(o) else None
                         for a, o in zip(df.Latitude, df.Longitude)]
    df["county_method"] = np.where(df.county_fips.notna(), "latlon_point_in_polygon", "")
    miss = df.county_fips.isna() & df.Latitude.notna()
    if miss.any():  # offshore platforms / coastal points -> nearest county centroid in the same state
        for st, idx in df[miss].groupby("State").groups.items():
            g = geo[geo.state == st]
            tree = cKDTree(to_ecef_km(g.lat, g.lon))
            _, j = tree.query(to_ecef_km(df.loc[idx, "Latitude"], df.loc[idx, "Longitude"]))
            df.loc[idx, "county_fips"] = g.county_fips.to_numpy()[j]
            df.loc[idx, "county_method"] = "nearest_county_centroid_same_state"

    pts = pd.DataFrame({
        "point_id": "ghgrp:" + df["Facility Id"].astype("int64").astype(str),
        "layer": "ghgrp_facility", "name": df["Facility Name"], "lat": df.Latitude, "lon": df.Longitude,
        "county_fips": df.county_fips, "state": df.State, "city": df.City, "frs_id": df["FRS Id"],
        "naics": df.naics, "industry_subparts": df["Industry Type (subparts)"], "industry_sectors": df.sectors,
        "aiz_class": df.cls, "industrial_subsector": df.subsector,
        "direct_emissions_tco2e": df.emis.round(1), "biogenic_co2_t": df.bio.round(1),
        "reporting_year": RY, "county_method": df.county_method,
    })
    write_points(SOURCE_ID, pts)

    ind = df[df.cls == "industrial"]
    pw = df[df.cls == "power"]
    fr = geo.county_fips
    note_ind = ("GHGRP RY2023 direct emissions (AR4 GWPs) of heavy-industry facilities: primary NAICS 31-33 "
                "(refineries, chemicals, cement/lime/glass, metals, pulp & paper, food, other manufacturing), metal-ore and "
                "non-metallic mineral processing (NAICS 2122/2123, e.g. soda ash, taconite), or a "
                "Refineries/Chemicals/Minerals/Metals/Pulp-and-Paper sector; excludes power plants (NAICS 2211), "
                "oil & gas production/processing/pipelines (211/213/486), landfills (562), institutions. "
                "Only facilities >= 25,000 tCO2e report, so 0 = no facility above threshold.")
    out = []

    def add(mid, s, unit, note):
        s = s.reindex(fr).fillna(0.0)
        out.append(pd.DataFrame({"county_fips": s.index, "metric_id": mid, "value": s.values.round(1), "unit": unit, "notes": note}))

    add("decarb_ghgrp_industrial_tco2e", ind.groupby("county_fips").emis.sum(), "tCO2e/yr", note_ind)
    add("decarb_ghgrp_industrial_n", ind.groupby("county_fips").size(), "facilities", note_ind)
    add("decarb_ghgrp_power_tco2e", pw.groupby("county_fips").emis.sum(), "tCO2e/yr",
        "GHGRP RY2023 direct emissions of power plants (primary NAICS 2211 or Power Plants sector without a manufacturing NAICS)")
    add("decarb_ghgrp_power_n", pw.groupby("county_fips").size(), "facilities", "GHGRP RY2023 reporting power plants")
    for sub, mid in [("refining_petroleum_products", "decarb_ghgrp_ind_refining_tco2e"),
                     ("chemicals", "decarb_ghgrp_ind_chemicals_tco2e"),
                     ("minerals_cement_lime_glass", "decarb_ghgrp_ind_minerals_tco2e"),
                     ("metals", "decarb_ghgrp_ind_metals_tco2e"),
                     ("pulp_paper_wood", "decarb_ghgrp_ind_pulp_paper_tco2e"),
                     ("food_beverage", "decarb_ghgrp_ind_food_tco2e"),
                     ("other_manufacturing", "decarb_ghgrp_ind_other_mfg_tco2e")]:
        add(mid, ind[ind.subsector == sub].groupby("county_fips").emis.sum(), "tCO2e/yr",
            f"GHGRP RY2023 heavy-industry direct emissions, subsector {sub} (by primary NAICS)")
    add("decarb_ghgrp_industrial_biogenic_co2_t", ind.groupby("county_fips").bio.sum(), "tCO2/yr",
        "Biogenic CO2 reported by heavy-industry facilities (mostly pulp mills, ethanol) - not in direct-emissions totals")
    m = pd.concat(out, ignore_index=True)
    m["vintage"] = f"RY{RY} (data as of 2024-08-16)"
    m["tag"] = "P"
    write_county_metrics(SOURCE_ID, m)

    write_source(
        SOURCE_ID,
        name="EPA Greenhouse Gas Reporting Program - facility-level summary data (Direct Point Emitters)",
        publisher="U.S. Environmental Protection Agency",
        url="https://www.epa.gov/ghgreporting/data-sets",
        license="Public domain (US Government work)",
        vintage=f"Reporting year {RY} (latest published; ghgp_data_2023.xlsx, data as of 2024-08-16)",
        tag="P",
        geography="facility points -> county by lat/lon point-in-polygon; points outside county polygons -> nearest county centroid in the same state",
        method=("Direct Point Emitters sheet; total reported direct emissions (tCO2e, AR4 GWPs). Classification by primary "
                "NAICS first: 2211 power; 211/213/486/2212/4247 oil & gas; 562 waste; 31-33 industrial; otherwise industrial "
                "if the facility's GHGRP sectors include Refineries/Chemicals/Minerals/Metals/Pulp and Paper (e.g. soda ash, ore "
                "processing), power if 'Power Plants', else other. NAICS 2122/2123 (metal ore, soda ash/borates, other minerals) are counted as industrial; coal mines (2121) are 'other'. Industrial subsectors from NAICS 324/325/327+2123/331+2122/"
                "321-322/311-312/other. Gas processing plants and compressor stations are oil & gas, not heavy industry. "
                "Territories dropped."),
        limitations=("RY2024 facility data were not published on the EPA data-sets page or Envirofacts when retrieved "
                     "(2026-11-13); RY2023 is used. EPA proposed (Sept 2025) to end GHGRP reporting for most source "
                     "categories; the repeal had not been finalized as of Nov 2026 but the RY2025 deadline was "
                     "extended (to Oct 30 2026 and reportedly Mar 10 2027), so future vintages are uncertain. "
                     "Only facilities >= 25,000 tCO2e/yr report; smaller manufacturers are invisible. Emissions are "
                     "attributed to the facility's primary NAICS (cogeneration at industrial sites counts as industrial). "
                     "Biogenic CO2 excluded from totals. Multi-county facilities are located at one reported point."),
    )
    print(df.cls.value_counts())
    print(df.groupby("cls").emis.sum().div(1e6).round(1))
    print(ind.groupby("subsector").emis.sum().div(1e6).round(1))
    print("county method:", df.county_method.value_counts().to_dict())
    print(m.groupby("metric_id").value.agg(["sum", lambda v: (v > 0).sum()]))


if __name__ == "__main__":
    main()
