"""Clean Investment Monitor (Rhodium Group / MIT CEEPR) facility metadata -> county metrics + point layer.

Reads the 2026-Q2 facility file in place from the readiness system (common.EIG); nothing is copied.
Point layer 'cim_facility' keeps every facility (all segments and statuses). County metrics cover the
clean-manufacturing segment and the industrial-decarbonization part of 'Energy and Industry'
(hydrogen, clean fuels / SAF, carbon management, cement, iron & steel, pulp & paper); utility-scale
power generation and storage (Decarb_Sector == 'Power') are excluded from the metrics.

Run: python scripts/fetch/cim_facilities.py
"""
from __future__ import annotations

import sys
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, county_of, counties, to_ecef_km, write_county_metrics, write_points, write_source  # noqa: E402

SOURCE_ID = "cim_facilities"
SRC = EIG / "data/raw/clean_investment_monitor_q3_2026/manufacturing_energy_and_industry_facility_metadata.csv"
OLD_GEOIDS = {"02261", "02270", "46113", "51515"}  # renamed/merged counties (CT handled by state prefix)
CANCELLED = "Canceled prior to operation"
PIPELINE = {"Announced", "Under Construction"}
INDUSTRY_SECTORS = {"Industry", "Carbon Removal", "Transport"}  # non-power Energy & Industry


def read_cim() -> tuple[pd.DataFrame, str]:
    head = SRC.read_text(encoding="utf-8", errors="replace").splitlines()[:5]
    version = next((ln.split(",")[1] for ln in head if ln.startswith("version:")), "unknown")
    d = pd.read_csv(SRC, skiprows=5, dtype={"county_2020_geoid": str})
    return d, version


def assign_county(d: pd.DataFrame) -> pd.DataFrame:
    geo = counties()
    valid = set(geo.county_fips)
    g = d["county_2020_geoid"].dropna().astype(str).str.split(".").str[0].str.zfill(5)
    d["county_fips"] = g.reindex(d.index)
    d["county_method"] = "cim_geoid"
    need = d.county_fips.isna() | d.county_fips.str.startswith("09") | d.county_fips.isin(OLD_GEOIDS) \
        | ~d.county_fips.isin(valid)
    for i in d.index[need]:
        f = county_of(float(d.at[i, "Latitude"]), float(d.at[i, "Longitude"]))
        d.at[i, "county_fips"] = f
        d.at[i, "county_method"] = "latlon_point_in_polygon"
    miss = d.county_fips.isna()
    if miss.any():  # offshore / outside polygons -> nearest county centroid
        tree = cKDTree(to_ecef_km(geo.lat, geo.lon))
        _, idx = tree.query(to_ecef_km(d.loc[miss, "Latitude"], d.loc[miss, "Longitude"]))
        d.loc[miss, "county_fips"] = geo.county_fips.to_numpy()[idx]
        d.loc[miss, "county_method"] = "nearest_county_centroid"
    return d


def main() -> None:
    d, version = read_cim()
    d = assign_county(d)
    d["capex"] = pd.to_numeric(d["Estimated_Total_Facility_CAPEX"], errors="coerce")
    d["ann_date"] = pd.to_datetime(d["Announcement_Date"], format="%m/%d/%y", errors="coerce")
    seg_mfg = d.Segment.eq("Manufacturing")
    seg_ind = d.Segment.eq("Energy and Industry") & (
        d.Decarb_Sector.isin(INDUSTRY_SECTORS) | (d.Technology.eq("Carbon Management") & d.Decarb_Sector.isna()))
    scope = seg_mfg | seg_ind  # clean manufacturing + industrial decarbonization (no utility-scale power)
    st = d.Current_Facility_Status
    live = ~st.isin([CANCELLED, "Retired"])
    d["metric_scope"] = np.select([seg_mfg, seg_ind], ["clean_tech_manufacturing", "industrial_decarbonization"],
                                  "power_generation_storage")

    # ---- point layer (all facilities, all statuses) ----
    pts = pd.DataFrame({
        "point_id": "cim:" + d["unique_id"].astype(str),
        "layer": "cim_facility",
        "name": d["Company"].astype(str) + " - " + d["Technology"].astype(str) + " (" + d["Subcategory"].astype(str) + ")",
        "lat": d["Latitude"], "lon": d["Longitude"], "county_fips": d["county_fips"],
        "company": d["Company"], "segment": d["Segment"], "decarb_sector": d["Decarb_Sector"],
        "technology": d["Technology"], "subcategory": d["Subcategory"], "project_type": d["Project_Type"],
        "status": st, "capex_musd_2024": d["capex"].round(3), "announcement_date": d["ann_date"].dt.date,
        "metric_scope": d["metric_scope"], "latlon_valid": d["LatLon_Valid"], "county_method": d["county_method"],
    })
    write_points(SOURCE_ID, pts)

    # ---- county metrics ----
    geo = counties()
    since22 = d.ann_date >= pd.Timestamp("2022-01-01")
    defs = [
        ("decarb_cim_mfg_capex_musd", seg_mfg & live, "capex", "USD million (2024$)",
         "CIM Manufacturing segment, statuses Operating + Under Construction + Announced (cancelled and retired excluded)"),
        ("decarb_cim_mfg_n", seg_mfg & live, "n", "facilities",
         "CIM Manufacturing facilities, Operating + Under Construction + Announced"),
        ("decarb_cim_energy_industry_capex_musd", seg_ind & live, "capex", "USD million (2024$)",
         "CIM Energy & Industry facilities outside the Power sector: hydrogen, clean fuels/SAF, carbon management/DAC, cement, iron & steel, pulp & paper; live statuses"),
        ("decarb_cim_energy_industry_n", seg_ind & live, "n", "facilities",
         "CIM industrial-decarbonization facilities (as above), live statuses"),
        ("comp_cim_announced_since_2022_capex_musd", scope & live & since22, "capex", "USD million (2024$)",
         "Manufacturing + industrial decarbonization facilities announced 2022-01-01 or later, not cancelled/retired"),
        ("comp_cim_pipeline_capex_musd", scope & st.isin(PIPELINE), "capex", "USD million (2024$)",
         "Manufacturing + industrial decarbonization, status Announced or Under Construction"),
        ("comp_cim_under_construction_capex_musd", scope & st.eq("Under Construction"), "capex", "USD million (2024$)",
         "Manufacturing + industrial decarbonization, status Under Construction"),
        ("comp_cim_operating_capex_musd", scope & st.eq("Operating"), "capex", "USD million (2024$)",
         "Manufacturing + industrial decarbonization, status Operating"),
        ("decarb_cim_cancelled_n", scope & st.eq(CANCELLED), "n", "facilities",
         "Manufacturing + industrial decarbonization facilities 'Canceled prior to operation'"),
        ("decarb_cim_cancelled_capex_musd", scope & st.eq(CANCELLED), "capex", "USD million (2024$)",
         "Capex of manufacturing + industrial decarbonization facilities cancelled prior to operation"),
        ("decarb_cim_all_status_capex_musd", scope & ~st.eq("Retired"), "capex", "USD million (2024$)",
         "Denominator for cancellation share: all announced capex incl. cancelled (retired excluded)"),
    ]
    rows = []
    for mid, mask, kind, unit, note in defs:
        sub = d[mask]
        s = sub.groupby("county_fips")["capex"].sum(min_count=1) if kind == "capex" else sub.groupby("county_fips").size()
        s = s.reindex(geo.county_fips).fillna(0.0)
        rows.append(pd.DataFrame({"county_fips": s.index, "metric_id": mid, "value": s.values.round(3),
                                  "unit": unit, "notes": note}))
    m = pd.concat(rows, ignore_index=True)
    # cancellation share (rate): defined only where the county has any in-scope announced capex
    can = m[m.metric_id == "decarb_cim_cancelled_capex_musd"].set_index("county_fips").value
    tot = m[m.metric_id == "decarb_cim_all_status_capex_musd"].set_index("county_fips").value
    share = (100 * can / tot).where(tot > 0).dropna()
    m = pd.concat([m, pd.DataFrame({"county_fips": share.index, "metric_id": "decarb_cim_cancelled_share_pct",
                                    "value": share.values.round(2), "unit": "percent",
                                    "notes": "cancelled capex / all-status capex (manufacturing + industrial decarb); aggregate by recomputing from decarb_cim_cancelled_capex_musd / decarb_cim_all_status_capex_musd"})])
    m["vintage"] = f"CIM {version}"
    m["tag"] = "P"
    write_county_metrics(SOURCE_ID, m)

    n_rekey = int((d.county_method != "cim_geoid").sum())
    write_source(
        SOURCE_ID,
        name="Clean Investment Monitor - manufacturing, energy and industry facility metadata",
        publisher="Rhodium Group / MIT CEEPR",
        url="https://www.cleaninvestmentmonitor.org/database",
        license="CC BY 4.0 (per CIM README)",
        vintage=f"{version} (data through 2026-Q2; capex in 2024 USD million)",
        tag="P",
        geography="facility points -> county (CIM county_2020_geoid; lat/lon point-in-polygon for Connecticut, renamed counties and missing geoids)",
        method=("Read in place from ../Electro-Industrial-Geos. County from CIM county_2020_geoid; "
                f"{n_rekey} facilities re-keyed by lat/lon (CT pre-2022 counties -> planning regions, missing/invalid geoids). "
                "Metric scope = Manufacturing segment + Energy & Industry facilities whose Decarb_Sector is Industry, "
                "Transport (clean fuels, SAF) or Carbon Removal (hydrogen, CCS, DAC, cement, steel, pulp & paper). "
                "Utility-scale generation and storage (Decarb_Sector Power, ~9,700 facilities) are only in the point layer. "
                "'Live' capex excludes 'Canceled prior to operation' and 'Retired'. Pipeline = Announced + Under Construction. "
                "Announced-since-2022 uses Announcement_Date >= 2022-01-01. Values are total facility capex, not annual spend."),
        limitations=("CIM covers only GHG-reducing technologies (batteries, solar, wind, EVs, critical minerals, electrolyzers, "
                     "fueling equipment; hydrogen, clean fuels, CCS, low-carbon cement/steel) - not conventional manufacturing, "
                     "semiconductors or grid equipment. Capex is often estimated from capacity. 86 facilities have "
                     "LatLon_Valid=False (approximate city-level points). Announcements below CIM's evidence threshold "
                     "(intent without a site) are excluded. Cancelled projects can later re-appear under new owners. "
                     "Status as of 2026-Q2; post-OBBBA cancellations after Aug 2026 are not reflected."),
    )
    print(f"{len(pts)} points; metric rows {len(m)}; re-keyed {n_rekey}")
    piv = m.pivot_table(index="metric_id", values="value", aggfunc=["sum", lambda v: (v > 0).sum()])
    print(piv)


if __name__ == "__main__":
    main()
