"""EIA-860M Preliminary Monthly Electric Generator Inventory -> plant points + county generation metrics.

Reads the newest ``<month>_generator<year>.xlsx`` cached by the readiness system
(../Electro-Industrial-Geos/data/raw_cache; read in place, not copied). Sheets Operating, Planned,
Retired (header on the third row). Puerto Rico sheets are ignored (out of scope).

Outputs (data/interim):
  eia_860m__points.csv          layer generator_plant, one row per plant (operating, planned, or retired since 2015)
  eia_860m__county_metrics.csv  power_gen_* and cat_coal_* metrics for all 3,144 counties
  eia_860m__source.json
"""
from __future__ import annotations

import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import EIG, county_of, counties, write_county_metrics, write_points, write_source  # noqa: E402
from _power_geo import nearest_county, resolve_name  # noqa: E402

SOURCE_ID = "eia_860m"
MONTHS = ["january", "february", "march", "april", "may", "june", "july", "august", "september",
          "october", "november", "december"]

TECH_GROUP = {
    "Conventional Hydroelectric": "hydro",
    "Solar Photovoltaic": "wind_solar", "Solar Thermal without Energy Storage": "wind_solar",
    "Solar Thermal with Energy Storage": "wind_solar", "Onshore Wind Turbine": "wind_solar",
    "Offshore Wind Turbine": "wind_solar",
    "Nuclear": "nuclear",
    "Natural Gas Fired Combustion Turbine": "gas", "Natural Gas Fired Combined Cycle": "gas",
    "Natural Gas Internal Combustion Engine": "gas", "Natural Gas Steam Turbine": "gas",
    "Other Natural Gas": "gas",
    "Conventional Steam Coal": "coal", "Coal Integrated Gasification Combined Cycle": "coal",
    "Batteries": "storage", "Flywheels": "storage", "Hydroelectric Pumped Storage": "storage",
    "Natural Gas with Compressed Air Storage": "storage",
    "Geothermal": "geothermal",
}
CLEAN = {"hydro", "wind_solar", "nuclear", "geothermal", "storage"}
GROUPS = ["hydro", "wind_solar", "nuclear", "gas", "coal", "storage", "geothermal", "other"]


def newest_file() -> Path:
    best = None
    for p in (EIG / "data" / "raw_cache").glob("*_generator20*.xlsx"):
        m = re.match(r"([a-z]+)_generator(\d{4})\.xlsx", p.name)
        if not m or m.group(1) not in MONTHS or p.stat().st_size < 1_000_000:   # tiny files are error pages
            continue
        key = (int(m.group(2)), MONTHS.index(m.group(1)))
        if best is None or key > best[0]:
            best = (key, p)
    if best is None:
        raise FileNotFoundError("no EIA-860M generator workbook in the readiness system raw_cache")
    return best[1]


def read_sheet(path: Path, sheet: str) -> pd.DataFrame:
    df = pd.read_excel(path, sheet_name=sheet, header=2)
    df = df[pd.to_numeric(df["Plant ID"], errors="coerce").notna()].copy()
    df["plant_id"] = df["Plant ID"].astype(int)
    df["mw"] = pd.to_numeric(df["Nameplate Capacity (MW)"], errors="coerce").fillna(0.0)
    df["group"] = df["Technology"].map(TECH_GROUP).fillna("other")
    for c in ["Latitude", "Longitude"]:
        df[c] = pd.to_numeric(df[c], errors="coerce")
    return df


def main() -> None:
    path = newest_file()
    m = re.match(r"([a-z]+)_generator(\d{4})", path.stem)
    vintage = f"EIA-860M {m.group(1).title()} {m.group(2)}"
    print("reading", path.name)
    op = read_sheet(path, "Operating")
    pl = read_sheet(path, "Planned")
    rt = read_sheet(path, "Retired")
    print(f"operating {len(op):,} generators, planned {len(pl):,}, retired {len(rt):,}")

    op_status = op["Status"].astype(str).str[:4]
    n_os = int((op_status == "(OS)").sum())
    op_live = op[op_status != "(OS)"].copy()   # OP, SB, OA (OS = out of service, not expected back next year)
    op_live["ret_year"] = pd.to_numeric(op_live["Planned Retirement Year"], errors="coerce")
    rt["ret_year"] = pd.to_numeric(rt["Retirement Year"], errors="coerce")
    pl_status = pl["Status"].astype(str)
    pl["under_construction"] = pl_status.str.match(r"\((U|V|TS)\)")

    # ---- plant locations ----
    cols = ["plant_id", "Plant Name", "Plant State", "County", "Entity Name", "Balancing Authority Code",
            "Sector", "Latitude", "Longitude"]
    plants = (pd.concat([op[cols], pl[cols], rt[rt.ret_year >= 2015][cols]])
              .drop_duplicates("plant_id").set_index("plant_id"))
    plants = plants[plants["Plant State"].isin(set(counties().state))]
    fips, how = [], []
    for pid, r in plants.iterrows():
        f = county_of(r.Latitude, r.Longitude) if pd.notna(r.Latitude) and pd.notna(r.Longitude) else None
        h = "polygon"
        if f is None:
            cand = resolve_name(r["Plant State"], r["County"])
            if len(cand) == 1:
                f, h = cand[0], "county_name"
            elif pd.notna(r.Latitude) and pd.notna(r.Longitude):
                f, h = nearest_county(r.Latitude, r.Longitude, r["Plant State"]), "nearest_centroid"
            elif cand:
                f, h = cand[0], "county_name_first"
        fips.append(f)
        how.append(h if f else "unlocated")
    plants["county_fips"] = fips
    plants["loc_method"] = how
    print("plant location methods:", plants.loc_method.value_counts().to_dict())
    # cross-check polygon county vs reported county name
    chk = plants[plants.loc_method == "polygon"]
    nm = [resolve_name(s, c) for s, c in zip(chk["Plant State"], chk["County"])]
    agree = np.mean([f in c for f, c in zip(chk.county_fips, nm) if c])
    print(f"polygon county agrees with EIA county name for {agree:.1%} of plants")
    plants = plants[plants.county_fips.notna()]

    # ---- plant-level aggregates ----
    def by_plant(df, mask=None, value="mw"):
        d = df if mask is None else df[mask]
        return d.groupby("plant_id")[value].sum()

    P = pd.DataFrame(index=plants.index)
    P["operating_mw"] = by_plant(op_live)
    for g in GROUPS:
        P[f"op_{g}_mw"] = by_plant(op_live, op_live.group == g)
    P["op_clean_mw"] = by_plant(op_live, op_live.group.isin(CLEAN))
    P["planned_mw"] = by_plant(pl)
    P["planned_clean_mw"] = by_plant(pl, pl.group.isin(CLEAN))
    P["under_construction_mw"] = by_plant(pl, pl.under_construction)
    P["retired_since_2020_mw"] = by_plant(rt, rt.ret_year >= 2020)
    P["coal_retired_since_2015_mw"] = by_plant(rt, (rt.ret_year >= 2015) & (rt.group == "coal"))
    P["planned_retirement_mw"] = by_plant(op_live, op_live.ret_year.notna())
    P["coal_planned_retirement_mw"] = by_plant(op_live, op_live.ret_year.notna() & (op_live.group == "coal"))
    P = P.fillna(0.0)
    tech_mw = op_live.groupby(["plant_id", "Technology"]).mw.sum().reset_index().sort_values("mw")
    prim = tech_mw.drop_duplicates("plant_id", keep="last").set_index("plant_id").Technology
    tech_pl = pl.groupby(["plant_id", "Technology"]).mw.sum().reset_index().sort_values("mw")
    prim = prim.combine_first(tech_pl.drop_duplicates("plant_id", keep="last").set_index("plant_id").Technology)
    tech_rt = rt.groupby(["plant_id", "Technology"]).mw.sum().reset_index().sort_values("mw")
    prim = prim.combine_first(tech_rt.drop_duplicates("plant_id", keep="last").set_index("plant_id").Technology)
    P = P.join(plants)
    P["primary_technology"] = prim.reindex(P.index)
    P = P[(P.operating_mw > 0) | (P.planned_mw > 0) | (P.retired_since_2020_mw > 0) |
          (P.coal_retired_since_2015_mw > 0) | (P.planned_retirement_mw > 0)]

    pts = P.reset_index().rename(columns={"Plant Name": "name", "Latitude": "lat", "Longitude": "lon",
                                          "Plant State": "state", "County": "county_name_eia",
                                          "Entity Name": "entity_name", "Balancing Authority Code": "ba_code",
                                          "Sector": "sector"})
    pts["point_id"] = "eia860m_" + pts.plant_id.astype(str)
    pts["layer"] = "generator_plant"
    pts["vintage"] = vintage
    lead = ["point_id", "layer", "name", "lat", "lon", "county_fips", "plant_id", "state", "county_name_eia",
            "loc_method", "entity_name", "ba_code", "sector", "primary_technology"]
    num = [c for c in pts.columns if c.endswith("_mw")]
    pts[num] = pts[num].round(2)
    write_points(SOURCE_ID, pts[lead + num + ["vintage"]])
    print(f"points: {len(pts):,} plants")

    # ---- county metrics ----
    allc = counties()[["county_fips"]]
    agg = P.groupby("county_fips")[[c for c in P.columns if c.endswith("_mw")]].sum()
    agg["max_plant_mw"] = P.groupby("county_fips").operating_mw.max()
    agg = allc.set_index("county_fips").join(agg).fillna(0.0)
    spec = [
        ("power_gen_operating_mw", "operating_mw", "Operating nameplate MW, all technologies incl. storage (status OP/SB/OA; excludes OS)"),
        ("power_gen_clean_operating_mw", "op_clean_mw", "Operating MW: hydro, wind, solar, nuclear, geothermal, storage (numerator for clean share)"),
        ("power_gen_hydro_mw", "op_hydro_mw", "Operating conventional hydroelectric MW (pumped storage counted in storage)"),
        ("power_gen_wind_solar_mw", "op_wind_solar_mw", "Operating onshore/offshore wind and solar PV/thermal MW"),
        ("power_gen_nuclear_mw", "op_nuclear_mw", "Operating nuclear MW"),
        ("power_gen_gas_mw", "op_gas_mw", "Operating natural-gas MW (CT, CC, IC, steam, other gas)"),
        ("power_gen_coal_mw", "op_coal_mw", "Operating coal MW (steam + IGCC)"),
        ("power_gen_storage_mw", "op_storage_mw", "Operating storage MW (batteries, flywheels, pumped hydro, CAES)"),
        ("power_gen_max_plant_mw", "max_plant_mw", "Largest single operating plant in the county, MW (proxy for high-voltage interconnection)"),
        ("power_gen_planned_mw", "planned_mw", "Planned generator MW, all statuses (P/L/T/U/V/TS/OT)"),
        ("power_gen_planned_clean_mw", "planned_clean_mw", "Planned MW: solar, wind, storage, hydro, nuclear, geothermal"),
        ("power_gen_under_construction_mw", "under_construction_mw", "Planned MW under construction (U/V) or construction complete (TS)"),
        ("power_gen_retired_since_2020_mw", "retired_since_2020_mw", "Retired MW, retirement year 2020 to date (brownfield grid-connection opportunity)"),
        ("power_gen_planned_retirement_mw", "planned_retirement_mw", "Operating MW with a planned retirement date reported to EIA"),
        ("cat_coal_retired_since_2015_mw", "coal_retired_since_2015_mw", "Retired coal MW, retirement year 2015 to date"),
        ("cat_coal_planned_retirement_mw", "coal_planned_retirement_mw", "Operating coal MW with a planned retirement date"),
    ]
    rows = []
    for mid, col, note in spec:
        d = agg[[col]].reset_index().rename(columns={col: "value"})
        d["metric_id"], d["notes"] = mid, note
        rows.append(d)
    out = pd.concat(rows)
    out["value"] = out["value"].round(2)
    out["unit"], out["vintage"], out["tag"] = "MW", vintage, "P"
    write_county_metrics(SOURCE_ID, out)

    # sanity
    tot = out.groupby("metric_id").value.sum() / 1000
    print("national totals (GW):\n", tot.round(1).to_string())
    print("counties with operating capacity:", int((agg.operating_mw > 0).sum()))
    for f in ["53077", "47065", "06037", "48201", "04013"]:
        print(f, agg.loc[f, ["operating_mw", "op_hydro_mw", "op_nuclear_mw", "op_gas_mw", "planned_mw"]].round(0).to_dict())

    write_source(
        SOURCE_ID,
        name="EIA-860M Preliminary Monthly Electric Generator Inventory",
        publisher="U.S. Energy Information Administration",
        url="https://www.eia.gov/electricity/data/eia860m/",
        license="Public domain (U.S. government work)",
        vintage=vintage,
        tag="P",
        geography="Generator / plant points (lat/lon) aggregated to 2023 counties (50 states + DC)",
        method=("Read the newest month cached by the readiness system (" + path.name + "), sheets Operating, Planned, "
                "Retired. Plants located to counties by point-in-polygon on plant lat/lon (fallback: EIA county "
                "name, then nearest county centroid within the state). Capacity = nameplate MW. Operating excludes "
                "status OS (out of service, not expected to return next year). Technology groups: hydro = "
                "conventional hydro; wind_solar = onshore/offshore wind + solar PV/thermal; gas = all natural-gas "
                "prime movers; coal = steam coal + IGCC; storage = batteries, flywheels, pumped storage, CAES; "
                "clean = hydro + wind/solar + nuclear + geothermal + storage. Retired windows use the reported "
                "retirement year. Counties with no plants get 0."),
        limitations=("EIA-860M covers generators >= 1 MW at plants with >= 1 MW total; smaller distributed/rooftop "
                     "capacity is excluded. Planned projects are those reported to EIA (more mature than queue "
                     "requests) and slip frequently. Plant capacity says nothing about deliverable headroom at the "
                     "nearest substation for a new large load. " + f"{n_os} generators with status OS were excluded. "
                     "Retired sheet lists retirements from ~2002 onward only; retired-site grid access depends on "
                     "whether interconnection rights were transferred or retained (not observable here)."),
    )


if __name__ == "__main__":
    main()
