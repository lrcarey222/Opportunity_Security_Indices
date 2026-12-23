"""Build the national geography frame (50 states + DC).

Candidate AIZ geographies follow the framework's instruction that candidates be "consistent with
well-understood regional identities, metro areas, or commuter zones", while respecting that an AIZ
is organised by a state partner:

  * every county in a CBSA belongs to the candidate for its CBSA (or its metropolitan division,
    where OMB splits the CBSA into divisions), split at state lines -> id ST-M<code>
  * non-CBSA (rural) counties are grouped by FCC Partial Economic Area within the state, the
    commuting-based regions the readiness system already scores -> id ST-R<pea>

Outputs (data/interim):
  geo_counties.csv       one row per county: state, CBSA, division, PEA, candidate, area, centroid, population
  geo_candidates.csv     one row per candidate geography (Phase 1 longlist)
  us_counties.geojson    county polygons (Census cartographic boundary 1:500k, 2023)
"""
from __future__ import annotations

import io
import json
import zipfile

import pandas as pd
import shapefile  # pyshp
from shapely.geometry import mapping, shape

from common import EIG, INTERIM, RAW, write_source

EXCLUDE_STATES = {"72", "60", "66", "69", "78"}  # Puerto Rico and island areas

# Counties whose FIPS changed after the 2010-based FCC PEA crosswalk -> the 2010 county used for PEA lookup.
PEA_LOOKUP_ALIAS = {
    "02063": "02261", "02066": "02261",  # Chugach / Copper River <- Valdez-Cordova
    "02158": "02270",                    # Kusilvak <- Wade Hampton
    "46102": "46113",                    # Oglala Lakota <- Shannon
    # Connecticut planning regions (2022) <- the old county holding most of each region
    "09110": "09003", "09120": "09001", "09130": "09007", "09140": "09009", "09150": "09015",
    "09160": "09005", "09170": "09009", "09180": "09011", "09190": "09001",
}


def main() -> None:
    INTERIM.mkdir(parents=True, exist_ok=True)

    # Gazetteer 2024: county list, land area, internal point
    z = zipfile.ZipFile(RAW / "gaz_counties_2024.zip")
    gz = pd.read_csv(z.open(z.namelist()[0]), sep="\t", dtype={"GEOID": str})
    gz.columns = [c.strip() for c in gz.columns]
    gz = gz.rename(columns={"GEOID": "county_fips", "NAME": "county_name", "USPS": "state",
                            "ALAND_SQMI": "land_sqmi", "INTPTLAT": "lat", "INTPTLONG": "lon"})
    gz["state_fips"] = gz.county_fips.str[:2]
    gz = gz[~gz.state_fips.isin(EXCLUDE_STATES)][
        ["county_fips", "state_fips", "state", "county_name", "land_sqmi", "lat", "lon"]]

    # CBSA delineation (OMB, July 2023)
    cb = pd.read_excel(RAW / "cbsa_list1_2023.xlsx", header=2, dtype=str)
    cb = cb[cb["FIPS State Code"].notna() & cb["FIPS County Code"].notna()].copy()
    cb["county_fips"] = cb["FIPS State Code"] + cb["FIPS County Code"]
    cb = cb.rename(columns={
        "CBSA Code": "cbsa_code", "CBSA Title": "cbsa_title", "Metropolitan Division Code": "division_code",
        "Metropolitan Division Title": "division_title", "CSA Code": "csa_code", "CSA Title": "csa_title",
        "Metropolitan/Micropolitan Statistical Area": "cbsa_type", "Central/Outlying County": "central_outlying",
    })[["county_fips", "cbsa_code", "cbsa_title", "cbsa_type", "division_code", "division_title",
        "csa_code", "csa_title", "central_outlying"]]
    cb["cbsa_type"] = cb["cbsa_type"].str.replace(" Statistical Area", "", regex=False)

    # FCC PEA membership (readiness system reference file)
    pea_c = pd.read_excel(EIG / "data/raw/FCC_PEA_website.xlsx", sheet_name="t_FCC_PEA_Counties")
    pea_n = pd.read_excel(EIG / "data/raw/FCC_PEA_website.xlsx", sheet_name="t_FCC_PEAs")
    pea = pea_c.merge(pea_n[["FCC_PEA_Number", "FCC_PEA_Name"]], on="FCC_PEA_Number")
    pea["fips_2010"] = pea["FIPS"].astype(int).astype(str).str.zfill(5)
    pea["pea_id"] = "pea:" + pea["FCC_PEA_Number"].astype(int).astype(str).str.zfill(3)
    pea = pea[["fips_2010", "pea_id", "FCC_PEA_Name"]].rename(columns={"FCC_PEA_Name": "pea_name"})

    # Population: Census Vintage 2025 county estimates (cached by the readiness system)
    pop = pd.read_csv(EIG / "data/raw_cache/census/co-est2025-alldata.csv", encoding="latin-1",
                      dtype={"STATE": str, "COUNTY": str})
    pop = pop[pop.COUNTY != "000"].copy()
    pop["county_fips"] = pop.STATE + pop.COUNTY
    popcol = "POPESTIMATE2025" if "POPESTIMATE2025" in pop.columns else "POPESTIMATE2024"
    pop = pop[["county_fips", popcol]].rename(columns={popcol: "population"})

    geo = gz.merge(cb, on="county_fips", how="left")
    geo["fips_2010"] = geo.county_fips.map(PEA_LOOKUP_ALIAS).fillna(geo.county_fips)
    geo = geo.merge(pea, on="fips_2010", how="left").drop(columns="fips_2010")
    geo = geo.merge(pop, on="county_fips", how="left")
    geo["cbsa_type"] = geo["cbsa_type"].fillna("Non-CBSA")
    if geo.pea_id.isna().any():
        raise ValueError(f"counties without a PEA: {geo[geo.pea_id.isna()].county_fips.tolist()}")
    if geo.population.isna().any():
        print("WARNING counties without population:", geo[geo.population.isna()].county_fips.tolist())

    # Candidate assignment
    multi_state = cb.assign(st=cb.county_fips.str[:2]).groupby("cbsa_code").st.nunique()
    def cand(r):
        if pd.notna(r.cbsa_code):
            code = r.division_code if pd.notna(r.division_code) else r.cbsa_code
            title = r.division_title if pd.notna(r.division_code) else r.cbsa_title
            if multi_state.get(r.cbsa_code, 1) > 1:
                title = f"{title} ({r.state} portion)"
            return f"{r.state}-M{code}", title
        return f"{r.state}-R{r.pea_id[4:]}", f"Non-metro {r.state}: {r.pea_name} area"
    geo[["candidate_id", "candidate_name"]] = geo.apply(lambda r: pd.Series(cand(r)), axis=1)
    geo.to_csv(INTERIM / "geo_counties.csv", index=False)

    rows = []
    for cid, g in geo.groupby("candidate_id", sort=True):
        popn = g.population.fillna(0)
        w = popn if popn.sum() > 0 else pd.Series(1, index=g.index)
        central = g[g.central_outlying == "Central"]
        ctype = central.cbsa_type.iloc[0] if len(central) else ("Non-CBSA" if g.cbsa_code.isna().all()
                                                                 else g.cbsa_type.iloc[0])
        settlement = ("Large metro" if popn.sum() >= 1_000_000 else
                      "Metro" if ctype == "Metropolitan" else
                      "Micropolitan" if ctype == "Micropolitan" else "Rural")
        rows.append({
            "candidate_id": cid, "candidate_name": g.candidate_name.iloc[0], "state": g.state.iloc[0],
            "state_fips": g.state_fips.iloc[0], "kind": "rural_pea_remainder" if cid.split("-")[1].startswith("R") else "cbsa",
            "cbsa_code": g.cbsa_code.dropna().iloc[0] if g.cbsa_code.notna().any() else "",
            "cbsa_title": g.cbsa_title.dropna().iloc[0] if g.cbsa_title.notna().any() else "",
            "cbsa_type": ctype, "settlement_type": settlement,
            "county_fips": "|".join(g.county_fips), "county_names": "|".join(g.county_name),
            "n_counties": len(g), "population": int(popn.sum()), "land_sqmi": round(g.land_sqmi.sum(), 1),
            "pea_ids": "|".join(sorted(g.pea_id.unique())),
            "pea_main": g.groupby("pea_id").population.sum().idxmax() if popn.sum() > 0 else g.pea_id.iloc[0],
            "lat": round(float((g.lat * w).sum() / w.sum()), 4), "lon": round(float((g.lon * w).sum() / w.sum()), 4),
        })
    cg = pd.DataFrame(rows)
    cg.to_csv(INTERIM / "geo_candidates.csv", index=False)

    # County polygons
    z = zipfile.ZipFile(RAW / "cb_2023_us_county_500k.zip")
    names = {n.rsplit(".", 1)[-1].lower(): n for n in z.namelist()}
    r = shapefile.Reader(shp=io.BytesIO(z.read(names["shp"])), dbf=io.BytesIO(z.read(names["dbf"])),
                         shx=io.BytesIO(z.read(names["shx"])))
    fields = [f[0] for f in r.fields[1:]]
    keep = set(geo.county_fips)
    feats = []
    for sr in r.iterShapeRecords():
        rec = dict(zip(fields, sr.record))
        if rec["GEOID"] not in keep:
            continue
        feats.append({"type": "Feature", "properties": {"county_fips": rec["GEOID"], "name": rec["NAME"]},
                      "geometry": mapping(shape(sr.shape.__geo_interface__))})
    (INTERIM / "us_counties.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": feats}),
                                                 encoding="utf-8")
    missing = keep - {f["properties"]["county_fips"] for f in feats}
    if missing:
        print("WARNING counties without polygons:", sorted(missing))

    write_source("geography", name="National geography frame", publisher="U.S. Census Bureau / OMB / FCC",
                 url="https://www.census.gov/geographies/reference-files/time-series/demo/metro-micro/delineation-files.html",
                 license="Public domain", vintage="CBSA 2023; Gazetteer 2024; CB 2023; population V2025; FCC PEA (2010 counties)",
                 tag="P", geography="county",
                 method="CBSA/division x state candidates; non-CBSA counties grouped by FCC PEA within state",
                 limitations="Connecticut planning regions and a few renamed Alaska/South Dakota counties are mapped to "
                             "PEAs through their predecessor county (PEA_LOOKUP_ALIAS).")
    print(f"{len(geo)} counties, {len(cg)} candidates "
          f"({(cg.kind == 'cbsa').sum()} CBSA-based, {(cg.kind != 'cbsa').sum()} rural remainders), {len(feats)} polygons")
    print(cg.settlement_type.value_counts().to_dict())


if __name__ == "__main__":
    main()
