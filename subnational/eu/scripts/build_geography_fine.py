"""Finer Europe candidate geographies: functional urban areas and municipal remainders.

The NUTS3 build (build_geography.py) gives candidates about 12x the US pilot's median population, so the US
floors on area totals pass nearly everything. This build is closer to the US pilot's CBSA logic:

* building blocks: local administrative units (LAU 2023 boundaries, GISCO 1:1M), each placed in its
  NUTS 2024 level-3 region by a point inside it;
* urban candidates: Eurostat/OECD **functional urban areas** (Urban Audit 2024 FUAs: a city of 50,000+
  people and its commuting zone), **split at the partner-region boundary** so each has one regional
  partner: `<partner>-F<FUA code>`. An LAU belongs to the FUA whose 1:100k outline holds a point inside it;
  FUA parts under 10,000 people (mostly edge artifacts of those outlines) go back to the remainders;
* other candidates: the LAUs of a NUTS3 region outside any FUA: `<nuts3>-R`. Remainders under
  25,000 people are pooled by NUTS2 within the partner region (`<nuts2>-R`) so slivers left by a FUA do
  not become candidates of their own.

LAU population: the larger of the 2023 and 2024 GISCO values for the same LAU id (2024 has none for FR
and ES; 2023 Italian values are broken). Population only sets each LAU's share of its NUTS3 region.

Outputs (data/interim/fine/): geo_lau.csv, geo_candidates.csv, lau_geoms.parquet (simplified WKB, for
point lookups), candidates.geojson.
"""
from __future__ import annotations

import json

import numpy as np
import pandas as pd
import shapely
from shapely.geometry import mapping, shape
from shapely.ops import unary_union
from shapely.strtree import STRtree

from eu_common import COUNTRIES, INTERIM, download, log, nuts3_frame, nuts3_of, raw_dir, write_source

GISCO = "https://gisco-services.ec.europa.eu/distribution/v2/"
LAU_GEOJSON = GISCO + "lau/geojson/LAU_RG_01M_2023_4326.geojson"
LAU_CSV = GISCO + "lau/csv/LAU_RG_01M_{y}_4326.csv"
FUA_GEOJSON = GISCO + "urau/geojson/URAU_RG_100K_2024_4326_FUA.geojson"
MIN_REMAINDER_POP = 25_000
MIN_FUA_PART_POP = 10_000   # smaller FUA parts across a partner boundary are mostly edge artifacts of the 1:100k FUA outlines
FINE = INTERIM / "fine"


def main() -> None:
    FINE.mkdir(exist_ok=True)
    d = raw_dir("gisco")
    lau_gj = json.loads(download(LAU_GEOJSON, d / "LAU_RG_01M_2023_4326.geojson", timeout=900)
                        .read_text(encoding="utf-8"))
    fua_gj = json.loads(download(FUA_GEOJSON, d / "URAU_RG_100K_2024_4326_FUA.geojson", timeout=900)
                        .read_text(encoding="utf-8"))
    p23 = pd.read_csv(download(LAU_CSV.format(y=2023), d / "lau_2023.csv"), encoding="utf-8")
    p24 = pd.read_csv(download(LAU_CSV.format(y=2024), d / "lau_2024.csv"), encoding="utf-8")
    pop = pd.concat([p23.set_index("GISCO_ID").POP_2023.rename("a"),
                     p24.set_index("GISCO_ID").POP_2024.rename("b")], axis=1).max(axis=1)

    rows, geoms = [], []
    for f in lau_gj["features"]:
        p = f["properties"]
        if p["CNTR_CODE"] not in COUNTRIES or f["geometry"] is None:
            continue
        g = shape(f["geometry"])
        if not g.is_valid:
            g = g.buffer(0)
        c = g.representative_point()
        rows.append({"lau_id": p["GISCO_ID"], "lau_name": p["LAU_NAME"], "country": p["CNTR_CODE"],
                     "population": float(pop.get(p["GISCO_ID"], 0) or 0), "lat": c.y, "lon": c.x})
        geoms.append(g)
    lau = pd.DataFrame(rows)
    lau["nuts3"] = nuts3_of(lau.lat.values, lau.lon.values)
    keep = lau.nuts3.notna().values
    log(f"LAUs: {len(lau)} in scope countries; {int((~keep).sum())} outside the in-scope NUTS3 regions dropped")
    lau, geoms = lau[keep].reset_index(drop=True), [g for g, k in zip(geoms, keep) if k]

    # functional urban areas
    fuas = [f for f in fua_gj["features"] if f["properties"]["CNTR_CODE"] in COUNTRIES]
    fg = [shape(f["geometry"]) for f in fuas]
    fcode = np.array([f["properties"]["URAU_CODE"] for f in fuas], dtype=object)
    fname = {f["properties"]["URAU_CODE"]: f["properties"]["URAU_NAME"] for f in fuas}
    fcap = {f["properties"]["URAU_CODE"]: bool(f["properties"].get("CITY_CPTL")) for f in fuas}
    pi, gi = STRtree(fg).query(shapely.points(lau.lon.values, lau.lat.values), predicate="intersects")
    lau["fua"] = ""
    lau.loc[pi, "fua"] = fcode[gi]

    n3 = nuts3_frame().set_index("nuts3")
    for k in ("partner_region", "partner_name", "partner_type", "nuts2", "nuts3_name"):
        lau[k] = lau.nuts3.map(n3[k])
    lau["pop_share_nuts3"] = lau.population / lau.groupby("nuts3").population.transform("sum")
    lau["pop_share_nuts3"] = lau.pop_share_nuts3.fillna(1 / lau.groupby("nuts3").lau_id.transform("count"))

    part_pop = lau[lau.fua != ""].groupby(["fua", "partner_region"]).population.transform("sum")
    sliver = (lau.fua != "") & (part_pop.reindex(lau.index).fillna(np.inf) < MIN_FUA_PART_POP)
    log(f"FUA parts under {MIN_FUA_PART_POP:,} people returned to remainders: "
        f"{lau[sliver].groupby(['fua', 'partner_region']).ngroups} ({int(sliver.sum())} LAUs)")
    lau.loc[sliver, "fua"] = ""
    in_fua = lau.fua != ""
    lau["candidate_id"] = np.where(in_fua, lau.partner_region + "-F" + lau.fua, lau.nuts3 + "-R")
    rem_pop = lau[~in_fua].groupby("candidate_id").population.sum()
    small = set(rem_pop[rem_pop < MIN_REMAINDER_POP].index)
    pooled = ~in_fua & lau.candidate_id.isin(small)
    lau.loc[pooled, "candidate_id"] = lau.loc[pooled, "nuts2"] + "-" + lau.loc[pooled, "partner_region"] + "-R"

    split = lau[in_fua].groupby("fua").partner_region.nunique()

    def cname(g: pd.DataFrame) -> str:
        r = g.iloc[0]
        if r.fua:
            return fname[r.fua] + (f" ({r.partner_name} part)" if split.get(r.fua, 1) > 1 else "")
        if g.nuts3.nunique() > 1 or str(g.name).endswith(f"-{r.partner_region}-R"):
            return f"{r.partner_name}: small remainders ({r.nuts2})"
        return f"{r.nuts3_name} (outside FUAs)"
    cand = (lau.groupby("candidate_id")
            .agg(country=("country", "first"), partner_region=("partner_region", "first"),
                 partner_name=("partner_name", "first"), partner_type=("partner_type", "first"),
                 population=("population", "sum"), n_lau=("lau_id", "count"), n_nuts3=("nuts3", "nunique"),
                 nuts3_list=("nuts3", lambda s: ";".join(sorted(set(s)))), fua=("fua", "first"))
            .reset_index())
    names = lau.groupby("candidate_id").apply(cname, include_groups=False)
    cand["candidate_name"] = cand.candidate_id.map(names)
    cand["settlement_type"] = cand.fua.map(lambda f: "Capital FUA" if f and fcap.get(f) else ("FUA" if f else "Outside FUAs"))
    lau.drop(columns=["nuts3_name"]).round({"lat": 5, "lon": 5, "pop_share_nuts3": 6}).to_csv(
        FINE / "geo_lau.csv", index=False)
    cand.to_csv(FINE / "geo_candidates.csv", index=False)

    simp = [g.simplify(0.001, preserve_topology=True) for g in geoms]
    pd.DataFrame({"lau_id": lau.lau_id, "candidate_id": lau.candidate_id,
                  "wkb": shapely.to_wkb(np.array(simp, dtype=object))}).to_parquet(FINE / "lau_geoms.parquet")
    feats = []
    for cid, idx in lau.groupby("candidate_id").groups.items():
        g = unary_union([simp[i] for i in idx]).simplify(0.005)
        feats.append({"type": "Feature", "properties": {"candidate_id": cid}, "geometry": mapping(g)})
    (FINE / "candidates.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": feats}),
                                             encoding="utf-8")
    write_source("geography_fine", name="LAU 2023 boundaries and population, Urban Audit 2024 functional urban areas",
                 publisher="Eurostat / GISCO", url=f"{LAU_GEOJSON}; {LAU_CSV.format(y=2024)}; {FUA_GEOJSON}",
                 license="(c) EuroGeographics for the administrative boundaries; Eurostat data free re-use with attribution",
                 vintage="LAU 2023 (population 2023/2024); FUA 2024", tag="P", geography="LAU",
                 method=__doc__.strip().split("\n\n")[1])
    log(f"candidates: {len(cand)} ({(cand.fua != '').sum()} FUA parts from {lau[in_fua].fua.nunique()} FUAs, "
        f"{(cand.fua == '').sum()} remainders, {pooled.sum()} LAUs pooled); FUAs split: {int((split > 1).sum())}; "
        f"median population {cand.population.median():,.0f}")
    print(cand.groupby("country").size().to_string())


if __name__ == "__main__":
    main()
