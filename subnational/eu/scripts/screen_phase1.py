"""Phase 1 national screening for the Europe prototype.

Same three screens as the US pilot (scripts/assess.py, Phase 1), on the European inputs:

* industrial land: a contiguous OSM industrial cluster >= 100 ac, or >= 500 ac of mapped industrial
  land across the candidate;
* critical infrastructure: a >= 100 ac cluster within 3 mi of a >= 220 kV substation or line (cluster
  edge approximated as centroid distance minus the radius of a circle of equal area, as in the US);
* industrial opportunity: >= 5,000 manufacturing jobs, or LQ >= 1.25 with >= 2,000 jobs, or >= 1 Mt
  CO2e from heavy-industry assets. (The US clean-tech investment path has no European input yet.)

Outputs (eu/outputs/): phase1_screening.csv, focal_zones.csv, phase1_summary.md, eu_candidates.geojson,
phase1_map.png.
"""
from __future__ import annotations

import json

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

from eu_common import CONFIG, INTERIM, OUTPUTS, ROOT, log
from common import to_ecef_km

MI_PER_KM = 0.621371
P1 = CONFIG["phase1"]


def nearest_km(src: np.ndarray, pts: pd.DataFrame) -> np.ndarray:
    if pts.empty:
        return np.full(len(src), np.nan)
    d, _ = cKDTree(to_ecef_km(pts.lat.values, pts.lon.values)).query(src, k=1)
    return d


def zones() -> pd.DataFrame:
    z = pd.read_csv(INTERIM / "osm_industrial_land__clusters.csv")
    subs = pd.read_csv(INTERIM / "osm_grid__substations.csv")
    lines = pd.read_csv(INTERIM / "osm_grid__line_vertices.csv")
    xyz = to_ecef_km(z.lat.values, z.lon.values)
    r = z.equiv_radius_km.values
    edge = lambda d: np.clip(d - r, 0, None) * MI_PER_KM  # noqa: E731
    kv = P1["critical_infrastructure"]["pilot_min_kv"]
    z["mi_substation_ge220kv"] = edge(nearest_km(xyz, subs[subs.max_kv >= kv]))
    z["mi_txline_ge220kv"] = edge(nearest_km(xyz, lines[lines.max_kv >= kv]))
    z["mi_substation_ge380kv"] = edge(nearest_km(xyz, subs[subs.max_kv >= 380]))
    z["mi_txline_ge380kv"] = edge(nearest_km(xyz, lines[lines.max_kv >= 380]))
    z["mi_hv_220"] = np.fmin(z.mi_substation_ge220kv, z.mi_txline_ge220kv)
    z["mi_hv_380"] = np.fmin(z.mi_substation_ge380kv, z.mi_txline_ge380kv)
    return z


FINE = INTERIM / "fine"
GEO = "nuts3"          # set from --geo in __main__
OUT = OUTPUTS
HEAD = "shortlisted_cal"  # headline shortlist column


class FineLookup:
    """Point -> fine candidate, through the LAU polygons (points within ~5 km of land snap to the nearest)."""

    def __init__(self) -> None:
        import shapely
        from shapely.strtree import STRtree
        g = pd.read_parquet(FINE / "lau_geoms.parquet")
        self.geoms = shapely.from_wkb(g.wkb.values)
        self.cid = g.candidate_id.values.astype(object)
        self.tree = STRtree(self.geoms)

    def __call__(self, lat, lon) -> np.ndarray:
        import shapely
        pts = shapely.points(np.asarray(lon, float), np.asarray(lat, float))
        out = np.full(len(pts), None, dtype=object)
        pi, gi = self.tree.query(pts, predicate="intersects")
        out[pi] = self.cid[gi]
        miss = np.where(out == None)[0]  # noqa: E711
        if len(miss):
            (inp, tgt), d = self.tree.query_nearest(pts[miss], return_distance=True, all_matches=False)
            ok = d * 70 <= 5
            out[miss[inp[ok]]] = self.cid[tgt[ok]]
        return out


def inputs_nuts3(emp, eu_share):
    n3 = pd.read_csv(INTERIM / "geo_nuts3.csv", dtype={"metro_code": str}, keep_default_na=False)
    cand = pd.read_csv(INTERIM / "geo_candidates.csv", keep_default_na=False)
    ct = pd.read_csv(INTERIM / "climate_trace__nuts3.csv")
    land = pd.read_csv(INTERIM / "osm_industrial_land__nuts3.csv")
    m = (n3[["nuts3", "candidate_id"]].merge(emp, on="nuts3", how="left").merge(ct, on="nuts3", how="left")
         .merge(land, on="nuts3", how="left"))
    num = [c for c in m.columns if c not in ("nuts3", "candidate_id", "eu27_mfg_share")]
    agg = m.groupby("candidate_id")[num].sum(min_count=1)
    z = zones().merge(n3[["nuts3", "candidate_id"]], on="nuts3", how="left")
    return cand, agg, z


def inputs_fine(emp, eu_share):
    """Jobs: NUTS3 counts shared out to LAUs by population (so a candidate's LQ is a population-weighted mix of
    its NUTS3 LQs). Land, plants and clusters: located directly by point."""
    lau = pd.read_csv(FINE / "geo_lau.csv", keep_default_na=False)
    cand = pd.read_csv(FINE / "geo_candidates.csv", keep_default_na=False)
    look = FineLookup()
    jobs = [c for c in emp.columns if c.startswith("emp_")]
    m = lau[["nuts3", "candidate_id", "pop_share_nuts3"]].merge(emp[["nuts3"] + jobs], on="nuts3", how="left")
    for k in jobs:
        m[k] = m[k] * m.pop_share_nuts3
    agg = m.groupby("candidate_id")[jobs].sum(min_count=1)
    ctp = pd.read_csv(INTERIM / "climate_trace__points.csv")
    ctp["candidate_id"] = look(ctp.lat.values, ctp.lon.values)
    agg = agg.join(ctp.groupby("candidate_id").agg(industrial_tco2e=("tco2e", "sum"),
                                                   industrial_assets_n=("asset_id", "count")))
    poly = pd.read_csv(INTERIM / "osm_industrial_land__polygons.csv", usecols=["kind", "acres", "lat", "lon"])
    poly["candidate_id"] = look(poly.lat.values, poly.lon.values)
    tot = poly.pivot_table(index="candidate_id", columns="kind", values="acres", aggfunc="sum")
    tot.columns = [f"osm_{c}_acres" for c in tot.columns]
    agg = agg.join(tot)
    z = zones()
    z["candidate_id"] = look(z.lat.values, z.lon.values)
    log(f"fine lookup: {ctp.candidate_id.isna().sum()} plants, {poly.candidate_id.isna().sum()} land polygons, "
        f"{z.candidate_id.isna().sum()} clusters not placed")
    return cand, agg, z


def main() -> None:
    emp = pd.read_csv(INTERIM / "eurostat_employment__nuts3.csv")
    eu_share = float(emp.eu27_mfg_share.iloc[0])
    cand, agg, z = (inputs_fine if GEO == "fine" else inputs_nuts3)(emp, eu_share)
    agg["mfg_lq"] = (agg.emp_mfg / agg.emp_total) / eu_share
    agg["mfg_growth_2019_23"] = agg.emp_mfg / agg.emp_mfg_2019 - 1
    acres_cols = [c for c in ("osm_industrial_acres", "osm_port_acres") if c in agg]
    agg["industrial_acres_osm"] = agg[acres_cols].sum(axis=1)

    ci = P1["critical_infrastructure"]
    big = z[z.acres >= ci["pilot_cluster_min_acres"]]
    near = big[big.mi_hv_220 <= ci["pilot_max_miles"]]
    zm = pd.DataFrame({
        "largest_cluster_acres": z.groupby("candidate_id").acres.max(),
        "clusters_ge100ac_n": big.groupby("candidate_id").size(),
        "eligible_clusters_near_hv220_n": near.groupby("candidate_id").size(),
        "acres_eligible_near_hv220": near.groupby("candidate_id").acres.sum(),
        "min_mi_hv220_from_eligible_cluster": big.groupby("candidate_id").mi_hv_220.min(),
    })
    c = cand.set_index("candidate_id").join(agg).join(zm)
    for k in ("clusters_ge100ac_n", "eligible_clusters_near_hv220_n", "acres_eligible_near_hv220"):
        c[k] = c[k].fillna(0)

    il, o = P1["industrial_land"], P1["industrial_opportunity"]["pilot_any_of"]
    c["pass_industrial_land"] = (c.largest_cluster_acres.fillna(0) >= il["pilot_min_contiguous_acres"]) | \
                                (c.industrial_acres_osm.fillna(0) >= il["pilot_min_total_acres"])
    c["pass_critical_infrastructure"] = c.eligible_clusters_near_hv220_n >= 1
    mfg = c.emp_mfg.fillna(0)
    c["opp_mfg_scale"] = mfg >= o["mfg_emp_min"]
    c["opp_mfg_specialized"] = (c.mfg_lq.fillna(0) >= o["mfg_lq_min"]) & (mfg >= o["mfg_lq_with_emp_min"])
    c["opp_heavy_industry"] = c.industrial_tco2e.fillna(0) >= o["industrial_tco2e_min"]
    c["pass_industrial_opportunity"] = c.opp_mfg_scale | c.opp_mfg_specialized | c.opp_heavy_industry
    c["shortlisted"] = c.pass_industrial_land & c.pass_critical_infrastructure & c.pass_industrial_opportunity

    # Size-calibrated variant. European candidates are far larger than US ones, so the US floors on area totals
    # pass nearly everything. Scale only the area-total floors (total industrial acres, manufacturing jobs in both
    # opportunity paths) by s = EU median candidate population / US pilot median (read from the US pilot output).
    # Site-level tests stay as written: a 100 ac cluster within 3 mi of 220 kV is a site whatever the region's
    # size, and >= 1 Mt of heavy-industry emissions marks an anchor. (Scaling those dropped Wolfsburg, Taranto
    # and Stuttgart; matching the US 35% share instead needed s ~ 40, which leaves only the anchor path.)
    us = pd.read_csv(ROOT / "outputs" / "phase1_screening.csv", usecols=["population"])
    s_cal = round(float(c.population.median() / us.population.median()), 1)

    def screen_at(s: float) -> pd.DataFrame:
        r = pd.DataFrame(index=c.index)
        r["land"] = (c.largest_cluster_acres.fillna(0) >= il["pilot_min_contiguous_acres"]) | \
                    (c.industrial_acres_osm.fillna(0) >= il["pilot_min_total_acres"] * s)
        r["infra"] = c.pass_critical_infrastructure
        r["opp"] = (mfg >= o["mfg_emp_min"] * s) | \
                   ((c.mfg_lq.fillna(0) >= o["mfg_lq_min"]) & (mfg >= o["mfg_lq_with_emp_min"] * s)) | \
                   c.opp_heavy_industry
        r["sl"] = r.land & r.infra & r.opp
        return r
    cal = screen_at(s_cal)
    c["cal_scale"] = s_cal
    c["pass_industrial_land_cal"], c["pass_critical_infrastructure_cal"] = cal.land, cal.infra
    c["pass_industrial_opportunity_cal"], c["shortlisted_cal"] = cal.opp, cal.sl
    log(f"calibrated scale s={s_cal}: shortlisted {cal.sl.sum()} of {len(c)} ({cal.sl.mean():.0%}); "
        f"land {cal.land.mean():.0%}, infra {cal.infra.mean():.0%}, opportunity {cal.opp.mean():.0%}")

    def rationale(r):
        w = ["land: " + ("pass" if r.pass_industrial_land else
                         f"fail (largest cluster {0 if pd.isna(r.largest_cluster_acres) else r.largest_cluster_acres:.0f} ac)"),
             "infrastructure: " + ("pass" if r.pass_critical_infrastructure else
                                   f"fail (no >= {ci['pilot_cluster_min_acres']} ac cluster within {ci['pilot_max_miles']} mi "
                                   f"of >= {ci['pilot_min_kv']} kV)"),
             "opportunity: " + ("pass (" + ", ".join(k for k, f in [("mfg scale", r.opp_mfg_scale),
                                                                      ("mfg specialization", r.opp_mfg_specialized),
                                                                      ("heavy industry", r.opp_heavy_industry)] if f) + ")"
                                if r.pass_industrial_opportunity else "fail (thin manufacturing base, no heavy-industry anchor)")]
        return "; ".join(w)
    c["screening_rationale"] = c.apply(rationale, axis=1)

    out = c.reset_index()[[
        "candidate_id", "candidate_name", "country", "partner_region", "partner_name", "partner_type",
        "settlement_type", "population", "n_nuts3", "nuts3_list", "emp_total", "emp_mfg", "mfg_lq",
        "mfg_growth_2019_23", "industrial_tco2e", "industrial_assets_n", "industrial_acres_osm",
        "largest_cluster_acres", "clusters_ge100ac_n", "eligible_clusters_near_hv220_n", "acres_eligible_near_hv220",
        "min_mi_hv220_from_eligible_cluster", "pass_industrial_land", "pass_critical_infrastructure",
        "opp_mfg_scale", "opp_mfg_specialized", "opp_heavy_industry", "pass_industrial_opportunity",
        "shortlisted", "cal_scale", "pass_industrial_land_cal", "pass_critical_infrastructure_cal",
        "pass_industrial_opportunity_cal", "shortlisted_cal", "screening_rationale"]]
    out = out.sort_values(["shortlisted_cal", "shortlisted", "emp_mfg"], ascending=[False, False, False])
    rnd = {"mfg_lq": 2, "mfg_growth_2019_23": 3, "industrial_acres_osm": 0, "largest_cluster_acres": 0,
           "acres_eligible_near_hv220": 0, "min_mi_hv220_from_eligible_cluster": 2, "industrial_tco2e": 0,
           "emp_total": 0, "emp_mfg": 0}
    out.round(rnd).to_csv(OUT / "phase1_screening.csv", index=False)

    # focal zones: up to three largest eligible clusters per calibrated-shortlist candidate
    sl = set(out.loc[out[HEAD], "candidate_id"])
    fz = (near[near.candidate_id.isin(sl)].sort_values("acres", ascending=False).groupby("candidate_id").head(3)
          .merge(cand[["candidate_id", "candidate_name"]], on="candidate_id"))
    fz["hectares"] = fz.acres * 0.404686
    fz[["candidate_id", "candidate_name", "cluster_id", "nuts3", "acres", "hectares", "largest_parcel_acres",
        "port_acres", "n_polygons", "member_names", "mi_hv_220", "mi_hv_380", "restricted_site_note", "lat", "lon"]] \
        .round({"acres": 0, "hectares": 0, "largest_parcel_acres": 0, "port_acres": 0, "mi_hv_220": 2, "mi_hv_380": 2,
                "lat": 5, "lon": 5}).to_csv(OUT / "focal_zones.csv", index=False)

    summary(out, z, fz)
    geo_and_map(out, fz)


def summary(out: pd.DataFrame, z: pd.DataFrame, fz: pd.DataFrame) -> None:
    by = out.groupby("country").agg(candidates=("candidate_id", "count"), land=("pass_industrial_land", "sum"),
                                    infrastructure=("pass_critical_infrastructure", "sum"),
                                    opportunity=("pass_industrial_opportunity", "sum"), shortlisted=("shortlisted", "sum"),
                                    mfg_jobs_m=("emp_mfg", lambda s: s.sum() / 1e6))
    tot = by.sum(numeric_only=True)
    by.loc["Total"] = tot
    by["share_shortlisted"] = (by.shortlisted / by.candidates).map("{:.0%}".format)
    by["mfg_jobs_m"] = by.mfg_jobs_m.map("{:.2f}".format)
    sl = out[out.shortlisted]
    cover = sl.emp_mfg.sum() / out.emp_mfg.sum()
    fail_only = {k: int((~out[f"pass_{k}"] & out[[f"pass_{j}" for j in ("industrial_land", "critical_infrastructure",
                                                                         "industrial_opportunity") if j != k]].all(axis=1)).sum())
                 for k in ("industrial_land", "critical_infrastructure", "industrial_opportunity")}
    top = out[out[HEAD]].sort_values("emp_mfg", ascending=False).head(25)
    sc = float(out.cal_scale.iloc[0])
    slc = out[out.shortlisted_cal]
    byc = out.groupby("country").agg(candidates=("candidate_id", "count"),
                                     land=("pass_industrial_land_cal", "sum"),
                                     infrastructure=("pass_critical_infrastructure_cal", "sum"),
                                     opportunity=("pass_industrial_opportunity_cal", "sum"),
                                     shortlisted=("shortlisted_cal", "sum"))
    byc.loc["Total"] = byc.sum()
    byc["share_shortlisted"] = (byc.shortlisted / byc.candidates).map("{:.0%}".format)
    lines = [
        "# AIZ Landscape Assessment — Europe Phase 1 prototype"
        + (" (functional urban areas)" if GEO == "fine" else " (NUTS3 metro regions)"), "",
        f"Median candidate population {out.population.median():,.0f} (US pilot 61,921).", "",
        f"{len(out)} candidate geographies in {out.country.nunique()} countries -> **{len(sl)} shortlisted** "
        f"({len(sl)/len(out):.0%}; US pilot: 479 of 1,366, 35%). Shortlisted candidates hold {cover:.0%} of "
        f"manufacturing jobs in the eight countries.", "",
        f"Candidates failing only one screen: land {fail_only['industrial_land']}, infrastructure "
        f"{fail_only['critical_infrastructure']}, opportunity {fail_only['industrial_opportunity']}.", "",
        f"Industrial-land clusters >= 20 ac: {len(z):,}; >= 100 ac: {(z.acres >= 100).sum():,}; >= 100 ac within 3 mi of "
        f">= 220 kV: {((z.acres >= 100) & (z.mi_hv_220 <= 3)).sum():,}.", "",
        "## By country (US floors as written)", "", by.reset_index().to_markdown(index=False), "",
        f"## Size-calibrated variant (area-total floors x {sc:g})", "",
        f"European candidates are about {sc:g}x the US median population, so the US floors barely filter. Scaling the "
        f"area-total floors (total industrial acres, manufacturing jobs) by {sc:g} (the EU / US median candidate population ratio), with site and anchor tests unchanged, leaves **{len(slc)} of {len(out)} "
        f"shortlisted** ({len(slc)/len(out):.0%}), holding {slc.emp_mfg.sum()/out.emp_mfg.sum():.0%} of manufacturing jobs.",
        "", byc.reset_index().to_markdown(index=False), "",
        ("## Largest shortlisted candidates by manufacturing jobs" if HEAD == "shortlisted"
         else "## Largest calibrated-shortlist candidates by manufacturing jobs"), "",
        top[["candidate_name", "country", "partner_name", "emp_mfg", "mfg_lq", "industrial_tco2e",
             "largest_cluster_acres", "eligible_clusters_near_hv220_n"]]
        .assign(emp_mfg=lambda d: d.emp_mfg.map("{:,.0f}".format), mfg_lq=lambda d: d.mfg_lq.map("{:.2f}".format),
                industrial_tco2e=lambda d: (d.industrial_tco2e.fillna(0) / 1e6).map("{:.1f}".format),
                largest_cluster_acres=lambda d: d.largest_cluster_acres.map("{:,.0f}".format))
        .rename(columns={"industrial_tco2e": "heavy_industry_MtCO2e"}).to_markdown(index=False), "",
        "Screening grade only: Phase 2 ratings, tiers and research are not built for Europe. See eu/README.md.",
    ]
    (OUT / "phase1_summary.md").write_text("\n".join(lines), encoding="utf-8")
    log("\n" + "\n".join(lines[:9]))
    print(by.to_string())


def geo_and_map(out: pd.DataFrame, fz: pd.DataFrame) -> None:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from shapely.geometry import mapping, shape
    from shapely.ops import unary_union
    if GEO == "fine":
        gj = json.loads((FINE / "candidates.geojson").read_text(encoding="utf-8"))
        cgeom = {f["properties"]["candidate_id"]: shape(f["geometry"]) for f in gj["features"]}
    else:
        gj = json.loads((INTERIM / "eu_nuts3.geojson").read_text(encoding="utf-8"))
        g3 = {f["properties"]["nuts3"]: shape(f["geometry"]) for f in gj["features"]}
        n3 = pd.read_csv(INTERIM / "geo_nuts3.csv", keep_default_na=False)
        cgeom = {cid: unary_union([g3[x] for x in g.nuts3]).simplify(0.01) for cid, g in n3.groupby("candidate_id")}
    status = out.set_index("candidate_id")

    def label(r):
        x = "_cal" if HEAD.endswith("_cal") else ""
        if r[HEAD]:
            return "Shortlisted"
        fails = [k for k, f in [("land", r["pass_industrial_land" + x]), ("infrastructure", r["pass_critical_infrastructure" + x]),
                                ("opportunity", r["pass_industrial_opportunity" + x])] if not f]
        return "Fails " + (fails[0] if len(fails) == 1 else "2+ screens")
    status["map_status"] = status.apply(label, axis=1)
    feats = []
    geoms = {}
    for cid, geom in cgeom.items():
        geoms[cid] = geom
        r = status.loc[cid]
        props = {k: (None if pd.isna(v) else (v.item() if hasattr(v, "item") else v)) for k, v in r.items()}
        feats.append({"type": "Feature", "properties": {"candidate_id": cid, **props}, "geometry": mapping(geom)})
    (OUT / "eu_candidates.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": feats}),
                                                   encoding="utf-8")
    colors = {"Shortlisted": "#0b6e4f", "Fails opportunity": "#9ecae1", "Fails infrastructure": "#fdae6b",
              "Fails land": "#d9d9d9", "Fails 2+ screens": "#f0f0f0"}
    fig, ax = plt.subplots(figsize=(10, 11))
    for cid, geom in geoms.items():
        col = colors[status.loc[cid, "map_status"]]
        for p in getattr(geom, "geoms", [geom]):
            xs, ys = p.exterior.xy
            ax.fill(xs, ys, color=col, ec="white", lw=0.3 if GEO == "nuts3" else 0.1)
    ax.scatter(fz.lon, fz.lat, marker="*", s=14, c="#222222", lw=0, label="Focal industrial clusters")
    for k, v in colors.items():
        ax.fill([], [], color=v, label=f"{k} ({(status.map_status == k).sum()})")
    ax.legend(loc="upper left", fontsize=8, frameon=False)
    ax.set_title("AIZ Landscape Assessment — Europe Phase 1 prototype\n"
                 + ("Functional urban areas and LAU remainders, US floors as written" if GEO == "fine"
                    else "NUTS3 metro regions, size-calibrated screen"),
                 fontsize=11, loc="left")
    ax.set_aspect(1 / np.cos(np.radians(50)))
    ax.axis("off")
    fig.tight_layout()
    fig.savefig(OUT / "phase1_map.png", dpi=150)
    log("wrote eu_candidates.geojson and phase1_map.png")


if __name__ == "__main__":
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("--geo", choices=["nuts3", "fine"], default="nuts3",
                    help="nuts3: metro regions from whole NUTS3 regions (outputs/); fine: functional urban areas "
                         "and LAU remainders (outputs/fine/)")
    GEO = ap.parse_args().geo
    OUT = OUTPUTS / "fine" if GEO == "fine" else OUTPUTS
    OUT.mkdir(exist_ok=True)
    HEAD = "shortlisted" if GEO == "fine" else "shortlisted_cal"
    main()
