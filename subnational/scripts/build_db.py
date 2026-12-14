"""Load the interim data layer into the AIZ SQLite database and derive candidate-level metrics.

Tables written (see docs/data_dictionary.md):
  geo_county, geo_candidate                 geography frame
  source                                    one row per source manifest
  metric                                    metric registry (dimension, unit, aggregation, tag, coverage)
  county_metric                             long county metrics, as fetched
  candidate_metric                          long candidate metrics (counties rolled up + derived)
  asset_point                               every point layer (facilities, substations, clusters, ...)
  industrial_zone                           industrial-land clusters with infrastructure proximity
  evidence                                  qualitative (R) evidence rows
  state_context                             state-level tables, long format
  pea_context                               readiness-system PEA context
"""
from __future__ import annotations

import json
import re
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import DB_PATH, INTERIM, to_ecef_km  # noqa: E402

MI_PER_KM = 0.621371
DIM_BY_PREFIX = {
    "comp": "fit_competitiveness", "decarb": "fit_decarbonization", "feas": "fit_feasibility",
    "cat": "fit_catalytic", "demo": "fit_demonstration", "people": "rdy_people", "prop": "rdy_property",
    "power": "rdy_power", "permit": "rdy_permitting", "partner": "rdy_partner", "ctx": "context",
}


def aggregation_for(metric_id: str, values: pd.Series) -> str:
    m = metric_id
    if re.search(r"_lq$", m):
        return "mean_private_emp"
    if re.search(r"(_wage)$", m):
        return "mean_mfg_emp"
    if re.search(r"unemployment_rate$", m):
        return "mean_labor_force"
    if re.search(r"(_min_|_min$)", m):
        return "min"
    if re.search(r"(^prop_largest|_max_|_max$|largest)", m):
        return "max"
    if re.search(r"(severity|_present$|_member$|_current$|_msa$|_area$|_flag$|restrictive$)", m):
        return "max"
    if re.search(r"(setback|_max_plant)", m):
        return "max"
    if re.search(r"(tribal_land_share|tribal_otsa_share)", m):
        return "mean_land"
    if re.search(r"(_share$|_rate$|_pct$|_score$|_rank$|_cents_kwh$|_ratio$|per_|_index$|_mean_)", m):
        return "mean_pop"
    v = pd.to_numeric(values, errors="coerce").dropna()
    if len(v) and v.isin([0, 1]).all() and not re.search(r"_n$|_n_", m):
        return "max"
    return "sum"


def load_interim():
    cm, pts, ev, src = [], [], [], []
    for p in sorted(INTERIM.glob("*__county_metrics.csv")):
        d = pd.read_csv(p, dtype={"county_fips": str})
        d["value"] = pd.to_numeric(d["value"], errors="coerce")
        cm.append(d)
    for p in sorted(INTERIM.glob("*__points.csv")):
        d = pd.read_csv(p, dtype={"county_fips": str, "point_id": str}, low_memory=False)
        pts.append(d)
    for p in sorted(INTERIM.glob("*__evidence.csv")):
        ev.append(pd.read_csv(p, dtype=str))
    for p in sorted(INTERIM.glob("*__source.json")):
        try:
            src.append(json.loads(p.read_text(encoding="utf-8")))
        except Exception as e:  # noqa: BLE001
            print("bad manifest", p.name, e)
    return (pd.concat(cm, ignore_index=True) if cm else pd.DataFrame(),
            pts, pd.concat(ev, ignore_index=True) if ev else pd.DataFrame(), pd.DataFrame(src))


def roll_up(cm: pd.DataFrame, geo: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    """County -> candidate aggregation using the inferred rule per metric."""
    wide_w = cm[cm.metric_id.isin(["people_private_emp", "people_mfg_emp", "people_labor_force"])] \
        .pivot_table(index="county_fips", columns="metric_id", values="value", aggfunc="first")
    g = geo.set_index("county_fips")[["candidate_id", "population", "land_sqmi"]].join(wide_w, how="left")
    reg, out = [], []
    for mid, d in cm.groupby("metric_id"):
        agg = aggregation_for(mid, d.value)
        x = d[["county_fips", "value"]].dropna().set_index("county_fips").join(g, how="inner")
        if x.empty:
            continue
        wcol = {"mean_pop": "population", "mean_private_emp": "people_private_emp", "mean_mfg_emp": "people_mfg_emp",
                "mean_labor_force": "people_labor_force", "mean_land": "land_sqmi"}.get(agg)
        if wcol:
            w = x[wcol] if wcol in x else x["population"]
            w = w.fillna(0).clip(lower=0)
            x = x.assign(_w=w, _wv=w * x["value"])
            s = x.groupby("candidate_id").agg(_w=("_w", "sum"), _wv=("_wv", "sum"), n=("value", "size"),
                                              _m=("value", "mean"))
            val = np.where(s._w > 0, s._wv / s._w.replace(0, np.nan), s._m)
            r = pd.DataFrame({"candidate_id": s.index, "value": val, "n_counties": s.n.values})
        else:
            fn = {"sum": "sum", "max": "max", "min": "min"}[agg]
            s = x.groupby("candidate_id")["value"].agg([fn, "size"])
            r = pd.DataFrame({"candidate_id": s.index, "value": s[fn].values, "n_counties": s["size"].values})
        r["metric_id"] = mid
        out.append(r)
        first = d.iloc[0]
        reg.append({"metric_id": mid, "dimension_id": DIM_BY_PREFIX.get(mid.split("_")[0], "context"),
                    "unit": first.get("unit", ""), "source_id": first.get("source_id", ""), "tag": first.get("tag", "P"),
                    "vintage": str(first.get("vintage", "")), "aggregation": agg,
                    "counties_covered": int(d.value.notna().sum()),
                    "notes": "" if pd.isna(first.get("notes", "")) else str(first.get("notes", ""))[:500]})
    return pd.concat(out, ignore_index=True), pd.DataFrame(reg)


RATIOS = [  # metric_id, numerator, denominator, scale; computed over counties with both values
    ("people_mfg_share", "people_mfg_emp", "people_private_emp", 100),
    ("comp_mfg_gdp_share", "comp_mfg_gdp_musd", "ctx_gdp_total_musd", 100),
    ("people_unemployment_rate", "people_unemployed", "people_labor_force", 100),
    ("people_disadvantaged_pop_share", "people_disadvantaged_pop", "people_cejst_tract_pop", 1),
    ("people_eji_high_burden_pop_share", "people_eji_high_burden_pop", "people_eji_tract_pop", 1),
    ("power_queue_withdrawn_share", "power_queue_withdrawn_since2015_mw", "power_queue_entered_since2015_mw", 1),
]
DERIVED = [r[0] for r in RATIOS] + ["comp_mfg_emp_growth_2019_2024_pct", "comp_mfg_gdp_growth_5yr_pct",
                                    "prop_epa_brownfield_sites_per_1000sqmi"]


def derive_ratios(cm: pd.DataFrame, geo: pd.DataFrame, cand_m: pd.DataFrame) -> pd.DataFrame:
    """Replace averaged rates with ratios of candidate sums (QA: averaging small-base rates explodes)."""
    w = cm.pivot_table(index="county_fips", columns="metric_id", values="value", aggfunc="first")
    w = w.join(geo.set_index("county_fips")[["candidate_id", "land_sqmi"]], how="inner")
    w["land_sqmi"] = pd.to_numeric(w.land_sqmi, errors="coerce")
    out = []

    def ratio(mid, num, den, scale, minus=0.0):
        if num not in w or den not in w:
            return
        x = w[[num, den, "candidate_id"]].dropna()
        g = x.groupby("candidate_id").agg(n=(num, "sum"), d=(den, "sum"), k=(num, "size"))
        g = g[g.d > 0]
        out.append(pd.DataFrame({"candidate_id": g.index, "metric_id": mid, "value": scale * g.n / g.d - minus,
                                 "n_counties": g.k.values}))

    for mid, num, den, scale in RATIOS:
        ratio(mid, num, den, scale)
    ratio("comp_mfg_gdp_growth_5yr_pct", "comp_mfg_real_gdp_2024_musd", "comp_mfg_real_gdp_2019_musd", 100, 100)
    ratio("prop_epa_brownfield_sites_per_1000sqmi", "prop_epa_brownfield_sites_n", "land_sqmi", 1000)
    if {"comp_mfg_emp_change_2019_2024", "people_mfg_emp"} <= set(w.columns):
        x = w[["comp_mfg_emp_change_2019_2024", "people_mfg_emp", "candidate_id"]].dropna()
        g = x.groupby("candidate_id").agg(c=("comp_mfg_emp_change_2019_2024", "sum"), e=("people_mfg_emp", "sum"),
                                          k=("people_mfg_emp", "size"))
        g = g[(g.e - g.c) > 0]
        out.append(pd.DataFrame({"candidate_id": g.index, "metric_id": "comp_mfg_emp_growth_2019_2024_pct",
                                 "value": 100 * g.c / (g.e - g.c), "n_counties": g.k.values}))
    if not out:
        return cand_m
    new = pd.concat(out, ignore_index=True)
    print(f"derived ratios: {sorted(new.metric_id.unique())}")
    keep = cand_m[~cand_m.metric_id.isin(new.metric_id.unique())]
    return pd.concat([keep, new[cand_m.columns]], ignore_index=True)


def kv_of(df: pd.DataFrame) -> pd.Series:
    # first voltage column that actually has values for this layer (attribute JSON carries every column of the
    # source file, so e.g. transmission vertices have an all-empty max_kv next to a populated kv)
    for c in ["max_kv", "kv", "voltage_kv", "VOLTAGE", "voltage"]:
        if c in df.columns and pd.to_numeric(df[c], errors="coerce").notna().any():
            v = pd.to_numeric(df[c], errors="coerce")
            if c in ("VOLTAGE", "voltage") and v.max() > 2000:
                v = v / 1000
            return v
    return pd.Series(np.nan, index=df.index)


def nearest_km(src_xyz: np.ndarray, tgt: pd.DataFrame) -> np.ndarray:
    if tgt is None or tgt.empty:
        return np.full(len(src_xyz), np.nan)
    tree = cKDTree(to_ecef_km(tgt.lat.values, tgt.lon.values))
    d, _ = tree.query(src_xyz, k=1)
    return d


# Single-owner federal, defense, laboratory and test sites that OSM tags landuse=industrial but that are not
# open to new industrial tenants (QA finding). Matched on the cluster's top OSM member names.
RESTRICTED_RE = re.compile(
    r"\b(army|navy|naval|air force|afb|military|arsenal|ammunition|munitions?|proving (ground|center)|"
    r"test(ing)? (site|center|operations?|range|track|facility|area)|research (&|and) testing|"
    r"space (center|flight)|radar|national lab|laborator(y|ies)|TA-\d+|X-\d{3}|gaseous diffusion|"
    r"nuclear reservation|200 (east|west) area|ERDF|transportation (technology|research) center|"
    r"northrop grumman|aerojet|stennis|pantex|y-12|savannah river site|idaho national)\b", re.I)


def exclude_restricted_sites(z: pd.DataFrame) -> pd.DataFrame:
    """Drop clusters whose named members are all restricted sites; if only the first-named (largest) member is
    restricted, remove its parcel's acres. Logged so the exclusion is auditable."""
    names = z.member_names.fillna("").astype(str)
    parts = names.apply(lambda s: [x.strip() for x in s.split(";") if x.strip()])
    hit = parts.apply(lambda xs: [bool(RESTRICTED_RE.search(x)) for x in xs])
    all_hit = hit.apply(lambda h: len(h) > 0 and all(h))
    first_hit = hit.apply(lambda h: len(h) > 0 and h[0]) & ~all_hit
    z = z.copy()
    z["excluded_acres"] = 0.0
    z.loc[all_hit, "excluded_acres"] = z.loc[all_hit, "acres"]
    z.loc[first_hit, "excluded_acres"] = z.loc[first_hit, "largest_parcel_acres"].fillna(0)
    z["gross_acres"] = z.acres
    z["acres"] = (z.acres - z.excluded_acres).clip(lower=0)
    z["restricted_site_note"] = np.where(all_hit, "excluded: restricted federal/test/defense site",
                                         np.where(first_hit, "largest parcel excluded (restricted site)", ""))
    print(f"restricted-site screen: {int(all_hit.sum())} clusters dropped, {int(first_hit.sum())} trimmed, "
          f"{z.excluded_acres.sum():,.0f} ac removed")
    z = z[z.acres >= 20].copy()
    z["equiv_radius_km"] = np.sqrt(z.acres * 4046.86 / np.pi) / 1000  # from usable acres
    return z


def build_zones(points: pd.DataFrame, geo: pd.DataFrame) -> pd.DataFrame:
    layer = lambda name: points[points.layer == name].dropna(subset=["lat", "lon"])  # noqa: E731
    z = layer("industrial_cluster").copy()
    if z.empty:
        return z
    attrs = z["attrs"].apply(lambda s: json.loads(s) if isinstance(s, str) else {})
    for k in ["acres", "largest_parcel_acres", "n_polygons", "nearest_place", "member_names", "equiv_radius_km",
              "port_acres"]:
        z[k] = attrs.apply(lambda a: a.get(k))
    for k in ["acres", "largest_parcel_acres", "n_polygons", "equiv_radius_km", "port_acres"]:
        z[k] = pd.to_numeric(z[k], errors="coerce")
    z = exclude_restricted_sites(z)
    if z.equiv_radius_km.isna().all():
        z["equiv_radius_km"] = np.sqrt(z.acres * 4046.86 / np.pi) / 1000
    xyz = to_ecef_km(z.lat.values, z.lon.values)
    r = z.equiv_radius_km.fillna(0).values

    def attr_frame(name):
        d = layer(name)
        if d.empty:
            return d
        a = d["attrs"].apply(lambda s: json.loads(s) if isinstance(s, str) else {})
        extra = pd.DataFrame(list(a.values), index=d.index)
        return pd.concat([d.drop(columns=["attrs"]), extra], axis=1)

    subs = attr_frame("substation")
    tx = attr_frame("tx_vertex")
    sub_kv = kv_of(subs) if not subs.empty else pd.Series(dtype=float)
    tx_kv = kv_of(tx) if not tx.empty else pd.Series(dtype=float)
    edge = lambda d: np.clip(d - r, 0, None) * MI_PER_KM  # noqa: E731  centroid distance minus equivalent radius, in miles
    z["mi_substation_ge115kv"] = edge(nearest_km(xyz, subs[sub_kv >= 115] if len(subs) else None))
    z["mi_substation_ge230kv"] = edge(nearest_km(xyz, subs[sub_kv >= 230] if len(subs) else None))
    z["mi_substation_ge345kv"] = edge(nearest_km(xyz, subs[sub_kv >= 345] if len(subs) else None))
    z["mi_txline_ge230kv"] = edge(nearest_km(xyz, tx[tx_kv >= 230] if len(tx) else None))
    z["mi_txline_ge345kv"] = edge(nearest_km(xyz, tx[tx_kv >= 345] if len(tx) else None))
    z["mi_rail_mainline"] = edge(nearest_km(xyz, layer("rail_vertex")))
    z["mi_port"] = edge(nearest_km(xyz, layer("port")))
    z["mi_hv_230"] = np.fmin(z.mi_substation_ge230kv, z.mi_txline_ge230kv)
    z = z.merge(geo[["county_fips", "candidate_id"]], on="county_fips", how="left", suffixes=("", "_g"))
    if "candidate_id_g" in z:
        z["candidate_id"] = z["candidate_id"].fillna(z.pop("candidate_id_g"))
    keep = ["point_id", "name", "lat", "lon", "county_fips", "candidate_id", "acres", "gross_acres", "excluded_acres",
            "restricted_site_note", "largest_parcel_acres", "port_acres",
            "n_polygons", "nearest_place", "member_names", "equiv_radius_km", "mi_substation_ge115kv", "mi_substation_ge230kv",
            "mi_substation_ge345kv", "mi_txline_ge230kv", "mi_txline_ge345kv", "mi_hv_230", "mi_rail_mainline", "mi_port"]
    return z[[c for c in keep if c in z.columns]].rename(columns={"point_id": "zone_id"})


def zone_metrics(z: pd.DataFrame, fw: dict) -> pd.DataFrame:
    """Candidate metrics derived from zones (Phase 1 and Property/Power cores)."""
    p1 = fw["phase1"]["critical_infrastructure"]
    pr = next(d for d in fw["dimensions"] if d["id"] == "rdy_property")
    pw = next(d for d in fw["dimensions"] if d["id"] == "rdy_power")
    rows = []
    for cid, g in z.groupby("candidate_id"):
        big = g[g.acres >= p1["pilot_cluster_min_acres"]]
        near230 = big[big.mi_hv_230 <= p1["pilot_max_miles"]]
        freight = (g.mi_rail_mainline <= pr["pilot_freight_max_miles"]) | (g.mi_port <= pr["pilot_freight_max_miles"])
        util = g.mi_substation_ge115kv <= pr["pilot_utility_max_miles"]
        hi_prop = g[(g.acres >= pr["pilot_high_contiguous_acres"]) & freight & util]
        pw_hi = big[big.mi_hv_230 <= pw["pilot_high_miles"]]
        pw_mod = big[(big.mi_substation_ge115kv <= pw["pilot_moderate_miles"]) | (big.mi_hv_230 <= pw["pilot_moderate_miles"])]
        vals = {
            "zone_clusters_n": len(g), "zone_clusters_eligible_n": len(big),
            "zone_largest_cluster_acres": g.acres.max(), "zone_total_cluster_acres": g.acres.sum(),
            "zone_clusters_eligible_near_hv230_n": len(near230),
            "zone_acres_eligible_near_hv230": near230.acres.sum(),
            "zone_clusters_ge250ac_freight_utility_n": len(hi_prop),
            "zone_largest_served_cluster_acres": hi_prop.acres.max() if len(hi_prop) else 0,
            "zone_clusters_power_high_n": len(pw_hi), "zone_clusters_power_moderate_n": len(pw_mod),
            "zone_clusters_near_hv345_n": int((np.fmin(big.mi_substation_ge345kv, big.mi_txline_ge345kv)
                                               <= p1["pilot_max_miles"]).sum()),
            "zone_min_mi_hv230_eligible": big.mi_hv_230.min() if len(big) else np.nan,
            "zone_min_mi_rail_eligible": big.mi_rail_mainline.min() if len(big) else np.nan,
        }
        for k, v in vals.items():
            rows.append({"candidate_id": cid, "metric_id": k, "value": float(v) if pd.notna(v) else np.nan,
                         "n_counties": g.county_fips.nunique()})
    return pd.DataFrame(rows)


def main() -> None:
    import yaml

    fw = yaml.safe_load((Path(__file__).resolve().parents[1] / "config/framework.yml").read_text(encoding="utf-8"))
    geo = pd.read_csv(INTERIM / "geo_counties.csv", dtype={"county_fips": str, "cbsa_code": str, "division_code": str,
                                                           "csa_code": str, "state_fips": str})
    cand = pd.read_csv(INTERIM / "geo_candidates.csv", dtype=str)
    cm, pts, ev, src = load_interim()
    print(f"county metrics {len(cm):,} rows / {cm.metric_id.nunique()} metrics; {len(pts)} point files; "
          f"{len(ev)} evidence rows; {len(src)} sources")

    # points -> one table, attributes as JSON
    std = ["source_id", "point_id", "layer", "name", "lat", "lon", "county_fips"]
    allp = []
    for d in pts:
        extra = [c for c in d.columns if c not in std]
        d = d.copy()
        d["attrs"] = d[extra].apply(lambda r: json.dumps({k: (None if pd.isna(v) else v) for k, v in r.items()},
                                                         default=str), axis=1) if extra else "{}"
        allp.append(d[[c for c in std if c in d.columns] + ["attrs"]])
    points = pd.concat(allp, ignore_index=True) if allp else pd.DataFrame(columns=std + ["attrs"])
    points["lat"] = pd.to_numeric(points.lat, errors="coerce")
    points["lon"] = pd.to_numeric(points.lon, errors="coerce")
    points = points.merge(geo[["county_fips", "candidate_id"]], on="county_fips", how="left")

    cand_m, registry = roll_up(cm, geo)
    cand_m = derive_ratios(cm, geo, cand_m)
    registry.loc[registry.metric_id.isin(DERIVED), "aggregation"] = "ratio of candidate sums"
    zones = build_zones(points, geo)
    if not zones.empty:
        zm = zone_metrics(zones, fw)
        cand_m = pd.concat([cand_m, zm], ignore_index=True)
        reg_z = pd.DataFrame({"metric_id": zm.metric_id.unique()})
        reg_z = reg_z.assign(dimension_id="rdy_property", unit="", source_id="derived_zones", tag="P",
                             vintage="", aggregation="derived", counties_covered=np.nan,
                             notes="Derived from industrial clusters x infrastructure proximity (build_db.zone_metrics)")
        registry = pd.concat([registry, reg_z], ignore_index=True)
        zones["eligible_phase1"] = (zones.acres >= fw["phase1"]["critical_infrastructure"]["pilot_cluster_min_acres"]) & \
                                   (zones.mi_hv_230 <= fw["phase1"]["critical_infrastructure"]["pilot_max_miles"])

    # state / PEA context tables -> long
    state_rows = []
    for p in sorted(INTERIM.glob("*__state.csv")):
        d = pd.read_csv(p, dtype=str)
        lower = {c.lower(): c for c in d.columns}
        key = next((lower[k] for k in ("state", "state_abbr", "state_code", "st", "geo_id") if k in lower), d.columns[0])
        for c in d.columns:
            if c == key:
                continue
            state_rows.append(pd.DataFrame({"table": p.stem.replace("__state", ""), "state": d[key].astype(str),
                                            "field": c, "value": d[c]}))
    state_ctx = pd.concat(state_rows, ignore_index=True) if state_rows else pd.DataFrame()
    pea_ctx = pd.read_csv(INTERIM / "eig_readiness__pea.csv", dtype=str) if (INTERIM / "eig_readiness__pea.csv").exists() \
        else pd.DataFrame()

    DB_PATH.parent.mkdir(parents=True, exist_ok=True)
    if DB_PATH.exists():
        DB_PATH.unlink()
    con = sqlite3.connect(DB_PATH)
    geo.to_sql("geo_county", con, index=False)
    cand.to_sql("geo_candidate", con, index=False)
    if not src.empty:
        src.astype(str).to_sql("source", con, index=False)
    registry.to_sql("metric", con, index=False)
    cm.to_sql("county_metric", con, index=False)
    cand_m.to_sql("candidate_metric", con, index=False)
    points.to_sql("asset_point", con, index=False)
    if not zones.empty:
        zones.to_sql("industrial_zone", con, index=False)
    if not ev.empty:
        ev.to_sql("evidence", con, index=False)
    if not state_ctx.empty:
        state_ctx.to_sql("state_context", con, index=False)
    if not pea_ctx.empty:
        pea_ctx.to_sql("pea_context", con, index=False)
    for t, cols in {"county_metric": "county_fips, metric_id", "candidate_metric": "candidate_id, metric_id",
                    "asset_point": "layer, candidate_id"}.items():
        con.execute(f"CREATE INDEX ix_{t} ON {t} ({cols})")
    if not zones.empty:
        con.execute("CREATE INDEX ix_zone ON industrial_zone (candidate_id)")
    con.commit()
    con.close()
    print(f"wrote {DB_PATH}: {cand_m.metric_id.nunique()} candidate metrics, {len(points):,} points, "
          f"{len(zones):,} industrial zones")


if __name__ == "__main__":
    main()
