"""Electro-Industrial readiness system outputs -> PEA and state tables, county metrics via each county's PEA.

Reads ../Electro-Industrial-Geos/outputs/current/*_current.csv in place (methodology 2.1.0).
Writes data/interim/eig_readiness__pea.csv, eig_readiness__state.csv, eig_readiness__county_metrics.csv,
eig_readiness__evidence.csv and the source manifest.

Run: python scripts/fetch/eig_readiness.py
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, INTERIM, counties, write_county_metrics, write_evidence, write_source  # noqa: E402

SOURCE_ID = "eig_readiness"
OUT = EIG / "outputs/current"
PILLARS = ("position", "execution", "momentum")


def load(name: str) -> pd.DataFrame:
    return pd.read_csv(OUT / f"{name}_current.csv")


def build_table() -> tuple[pd.DataFrame, dict]:
    r = load("readiness")
    meta = {k: str(r[k].iloc[0]) for k in ("as_of", "methodology_version", "normalization_version", "data_vintage")}
    base = r[["geo_id", "geo_name", "geo_level", "readiness_score", "readiness_rank", "readiness_evidence_status",
              "readiness_confidence", "readiness_coverage_pct", "position_score", "execution_score", "momentum_score",
              "top_sector", "top_sector_score", "cross_state", "constituent_states"]].copy()
    for p in PILLARS:
        d = load(p)
        base = base.merge(d[["geo_id", f"{p}_rank", "evidence_status", "confidence_score"]].rename(
            columns={"evidence_status": f"{p}_evidence_status", "confidence_score": f"{p}_confidence"}), on="geo_id", how="left")
    ex = load("execution")
    sub = [c for c in ex.columns if c.startswith("subpillar_")]
    base = base.merge(ex[["geo_id"] + sub].rename(columns={c: "execution_" + c for c in sub}), on="geo_id", how="left")
    ps = load("position")
    psub = [c for c in ps.columns if c.startswith("subpillar_")]
    base = base.merge(ps[["geo_id"] + psub].rename(columns={c: "position_" + c for c in psub}), on="geo_id", how="left")

    s = load("sector_scores").sort_values(["geo_id", "sector_rank_in_geo"])
    top3 = s.groupby("geo_id").head(3).copy()
    top3["k"] = top3.groupby("geo_id").cumcount() + 1
    wide = top3.pivot(index="geo_id", columns="k", values=["sector", "sector_score"])
    wide.columns = [f"sector{k}" if v == "sector" else f"sector{k}_score" for v, k in wide.columns]
    wide["top_3_sectors"] = top3.groupby("geo_id").apply(
        lambda g: "; ".join(f"{a} ({b:.1f})" for a, b in zip(g.sector, g.sector_score)), include_groups=False)
    base = base.merge(wide.reset_index(), on="geo_id", how="left")

    c = load("constraints")
    for p in PILLARS:
        cc = c[c.scope == p][["geo_id", "dominant_constraint", "top_3_strengths", "top_3_constraints", "top_levers"]]
        base = base.merge(cc.rename(columns={k: f"{p}_{k}" for k in cc.columns if k != "geo_id"}), on="geo_id", how="left")
    for k, v in meta.items():
        base[k] = v
    return base, meta


def main() -> None:
    t, meta = build_table()
    pea = t[t.geo_level == "pea"].rename(columns={"geo_id": "pea_id", "geo_name": "pea_name"}).drop(columns="geo_level")
    state = t[t.geo_level == "state"].copy()
    geo = counties()
    st_abbr = geo.drop_duplicates("state_fips").set_index(geo.drop_duplicates("state_fips").state_fips.astype(str).str.zfill(2)).state
    state.insert(1, "state", state.geo_id.str[6:].map(st_abbr))
    state = state.drop(columns="geo_level")
    pea.to_csv(INTERIM / f"{SOURCE_ID}__pea.csv", index=False)
    state.to_csv(INTERIM / f"{SOURCE_ID}__state.csv", index=False)

    # county metrics through the county's PEA
    g = geo[["county_fips", "pea_id"]].merge(pea, on="pea_id", how="left")
    vint = f"readiness {meta['as_of']} (data vintage {meta['data_vintage']}, methodology {meta['methodology_version']})"
    rows = []
    for mid, col, stat in [("comp_eig_readiness_score", "readiness_score", "readiness_evidence_status"),
                           ("comp_eig_position_score", "position_score", "position_evidence_status"),
                           ("comp_eig_momentum_score", "momentum_score", "momentum_evidence_status"),
                           ("feas_eig_execution_score", "execution_score", "execution_evidence_status")]:
        x = g[g[col].notna()]
        rows.append(pd.DataFrame({"county_fips": x.county_fips, "metric_id": mid, "value": x[col].round(2),
                                  "unit": "score 0-100",
                                  "notes": "PEA-level electro-industrial " + col.replace("_score", "") + " score applied to every county in the PEA; evidence status "
                                           + x[stat].astype(str) + "; aggregate with population-weighted mean"}))
    m = pd.concat(rows, ignore_index=True)
    m["vintage"] = vint
    m["tag"] = "P"
    write_county_metrics(SOURCE_ID, m)

    # qualitative evidence at state level
    ev = []
    for _, r in state.iterrows():
        for col, dim, sign in [("position_top_3_strengths", "fit_competitiveness", "+"),
                               ("position_top_3_constraints", "fit_competitiveness", "-"),
                               ("execution_top_3_constraints", "fit_feasibility", "-"),
                               ("execution_top_3_strengths", "fit_feasibility", "+"),
                               ("momentum_top_3_strengths", "fit_competitiveness", "+")]:
            if pd.notna(r.get(col)) and str(r[col]).strip():
                ev.append({"geo_id": r.state, "dimension_id": dim,
                           "finding": f"Electro-industrial readiness system {col.replace('_', ' ')}: {r[col]}",
                           "direction": sign, "source_name": "Electro-Industrial readiness system (RMI), v" + meta["methodology_version"],
                           "source_url": "../Electro-Industrial-Geos/outputs/current/constraints_current.csv",
                           "source_date": meta["as_of"]})
    write_evidence(SOURCE_ID, pd.DataFrame(ev))

    missing_pea = sorted(set(geo.pea_id) - set(pea.pea_id))
    write_source(
        SOURCE_ID,
        name="Electro-Industrial readiness system - readiness, position, execution, momentum, sector scores and constraints",
        publisher="RMI (internal readiness system, ../Electro-Industrial-Geos)",
        url="../Electro-Industrial-Geos/outputs/current/",
        license="Internal RMI research output; inputs are public and licensed sources documented in its source registry",
        vintage=f"as_of {meta['as_of']}; data vintage {meta['data_vintage']}; methodology {meta['methodology_version']}; normalization {meta['normalization_version']}",
        tag="P",
        geography=f"FCC PEA ({len(pea)}) and state ({len(state)}); county metrics inherit their PEA's score",
        method=("Tables copied by column from the *_current.csv outputs: scores, ranks, evidence status and confidence per pillar; "
                "top 3 sectors by sector_rank_in_geo; per-pillar dominant constraint, top 3 strengths/constraints and levers; "
                "execution subpillars (construction workforce, permitting rules, policy activity/quality, generation pipeline, "
                "interconnection, conversion, energy projects) and position subpillars. County metrics = the county's PEA value "
                "(geo_counties.pea_id)."),
        limitations=("Scores are relative (0-100 benchmark-normalized) and built for electro-industrial sectors (semiconductors, "
                     "batteries, grid equipment, EVs, solar, clean firm, data centres, motors/drives), not heavy-industry "
                     "decarbonization. Most PEAs have 'limited' evidence status (419 of 461 geographies); readiness is blank for "
                     "'insufficient_evidence' geographies. PEA scores are uniform across all counties in the PEA, so they do not "
                     "discriminate within a PEA, and multi-state PEAs mix state policy contexts (see cross_state). "
                     f"PEAs in the county frame without readiness rows: {missing_pea}. State table has 50 states (no DC row)."),
    )
    print(f"pea {len(pea)}, state {len(state)}, metric rows {len(m)}, evidence {len(ev)}; PEAs missing: {missing_pea}")
    print(m.groupby("metric_id").agg(n=("value", "size"), mean=("value", "mean"), mn=("value", "min"), mx=("value", "max")))


if __name__ == "__main__":
    main()
