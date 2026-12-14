"""State power context from the Electro-Industrial readiness system (read in place, not recomputed).

Pulls the state-level power metrics that ../Electro-Industrial-Geos/outputs/current/metric_scores_current.csv
already computes (EIA-861M industrial price level/trend and industrial load, EIA-860M capacity additions,
clean share and construction pipeline, LBNL queue ratio / completion / time-to-COD) with their 0-100 scores and
provenance. Licensed inputs (e.g. BNEF data-centre capacity) are deliberately excluded.

Outputs: data/interim/eig_power__state.csv (long: one row per state x metric), eig_power__source.json
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, INTERIM, counties, write_source  # noqa: E402

SOURCE_ID = "eig_power"
METRICS = [
    "pos_power_industrial_price", "mom_industrial_price_change_12m", "mom_industrial_price_change_24m",
    "mom_industrial_price_change_36m", "sec_industrial_load_mwh_per_capita", "mom_industrial_sales_growth_12m",
    "mom_industrial_sales_growth_36m", "pos_power_clean_capacity_share", "sec_clean_firm_mw_per_capita",
    "sec_solar_mw_per_capita", "sec_storage_mw_per_capita", "mom_capacity_additions_pct_12m",
    "mom_capacity_additions_pct_36m", "mom_storage_additions_per_capita_36m",
    "exec_power_pipeline_under_construction_pct", "pos_power_ix_queue_ratio", "exec_power_ix_completion_rate",
    "exec_power_ix_months_to_cod",
]


def main() -> None:
    cur = EIG / "outputs" / "current"
    m = pd.read_csv(cur / "metric_scores_current.csv", dtype={"geo_id": str})
    prov = pd.read_csv(cur / "provenance_current.csv")
    m = m[(m.geo_level == "state") & m.metric_id.isin(METRICS)].copy()
    m["state_fips"] = m.geo_id.str.split(":").str[1].str.zfill(2)
    st = counties()[["state_fips", "state"]].drop_duplicates()
    st["state_fips"] = st.state_fips.astype(str).str.zfill(2)
    m = m.merge(st, on="state_fips", how="inner")
    p = prov.drop_duplicates("metric_id").set_index("metric_id")
    m["metric_name"] = m.metric_id.map(p["name"])
    m["provider"] = m.metric_id.map(p["provider"])
    m["direction_in_eig"] = m.metric_id.map(p["transformation"]) if "transformation" in p else ""
    out = m[["state", "state_fips", "metric_id", "metric_name", "value", "score", "vintage", "period_end", "source_id",
             "provider", "quality_flag", "imputed", "notes", "as_of"]].rename(
        columns={"score": "eig_score_0_100", "source_id": "eig_source_id", "as_of": "eig_as_of"})
    out.insert(0, "source_id", SOURCE_ID)
    out = out.sort_values(["metric_id", "state"])
    p_out = INTERIM / f"{SOURCE_ID}__state.csv"
    out.to_csv(p_out, index=False)
    print(f"{len(out):,} rows; {out.state.nunique()} states; metrics:")
    print(out.groupby("metric_id").agg(n=("state", "size"), vmin=("value", "min"), vmed=("value", "median"),
                                       vmax=("value", "max")).round(2).to_string())
    pr = out[out.metric_id == "pos_power_industrial_price"].set_index("state").value
    print("industrial price low/high:", pr.nsmallest(5).round(2).to_dict(), pr.nlargest(5).round(2).to_dict())
    missing = sorted(set(st.state) - set(out.state))
    print("states missing:", missing)

    write_source(
        SOURCE_ID,
        name="Electro-Industrial readiness system: state power metrics",
        publisher="RMI (Electro-Industrial-Geos readiness index; underlying data EIA-861M, EIA-860M, LBNL)",
        url="../Electro-Industrial-Geos/outputs/current/metric_scores_current.csv",
        license="Derived from public EIA and LBNL data",
        vintage=f"readiness run as of {out.eig_as_of.max()}; EIA-861M through 2026-09, EIA-860M 2026-08, LBNL thru2024_v2",
        tag="P",
        geography="State (50 states; DC not scored by the readiness system)",
        method=("Copied state-level values and 0-100 scores for the listed power metrics from the readiness system's "
                "current output, with its provenance (vintage, period_end, quality flag). Values are not recomputed. "
                "The industrial price (trailing 12-month mean, c/kWh) and its 12/24/36-month change give a more "
                "recent price picture than EIA-861 2024."),
        limitations=("State resolution only; DC absent. Scores are the readiness system's normalisations "
                     "(benchmark 2024Q4), not AIZ ratings. No large-load interconnection, reserve-margin or "
                     "transmission-headroom metric exists in the readiness system. Queue metrics share the LBNL "
                     "end-2024 vintage."),
    )


if __name__ == "__main__":
    main()
