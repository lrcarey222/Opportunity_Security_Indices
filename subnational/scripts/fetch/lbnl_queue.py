"""LBNL "Queued Up" interconnection queue data (requests through end-2024) -> county queue metrics.

Reads ../Electro-Industrial-Geos/data/raw_cache/LBNL_Ix_Queue_Data_File_thru2024_v2.xlsx in place,
sheet '03. Complete Queue Data' (one row per interconnection request; county/state, FIPS, status,
type1-3 with mw1-3).

County assignment: the request's FIPS when it is a single valid code (retired codes re-keyed via
_power_geo.resolve_fips); otherwise each county named in county_state_pairs (or county + state),
matched by name. Requests spanning k counties are split 1/k to each (MW and counts), so county
values sum to national totals. Connecticut old counties are split equally across the planning
regions assigned to them (see _power_geo).

Outputs: lbnl_queue__county_metrics.csv, lbnl_queue__source.json
"""
from __future__ import annotations

import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import EIG, counties, write_county_metrics, write_source  # noqa: E402
from _power_geo import resolve_fips, resolve_name  # noqa: E402

SOURCE_ID = "lbnl_queue"
FILE = EIG / "data" / "raw_cache" / "LBNL_Ix_Queue_Data_File_thru2024_v2.xlsx"
VINTAGE = "Queued Up 2025 edition (requests through 2024-12-31), data file v2"

COMP = {"Solar": "solar_wind", "Wind": "solar_wind", "Offshore Wind": "solar_wind",
        "Battery": "storage", "Other Storage": "storage", "Pumped Storage": "storage", "Flywheel": "storage",
        "Gas": "gas"}


def locate(r, valid_states) -> list[str]:
    st = str(r.state).strip() if pd.notna(r.state) else ""
    if st not in valid_states:
        return []
    raw = r.fips_codes
    if pd.notna(raw):
        s = str(raw).strip()
        if s.endswith(".0"):
            s = s[:-2]
        if s.isdigit() and len(s) <= 5:
            f = resolve_fips(s)
            if f:
                return f
        elif s.isdigit() and len(s) <= 15:   # several codes concatenated (leading zero of the first dropped)
            s = s.zfill(-(-len(s) // 5) * 5)
            out = []
            for i in range(0, len(s), 5):
                for f in resolve_fips(s[i:i + 5]):
                    if f not in out:
                        out.append(f)
            if out and len(out) >= len(s) // 5:
                return out
    pairs = r.county_state_pairs
    out = []
    if pd.notna(pairs) and str(pairs).strip() and "," in str(pairs):
        for part in str(pairs).split(";"):
            if "," not in part:
                continue
            name, pst = part.rsplit(",", 1)
            for f in resolve_name(pst.strip(), name.strip()):
                if f not in out:
                    out.append(f)
    if not out and pd.notna(r.county):
        for chunk in str(r.county).replace("/", ";").replace(" and ", ";").split(";"):
            for f in resolve_name(st, chunk.strip()):
                if f not in out:
                    out.append(f)
    return out


def main() -> None:
    print("reading", FILE.name)
    q = pd.read_excel(FILE, sheet_name="03. Complete Queue Data", header=1, na_values=["NA"],
                      dtype={"fips_codes": str})
    q = q[q.q_id.notna()].reset_index(drop=True)
    for c in ["mw1", "mw2", "mw3", "q_year"]:
        q[c] = pd.to_numeric(q[c], errors="coerce")
    for c in ["mw1", "mw2", "mw3"]:
        q[c] = q[c].clip(lower=0).fillna(0.0)    # a handful of negative values (uprate corrections) -> 0
    q["mw_total"] = q.mw1 + q.mw2 + q.mw3
    for grp in ["solar_wind", "storage", "gas"]:
        q[f"mw_{grp}"] = sum(np.where(q[f"type{i}"].map(COMP) == grp, q[f"mw{i}"], 0.0) for i in (1, 2, 3))
    print("status:", q.q_status.value_counts().to_dict())
    act = q[q.q_status == "active"]
    print(f"active: {len(act):,} requests, {act.mw_total.sum()/1e3:,.0f} GW (mw1+mw2+mw3); "
          f"{act.mw1.sum()/1e3:,.0f} GW mw1 only")

    g = counties()
    valid_states = set(g.state)
    q["fips_list"] = [locate(r, valid_states) for r in q.itertuples()]
    q["k"] = q.fips_list.str.len()
    in_scope = q.state.isin(valid_states)
    unloc = q[in_scope & (q.k == 0)]
    print(f"in-scope requests: {in_scope.sum():,}; unlocated: {len(unloc):,} "
          f"({unloc.mw_total.sum()/q[in_scope].mw_total.sum():.1%} of MW); active unlocated: "
          f"{(unloc.q_status=='active').sum()} ({unloc[unloc.q_status=='active'].mw_total.sum()/1e3:.1f} GW)")
    print("unlocated by state (top):", unloc.state.value_counts().head(8).to_dict())
    print("sample unlocated:", unloc[["county", "state", "county_state_pairs", "fips_codes"]].head(8).values.tolist())
    print("multi-county requests:", int((q.k > 1).sum()))

    x = q[q.k > 0].explode("fips_list").rename(columns={"fips_list": "county_fips"})
    w = 1.0 / x.k
    x["n_w"] = w
    for c in ["mw_total", "mw_solar_wind", "mw_storage", "mw_gas"]:
        x[c] = x[c] * w
    a = x[x.q_status == "active"].groupby("county_fips")
    since = x[x.q_year >= 2015]
    agg = pd.DataFrame({
        "power_queue_active_mw": a.mw_total.sum(),
        "power_queue_active_n": a.n_w.sum(),
        "power_queue_active_storage_mw": a.mw_storage.sum(),
        "power_queue_active_solar_wind_mw": a.mw_solar_wind.sum(),
        "power_queue_active_gas_mw": a.mw_gas.sum(),
        "power_queue_entered_since2015_mw": since.groupby("county_fips").mw_total.sum(),
        "power_queue_withdrawn_since2015_mw": since[since.q_status == "withdrawn"].groupby("county_fips").mw_total.sum(),
        "power_queue_operational_since2015_mw": since[since.q_status == "operational"].groupby("county_fips").mw_total.sum(),
    })
    agg = g[["county_fips"]].set_index("county_fips").join(agg).fillna(0.0)
    agg["power_queue_withdrawn_share"] = np.where(agg.power_queue_entered_since2015_mw > 0,
                                                  agg.power_queue_withdrawn_since2015_mw / agg.power_queue_entered_since2015_mw,
                                                  np.nan)
    units = {"power_queue_active_n": "requests", "power_queue_withdrawn_share": "share (0-1)"}
    notes = {
        "power_queue_active_mw": "Active generation+storage interconnection requests, MW (mw1+mw2+mw3; hybrids count both components)",
        "power_queue_active_n": "Active requests (fractional where a request spans several counties)",
        "power_queue_active_storage_mw": "Active queue MW of battery / other storage / pumped storage components (standalone + hybrid)",
        "power_queue_active_solar_wind_mw": "Active queue MW of solar, onshore and offshore wind components",
        "power_queue_active_gas_mw": "Active queue MW of natural-gas components",
        "power_queue_entered_since2015_mw": "MW of requests entering the queue 2015-2024 (any status); denominator of withdrawn share",
        "power_queue_withdrawn_since2015_mw": "MW of 2015-2024 requests since withdrawn; numerator of withdrawn share",
        "power_queue_operational_since2015_mw": "MW of 2015-2024 requests now operational",
        "power_queue_withdrawn_share": "Withdrawn MW / MW entered 2015-2024; aggregate as ratio of summed numerator and denominator. Undefined (omitted) where nothing entered",
    }
    rows = []
    for mid in agg.columns:
        d = agg[[mid]].reset_index().rename(columns={mid: "value"}).dropna(subset=["value"])
        d["metric_id"], d["unit"], d["notes"] = mid, units.get(mid, "MW"), notes[mid]
        d["value"] = d["value"].round(4 if mid.endswith("share") or mid.endswith("_n") else 2)
        rows.append(d)
    out = pd.concat(rows)
    out["vintage"], out["tag"] = VINTAGE, "P"
    write_county_metrics(SOURCE_ID, out)

    print("national totals:", (agg.drop(columns="power_queue_withdrawn_share").sum() / 1).round(0).to_dict())
    print("counties with active queue:", int((agg.power_queue_active_mw > 0).sum()),
          "| with withdrawn share defined:", int(agg.power_queue_withdrawn_share.notna().sum()))
    print("national withdrawn share since 2015:",
          round(agg.power_queue_withdrawn_since2015_mw.sum() / agg.power_queue_entered_since2015_mw.sum(), 3))
    print(agg.sort_values("power_queue_active_mw", ascending=False).head(8)[
        ["power_queue_active_mw", "power_queue_active_n", "power_queue_withdrawn_share"]].round(2).to_string())

    write_source(
        SOURCE_ID,
        name="Queued Up: interconnection queue data (LBNL)",
        publisher="Lawrence Berkeley National Laboratory, Energy Markets & Policy",
        url="https://emp.lbl.gov/queues",
        license="Public; free with attribution to LBNL",
        vintage=VINTAGE,
        tag="P",
        geography="Interconnection request x county (FIPS / county names) aggregated to 2023 counties",
        method=("Sheet '03. Complete Queue Data' of the data file cached by the readiness system. Request MW = "
                "mw1+mw2+mw3 (hybrids count generation and storage components). Component MW classified by "
                "type1-3: solar/wind/offshore wind; battery/other storage/pumped storage/flywheel; gas. County from "
                "fips_codes when it is one valid code (retired codes re-keyed: CT old counties -> planning regions "
                "via reverse PEA_LOOKUP_ALIAS + Tolland->Capitol; 02261, 02270, 46113, 51515 renamed), otherwise "
                "name-matched counties in county_state_pairs or county; multi-county requests split equally. "
                "Withdrawn share = withdrawn MW / MW of requests with q_year 2015-2024."),
        limitations=("Generation/storage interconnection requests only: says nothing directly about LOAD interconnection "
                     "(large industrial/data-centre loads), substation headroom or timelines for new loads. Vintage is "
                     "end-2024; queues changed materially in 2025-26 (cluster-study reforms, PJM/MISO/SPP transitions, "
                     "CAISO cluster 15 non-resubmissions counted as withdrawn). Coverage gaps: some non-ISO utilities "
                     "do not publish withdrawn/operational history; about 3,000 requests (mostly older/withdrawn, "
                     "notably MISO/SPP/TX rows lacking county) cannot be located to a county and are excluded. Equal "
                     "splitting of multi-county and Connecticut requests is an approximation. A large active queue "
                     "signals both grid-access appetite and congestion; withdrawn share is a noisy proxy for "
                     "interconnection difficulty (also reflects speculative requests)."),
    )


if __name__ == "__main__":
    main()
