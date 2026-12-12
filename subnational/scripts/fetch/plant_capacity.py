"""Match plant capacities (GWh, GW, t) to the CIM plants used by the technology x stage fit.

Input: a capacity table you download yourself, passed with --file. The intended source for batteries is the
NAATBatt Lithium-Ion Battery Supply Chain Database (NLR, formerly NREL;
https://www.nlr.gov/transportation/li-ion-battery-supply-chain-database). It is free but gated by a registration
form, so this script does not download it. Any xlsx/csv with a company, a state and a capacity column works; name
the columns with --company/--state/--capacity (and optionally --city, --lat/--lon, --segment, --unit).

Matching, per row of the capacity table:
  1. candidate CIM plants = same state, and the capacity row's company shares a word of 4+ letters with the CIM
     company (case-insensitive; Inc/LLC/Corp and similar dropped);
  2. if lat/lon are given, the nearest candidate within 25 miles; otherwise the single candidate, or the one whose
     layer matches --segment (cells, modules, packs, cathode, anode, ...);
  3. unmatched rows are written to plant_capacity_unmatched.csv for review, not guessed.

Output: data/interim/plant_capacity.csv (point_id, layer, capacity, capacity_unit, capacity_source, match_basis),
read by scripts/sector_fit.py.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import INTERIM, OUTPUTS, haversine_km  # noqa: E402

STOP = {"inc", "llc", "corp", "corporation", "company", "group", "america", "americas", "usa", "north", "energy",
        "battery", "batteries", "technologies", "technology", "materials", "solutions", "holdings", "the"}
STATES = {"AL": "Alabama", "AK": "Alaska", "AZ": "Arizona", "AR": "Arkansas", "CA": "California", "CO": "Colorado",
          "CT": "Connecticut", "DE": "Delaware", "DC": "District of Columbia", "FL": "Florida", "GA": "Georgia",
          "HI": "Hawaii", "ID": "Idaho", "IL": "Illinois", "IN": "Indiana", "IA": "Iowa", "KS": "Kansas",
          "KY": "Kentucky", "LA": "Louisiana", "ME": "Maine", "MD": "Maryland", "MA": "Massachusetts", "MI": "Michigan",
          "MN": "Minnesota", "MS": "Mississippi", "MO": "Missouri", "MT": "Montana", "NE": "Nebraska", "NV": "Nevada",
          "NH": "New Hampshire", "NJ": "New Jersey", "NM": "New Mexico", "NY": "New York", "NC": "North Carolina",
          "ND": "North Dakota", "OH": "Ohio", "OK": "Oklahoma", "OR": "Oregon", "PA": "Pennsylvania",
          "RI": "Rhode Island", "SC": "South Carolina", "SD": "South Dakota", "TN": "Tennessee", "TX": "Texas",
          "UT": "Utah", "VT": "Vermont", "VA": "Virginia", "WA": "Washington", "WV": "West Virginia",
          "WI": "Wisconsin", "WY": "Wyoming"}
ABBR = {v.lower(): k for k, v in STATES.items()}


def words(s) -> set[str]:
    return {w for w in re.findall(r"[a-z0-9]+", str(s).lower()) if len(w) >= 4 and w not in STOP}


def state2(s) -> str | None:
    s = str(s).strip()
    return s.upper() if s.upper() in STATES else ABBR.get(s.lower())


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--file", required=True, help="downloaded capacity table (xlsx or csv)")
    ap.add_argument("--sheet", default=0)
    ap.add_argument("--tech", default="batteries", help="which outputs/sector_fit/<tech>_plants.csv to match")
    ap.add_argument("--company", required=True)
    ap.add_argument("--state", required=True)
    ap.add_argument("--capacity", required=True)
    ap.add_argument("--unit", default="GWh", help="unit of the capacity column (or a column name holding units)")
    ap.add_argument("--lat")
    ap.add_argument("--lon")
    ap.add_argument("--segment")
    ap.add_argument("--source", default="NAATBatt Li-ion Battery Supply Chain Database (NLR)")
    a = ap.parse_args()

    f = Path(a.file)
    t = pd.read_excel(f, sheet_name=a.sheet) if f.suffix.lower() in (".xlsx", ".xls") else pd.read_csv(f)
    need = [c for c in (a.company, a.state, a.capacity, a.lat, a.lon, a.segment) if c]
    missing = [c for c in need if c not in t.columns]
    if missing:
        sys.exit(f"columns not found: {missing}; the file has: {list(t.columns)}")
    t = t[pd.to_numeric(t[a.capacity], errors="coerce") > 0].copy()
    t["_cap"] = pd.to_numeric(t[a.capacity], errors="coerce")
    t["_st"] = t[a.state].map(state2)
    t["_unit"] = t[a.unit] if a.unit in t.columns else a.unit

    p = pd.read_csv(OUTPUTS / "sector_fit" / f"{a.tech}_plants.csv")
    p = p[p.source == "CIM"].copy()
    p["_st"] = p.candidate_id.str[:2]
    p["_w"] = p.company.map(words)

    rows, miss = [], []
    for i, r in t.iterrows():
        cw = words(r[a.company])
        c = p[(p._st == r._st) & p._w.apply(lambda w: bool(w & cw))]
        basis = "company + state"
        if a.lat and a.lon and len(c) and pd.notna(r[a.lat]):
            d = haversine_km(float(r[a.lat]), float(r[a.lon]), c.lat.values, c.lon.values) / 1.609344
            c = c.assign(_d=d)[d <= 25].sort_values("_d").head(1)
            basis = "company + state + within 25 mi"
        elif a.segment and c.point_id.nunique() > 1:
            seg = str(r[a.segment]).lower()
            c = c[c.layer.str.lower().apply(lambda l: any(k in seg for k in l.split("-")))]
            basis = "company + state + segment"
        if c.point_id.nunique() == 1:
            for _, m in c.drop_duplicates(["point_id", "layer"]).iterrows():
                rows.append({"point_id": m.point_id, "layer": m.layer, "capacity": r._cap, "capacity_unit": r._unit,
                             "capacity_source": a.source, "match_basis": basis})
        else:
            miss.append({**r.drop(labels=["_cap", "_st", "_unit"]).to_dict(), "candidates_found": c.point_id.nunique()})
    out = pd.DataFrame(rows).drop_duplicates(["point_id", "layer"])
    out.to_csv(INTERIM / "plant_capacity.csv", index=False)
    pd.DataFrame(miss).to_csv(INTERIM / "plant_capacity_unmatched.csv", index=False)
    print(f"matched {out.point_id.nunique()} CIM plants ({len(out)} plant x layer rows); unmatched rows: {len(miss)} "
          f"(see plant_capacity_unmatched.csv)")


if __name__ == "__main__":
    main()
