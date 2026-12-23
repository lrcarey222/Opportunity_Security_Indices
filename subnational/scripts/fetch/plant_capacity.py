"""Battery plant capacities (GWh/yr) for the technology x stage fit, from the NAATBatt database.

Source: NAATBatt Lithium-Ion Battery Supply Chain Database (National Laboratory of the Rockies, NLR, formerly
NREL, for DOE, with NAATBatt International), downloaded by a registered user:
https://www.nlr.gov/transportation/li-ion-battery-supply-chain-database. Its terms allow use and copying free of
charge provided the full notice appears in all copies of the data, and require crediting DOE/NLR/Alliance/NAATBatt
in any publication. This script therefore keeps plant-level rows in data/interim (not tracked in git); only
candidate-level totals reach outputs/, with the credit.

Pass the downloaded workbook with --file. Kept: US facilities in the "Electrode & Cell Manufacturing" (layer
cells) and "Module-Pack Manufacturing" (layer modules-packs) sheets with a capacity in GWh or MWh per year
(normalised to GWh/yr). Status: Commercial and Precommercial/Startup -> operating; Under construction, Planned,
Paused construction -> pipeline; Canceled and Bankrupt dropped. Each plant is placed in its county by its
coordinates and then in its AIZ candidate.

Refining sheets (cathode, anode, lithium) report capacity in mixed tonnage units (MT CAM, MT contained Li, MT
graphite) and are not summed here.

Output: data/interim/plant_capacity.csv (capacity_id, technology, company, facility, layer, status, status_group, capacity,
capacity_unit, lat, lon, county_fips, candidate_id, capacity_source).
"""
from __future__ import annotations

import argparse
import sqlite3
import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import DB_PATH, INTERIM, county_of, write_source  # noqa: E402

SHEETS = {"Electrode & Cell Manufacturing": "cells", "Module-Pack Manufacturing": "modules-packs"}
STATUS = {"commercial": "operating", "precommercial/startup": "operating", "pre-commercial/startup": "operating",
          "under construction": "pipeline", "planned": "pipeline", "paused construction": "pipeline"}
SOURCE = "NAATBatt Li-ion Battery Supply Chain Database (DOE/NLR/Alliance/NAATBatt), September 2026"


def to_gwh(cap, unit) -> float | None:
    u = str(unit).strip().lower().replace(" ", "")
    v = pd.to_numeric(cap, errors="coerce")
    if pd.isna(v) or v <= 0:
        return None
    if u.startswith("gwh"):
        return float(v)
    if u.startswith("mwh"):
        return float(v) / 1000
    return None


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--file", required=True, help="the downloaded NAATBatt workbook (xlsx)")
    a = ap.parse_args()
    con = sqlite3.connect(DB_PATH)
    c2c = {}
    for cid, fips in con.execute("select candidate_id, county_fips from geo_candidate"):
        for f in str(fips).split("|"):
            c2c[f] = cid
    rows = []
    for sheet, layer in SHEETS.items():
        d = pd.read_excel(a.file, sheet_name=sheet)
        d = d[d["Facility Country"].astype(str).str.strip().isin(["US", "USA", "United States"])]
        for _, r in d.iterrows():
            sg = STATUS.get(str(r["Status"]).strip().lower())
            gwh = to_gwh(r["Production Capacity"], r["Production Units"])
            if sg is None or gwh is None or pd.isna(r["Latitude"]) or pd.isna(r["Longitude"]):
                continue
            lat, lon = float(r["Latitude"]), float(r["Longitude"])
            fips = county_of(lat, lon)
            rows.append({"capacity_id": f"naatbatt:{r['ID']}", "technology": "Batteries", "company": str(r["Company"]).strip(),
                         "facility": str(r["Facility Name"]).strip(), "layer": layer, "status": r["Status"],
                         "status_group": sg, "capacity": round(gwh, 3), "capacity_unit": "GWh/yr",
                         "lat": lat, "lon": lon, "county_fips": fips, "candidate_id": c2c.get(fips),
                         "capacity_source": SOURCE})
    out = pd.DataFrame(rows)
    out.to_csv(INTERIM / "plant_capacity.csv", index=False)
    write_source("plant_capacity", name="NAATBatt Lithium-Ion Battery Supply Chain Database (cell and module/pack plants)",
                 publisher="National Laboratory of the Rockies (NLR) for DOE, with NAATBatt International",
                 url="https://www.nlr.gov/transportation/li-ion-battery-supply-chain-database",
                 license="Free use and copying provided the full DOE/NLR/Alliance/NAATBatt notice appears in all copies; "
                         "credit DOE/NLR/Alliance/NAATBatt in publications. Registration required; plant rows kept local.",
                 vintage="September 2026 download", tag="P", geography="points",
                 method=__doc__.strip().split("\n\n")[2].strip(),
                 limitations="Capacities are nameplate as reported or announced; phases may be listed separately.")
    print(out.groupby(["layer", "status_group"]).agg(plants=("capacity_id", "count"), gwh=("capacity", "sum")).round(1).to_string())
    print("not placed in a candidate:", out.candidate_id.isna().sum())


if __name__ == "__main__":
    main()
