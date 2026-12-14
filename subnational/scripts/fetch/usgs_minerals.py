"""USGS mines, mineral plants and deposits for the Extraction stage of the technology x stage fit.

Two USGS sources (public domain; acknowledgment of the USGS requested):

* Active Mines and Mineral Processing Plants in the United States in 2003 (mrdata.usgs.gov/mineplant):
  6,785 active mines (M) and plants (P) by commodity. Kept as status_group "operating", with status
  "Active 2003". The vintage is old: a site that was active in 2003 may have closed, and projects since 2003
  (e.g. new lithium mines) are missing.
* Mineral Resources Data System (MRDS; mrdata.usgs.gov/mrds), last broadly updated in the mid-2000s: deposits
  with a development status. Producers, past producers and prospects whose first or second commodity matches are
  kept as status_group "deposit" (a resource-endowment signal, not a plant); occurrences and unknowns are dropped.

Current lithium, nickel and graphite projects come from the Clean Investment Monitor instead (they appear in the
Refining stage, because CIM files integrated mine-to-chemical projects under Critical Minerals).

Output: data/interim/usgs_minerals.csv with site_id, source, name, company, commodity, site_type, status,
status_group, lat, lon, state, county_fips.
"""
from __future__ import annotations

import io
import re
import sys
import zipfile
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import INTERIM, county_of, raw_dir, write_source  # noqa: E402

UA = {"User-Agent": "aiz-landscape-assessment/0.1 (research)"}
MINEPLANT = "https://mrdata.usgs.gov/mineplant/mineplant-csv.zip"
MRDS = "https://mrdata.usgs.gov/mrds/mrds-csv.zip"
# commodities used by config/sector_fit/*.yml (battery, solar and grid minerals)
KEEP = r"(?i)lithium|nickel|cobalt|graphite|manganese|copper|bauxite|alumin|silica|quartz|silicon"
DEPOSIT_STATUS = {"Producer", "Past Producer", "Prospect"}


def get(url: str, dest: Path) -> Path:
    if not dest.exists() or dest.stat().st_size == 0:
        r = requests.get(url, headers=UA, timeout=900)
        r.raise_for_status()
        dest.write_bytes(r.content)
    return dest


def main() -> None:
    d = raw_dir("usgs_minerals")
    z = zipfile.ZipFile(get(MINEPLANT, d / "mineplant-csv.zip"))
    mp = pd.read_csv(io.BytesIO(z.read("mineplant.csv")), encoding="latin-1")
    mp = mp[mp.COMMODITY.str.contains(KEEP, na=False)]
    a = pd.DataFrame({
        "site_id": "mineplant-" + mp.id.astype(str), "source": "USGS mineplant 2003", "name": mp.SITE_NAME,
        "company": mp.COMPANY_NA, "commodity": mp.COMMODITY,
        "site_type": mp.PLANT_MIN.map({"M": "mine", "P": "plant"}).fillna("mine or plant"),
        "status": "Active 2003", "status_group": "operating", "lat": mp.LATITUDE, "lon": mp.LONGITUDE,
        "state": mp.STATE_LOCA})

    z = zipfile.ZipFile(get(MRDS, d / "mrds-csv.zip"))
    r = pd.read_csv(io.BytesIO(z.read("mrds.csv")), encoding="latin-1", low_memory=False,
                    usecols=["dep_id", "site_name", "latitude", "longitude", "country", "state", "commod1", "commod2",
                             "dev_stat", "oper_type"])
    r = r[(r.country == "United States") & r.dev_stat.isin(DEPOSIT_STATUS)]
    com = r.commod1.fillna("") + "," + r.commod2.fillna("")
    r = r[com.str.contains(KEEP)]
    b = pd.DataFrame({
        "site_id": "mrds-" + r.dep_id.astype(str), "source": "USGS MRDS", "name": r.site_name, "company": None,
        "commodity": (r.commod1.fillna("") + "; " + r.commod2.fillna("")).str.strip("; "),
        "site_type": r.oper_type.fillna("deposit").str.lower(), "status": r.dev_stat, "status_group": "deposit",
        "lat": r.latitude, "lon": r.longitude, "state": r.state})
    out = pd.concat([a, b], ignore_index=True).dropna(subset=["lat", "lon"])
    out["county_fips"] = [county_of(float(la), float(lo)) for la, lo in zip(out.lat, out.lon)]
    out = out[out.county_fips.notna()]
    out.to_csv(INTERIM / "usgs_minerals.csv", index=False)
    write_source("usgs_minerals", name="USGS active mines and mineral plants (2003) and MRDS deposits",
                 publisher="U.S. Geological Survey", url=f"{MINEPLANT}; {MRDS}",
                 license="Public domain (USGS); acknowledgment requested",
                 vintage="mineplant: active in 2003; MRDS: records mostly before 2005", tag="P", geography="points",
                 method=__doc__.strip().split("\n\n")[1].strip(),
                 limitations="Both sources are old: sites active in 2003 may have closed and new projects are missing. "
                             "MRDS development status is as recorded, often decades ago.")
    print(out.groupby(["source", "status_group"]).size().to_string())
    for k in ["Lithium", "Nickel", "Cobalt", "Graphite", "Manganese", "Copper", "Alumin", "Silica|Quartz|Silicon"]:
        s = out[out.commodity.str.contains(k, case=False)]
        print(k, s.groupby("status_group").size().to_dict())


if __name__ == "__main__":
    main()
