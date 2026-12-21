"""IRA energy communities (DOE/NETL Energy Community data layers, 2024 release, as published on
arcgis.netl.doe.gov; NETL has not posted a 2025 update to these services).

County metrics (tag P):
  cat_energy_community_msa      1 if the county's MSA/non-MSA qualifies as an energy community
                                 (fossil-fuel employment >= 0.17% AND unemployment >= national average)
  cat_fossil_employment_area    1 if the MSA/non-MSA meets the fossil-fuel employment threshold
                                 (whether or not it meets the unemployment test)
  cat_coal_closure_tracts_n     number of 2020 census tracts in the county that are coal-closure
                                 energy communities (closure tract or directly adjoining)
  cat_coal_closure_direct_tracts_n  tracts with a coal mine closure (since 1999) or coal generator
                                 retirement (since 2009) themselves
Run: python scripts/fetch/energy_communities.py
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import raw_dir, write_county_metrics, write_evidence, write_source  # noqa: E402
from _partner_helpers import UA, OLD_TO_NEW, assign_county, counties, rekey_flag  # noqa: E402

SID = "energy_communities"
BASE = "https://arcgis.netl.doe.gov/server/rest/services/Hosted"
LAYERS = {
    "ec": "2024_MSAs_NonMSAs_that_are_Energy_Communities",
    "ffe": "2024_MSAs_NonMSAs_that_only_meet_the_FFE_Threshold",
    "coal": "2024_Coal_Closure_Energy_Communities",
}


def fetch_layer(name: str) -> pd.DataFrame:
    rows, off = [], 0
    while True:
        p = raw_dir(SID) / f"{name}_{off}.json"
        if not p.exists():
            r = requests.get(f"{BASE}/{name}/FeatureServer/0/query",
                             params={"where": "1=1", "outFields": "*", "returnGeometry": "false",
                                     "resultOffset": off, "resultRecordCount": 2000,
                                     "orderByFields": "objectid_1", "f": "json"},
                             headers={"User-Agent": UA}, timeout=180)
            r.raise_for_status()
            p.write_text(r.text, encoding="utf-8")
        feats = json.loads(p.read_text(encoding="utf-8"))["features"]
        rows += [f["attributes"] for f in feats]
        if len(feats) < 2000:
            break
        off += 2000
    return pd.DataFrame(rows)


def tract_centroids(geoids: list[str]) -> dict:
    """Centroids of selected coal-closure tracts (used only to re-key split counties)."""
    p = raw_dir(SID) / "coal_tracts_split_counties_geom.json"
    if not p.exists():
        where = "geoid_tract_2020 IN (" + ",".join(f"'{g}'" for g in geoids) + ")"
        r = requests.post(f"{BASE}/{LAYERS['coal']}/FeatureServer/0/query",
                          data={"where": where, "outFields": "geoid_tract_2020", "returnGeometry": "true",
                                "outSR": 4326, "maxAllowableOffset": 0.005, "f": "json"},
                          headers={"User-Agent": UA}, timeout=180)
        r.raise_for_status()
        p.write_text(r.text, encoding="utf-8")
    out = {}
    for f in json.loads(p.read_text(encoding="utf-8"))["features"]:
        ring = f["geometry"]["rings"][0]
        out[f["attributes"]["geoid_tract_2020"]] = (sum(y for _, y in ring) / len(ring), sum(x for x, _ in ring) / len(ring))
    return out


def main() -> None:
    frame = counties()
    valid = set(frame.county_fips)
    ec, ffe, coal = (fetch_layer(LAYERS[k]) for k in ("ec", "ffe", "coal"))
    print("rows", len(ec), len(ffe), len(coal))

    ec_yes = ec[ec.ec_qual_status.astype(str).str.lower().eq("yes")].geoid_cty_2020.astype(str).str.zfill(5)
    ffe_yes = pd.concat([ec[ec.fee_qual_status.astype(str).str.lower().eq("yes")].geoid_cty_2020,
                         ffe.geoid_cty_2020]).astype(str).str.zfill(5)
    ec_set, ffe_set = set(rekey_flag(ec_yes)), set(rekey_flag(ffe_yes))

    coal["geoid_tract_2020"] = coal.geoid_tract_2020.astype(str).str.zfill(11)
    coal["fips"] = coal.geoid_tract_2020.str[:5]
    coal["direct"] = (coal.mine_closure.astype(str).eq("Yes") | coal.generator_closure.astype(str).eq("Yes")).astype(int)
    split = coal[coal.fips.isin([k for k, v in OLD_TO_NEW.items() if len(v) != 1 or k.startswith("09")])]
    if len(split):
        cents = tract_centroids(split.geoid_tract_2020.tolist())
        for i, r in split.iterrows():
            la, lo = cents.get(r.geoid_tract_2020, (None, None))
            coal.loc[i, "fips"] = assign_county(la, lo) or r.fips
    coal["fips"] = coal.fips.map(lambda f: OLD_TO_NEW.get(f, [f])[0] if len(OLD_TO_NEW.get(f, [f])) == 1 else f)
    bad = set(coal.fips) - valid
    if bad:
        print("WARNING coal tracts outside frame:", bad)
    cc = coal[coal.fips.isin(valid)].groupby("fips").agg(n=("geoid_tract_2020", "nunique"), d=("direct", "sum"))

    df = frame[["county_fips"]].copy()
    df["ec"] = df.county_fips.isin(ec_set).astype(int)
    df["ffe"] = df.county_fips.isin(ffe_set).astype(int)
    df["n"] = df.county_fips.map(cc.n).fillna(0).astype(int)
    df["d"] = df.county_fips.map(cc.d).fillna(0).astype(int)
    vint = "2024 (statistical areas as of 31 May 2024; coal closures as of 7 Jun 2024)"
    rows = []
    for col, mid, unit, note in [
        ("ec", "cat_energy_community_msa", "0/1", "MSA/non-MSA meets fossil-fuel employment and unemployment tests (IRS Notice 2024-48 list)"),
        ("ffe", "cat_fossil_employment_area", "0/1", "MSA/non-MSA meets the 0.17% fossil-fuel employment threshold"),
        ("n", "cat_coal_closure_tracts_n", "tracts", "2020 tracts that are coal-closure energy communities (closure or adjoining)"),
        ("d", "cat_coal_closure_direct_tracts_n", "tracts", "2020 tracts with a coal mine closure since 1999 or coal unit retirement since 2009"),
    ]:
        rows.append(pd.DataFrame({"county_fips": df.county_fips, "metric_id": mid, "value": df[col],
                                  "unit": unit, "vintage": vint, "tag": "P", "notes": note}))
    m = pd.concat(rows, ignore_index=True)
    p = write_county_metrics(SID, m)
    print(p, len(m), {c: int(df[c].astype(bool).sum()) for c in ["ec", "ffe", "n", "d"]})

    # Statewide context evidence: share of counties that are energy communities
    st = df.assign(state=frame.state.values).groupby("state").agg(n=("ec", "size"), ec=("ec", "sum"), coal=("n", "sum"))
    ev = [{"geo_id": s, "dimension_id": "fit_catalytic",
           "finding": f"{int(r.ec)} of {int(r.n)} counties sit in an IRA statistical-area energy community; {int(r.coal)} coal-closure energy-community tracts (2024 DOE/NETL layers).",
           "direction": "+" if r.ec or r.coal else "0", "source_name": "DOE/NETL IRA Energy Community Data Layers (2024)",
           "source_url": "https://edx.netl.doe.gov/dataset/ira-energy-community-data-layers", "source_date": "2024-06-07"}
          for s, r in st.iterrows()]
    write_evidence(SID, pd.DataFrame(ev))
    write_source(
        SID, name="IRA Energy Community Data Layers (statistical areas and coal closure tracts)",
        publisher="US DOE National Energy Technology Laboratory (NETL) / Interagency Working Group on Coal & Power Plant Communities",
        url="https://edx.netl.doe.gov/dataset/ira-energy-community-data-layers ; " + BASE,
        license="US federal government work (public domain)", vintage=vint, tag="P",
        geography="county (statistical-area layer is published by county) and 2020 census tract (coal closure)",
        method=("Attribute tables pulled from the NETL ArcGIS FeatureServer layers (no geometry). County flags from "
                "the energy-community and FFE-only statistical-area layers; coal-closure tracts counted per county."),
        limitations=("Latest layers published by NETL are the 2024 update; the IRS 2025 statistical-area list "
                     "(Notice 2025-31) is not in these services, so status may have changed for 2025+. Energy-community "
                     "status is a tax-credit bonus eligibility designation, not a measure of industrial capability. "
                     "The 45/48 bonuses were narrowed by the 2025 reconciliation law (OBBBA) phase-outs for wind/solar, "
                     "reducing their catalytic value for some technologies. Connecticut planning regions inherit their "
                     "dominant old county's statistical-area flag; coal tracts in split counties re-keyed by tract centroid."),
    )


if __name__ == "__main__":
    main()
