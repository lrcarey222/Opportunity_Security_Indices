"""Qualified Opportunity Zones (CDFI Fund designated tract list, 2018) -> county counts.

The 8,764 QOZs designated in 2018 are 2010 census tracts; the county is the first five digits of the
tract GEOID, except where county geography has since changed:
  * Connecticut (09001-09015 -> planning regions 09110-09190) and Valdez-Cordova AK (02261 ->
    02063/02066): tract internal points from the 2010 Gazetteer tract file, placed with county_of().
  * Pure renames (02270 -> 02158, 46113 -> 46102, 51515 -> 51019): recoded.

Metrics: cat_oz_tracts_n (count), cat_oz_tracts_lic_n (low-income-community tracts), cat_oz_tract_share
(QOZ tracts / all 2010 tracts in the county; numerator and denominator in notes).
"""
from __future__ import annotations

import sys
import zipfile
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, county_of, raw_dir, write_county_metrics, write_source  # noqa: E402

SID = "oz_tracts"
UA = {"User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120 Safari/537.36"}
OZ_URL = "https://www.cdfifund.gov/sites/cdfi/files/documents/designated-qozs.12.14.18.xlsx"
GAZ_URL = "https://www2.census.gov/geo/docs/maps-data/data/gazetteer/Gaz_tracts_national.zip"
RENAME = {"02270": "02158", "46113": "46102", "51515": "51019"}


def get(url: str, p: Path) -> Path:
    if not p.exists():
        r = requests.get(url, headers=UA, timeout=300)
        r.raise_for_status()
        p.write_bytes(r.content)
    return p


def to_county(geoids: pd.Series, gaz: pd.DataFrame) -> pd.Series:
    cty = geoids.str[:5].replace(RENAME)
    need = cty.str.startswith("09") | (cty == "02261")
    pts = gaz.set_index("GEOID").loc[geoids[need]]
    cty.loc[need] = [county_of(a, b) for a, b in zip(pts.INTPTLAT, pts.INTPTLONG)]
    return cty


def main() -> None:
    rd = raw_dir(SID)
    oz = pd.read_excel(get(OZ_URL, rd / "designated-qozs.12.14.18.xlsx"), header=4, dtype=str)
    oz.columns = ["state", "county", "tract", "tract_type", "acs"]
    oz = oz[oz.tract.str.fullmatch(r"\d{11}", na=False)].copy()
    print("designated tracts:", len(oz), oz.tract_type.value_counts().to_dict())
    z = zipfile.ZipFile(get(GAZ_URL, rd / "Gaz_tracts_national_2010.zip"))
    gaz = pd.read_csv(z.open(z.namelist()[0]), sep="\t", dtype={"GEOID": str})
    gaz.columns = [c.strip() for c in gaz.columns]

    cf = counties()
    oz["county_fips"] = to_county(oz.tract, gaz)
    gaz["county_fips"] = to_county(gaz.GEOID, gaz)
    out_scope = ~oz.county_fips.isin(cf.county_fips)
    print("QOZ tracts outside 50 states + DC (territories):", out_scope.sum(),
          oz[out_scope].state.value_counts().to_dict())
    oz = oz[~out_scope]

    n = oz.groupby("county_fips").size()
    lic = oz[oz.tract_type.str.startswith("Low")].groupby("county_fips").size()
    tot = gaz.groupby("county_fips").size()
    d = cf[["county_fips"]].copy()
    d["n"] = d.county_fips.map(n).fillna(0).astype(int)
    d["lic"] = d.county_fips.map(lic).fillna(0).astype(int)
    d["tot"] = d.county_fips.map(tot)
    ct = d.county_fips.str.startswith("09") | d.county_fips.isin(["02063", "02066"])
    rekey = "; 2010 tracts placed in current county by internal point"
    vint = "2018 designations (2010 tracts)"
    rows = [
        d.assign(metric_id="cat_oz_tracts_n", value=d.n, unit="count of QOZ tracts",
                 notes="2018 QOZ designations (in force to 2026-12-31; OBBBA 2025 makes the program permanent "
                       "with new 10-year designations from 2027-01-01)" + ct.map({True: rekey, False: ""})),
        d.assign(metric_id="cat_oz_tracts_lic_n", value=d.lic, unit="count of QOZ tracts",
                 notes="QOZ tracts designated as Low-Income Communities (excludes non-LIC contiguous tracts)"
                       + ct.map({True: rekey, False: ""})),
        d[d.tot.notna()].assign(metric_id="cat_oz_tract_share", value=(d.n / d.tot).round(4), unit="share of 2010 tracts",
                                notes=d.n.astype(str) + " of " + d.tot.astype("Int64").astype(str) + " 2010 tracts"),
    ]
    out = pd.concat(rows)
    out["vintage"], out["tag"] = vint, "P"
    write_county_metrics(SID, out[["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"]])
    print("counties with >=1 QOZ:", (d.n > 0).sum(), "| total in scope:", d.n.sum(),
          "| counties without tract denominator:", d.tot.isna().sum())

    write_source(
        SID, name="Designated Qualified Opportunity Zones (2018)", publisher="US Treasury CDFI Fund",
        url=OZ_URL + " ; tract internal points: " + GAZ_URL, license="US government public domain",
        vintage=vint, tag="P", geography="2010 census tract -> county",
        method=("Designated tract list (Dec 14 2018 update) parsed; county = tract GEOID[:5], with Connecticut "
                "and Valdez-Cordova tracts placed in 2023 counties via 2010 Gazetteer internal points and "
                "county_of(); renamed counties recoded. Share denominator = 2010 tract count per county."),
        limitations=("2018 designations expire 31 Dec 2026. The One Big Beautiful Bill Act (P.L. 119-21, July "
                     "2025) makes the OZ incentive permanent with governors nominating new zones on a rolling "
                     "10-year basis from 1 Jan 2027 under a tighter low-income test; the new map is not yet "
                     "available, so this metric shows the legacy map only. Tract counts do not measure "
                     "OZ capital actually deployed (IRS Form 8996 data are not public at tract level). "
                     "Territories' QOZs (Puerto Rico etc.) excluded."))


if __name__ == "__main__":
    main()
