"""EPA Green Book (NAAQS nonattainment / maintenance areas) -> county permitting metrics.

Files (cached in data/raw/epa_greenbook/, from https://www.epa.gov/green-book/green-book-data-download):
  nayro.xls     county x NAAQS rows with the years each county was nonattainment (yr1992..yr2026),
                classification, part/whole county, and the area composite id (composid)
  areadata.xls  area x NAAQS rows with current status (NAA / Maint) and revoked flag

Metrics (one row per county, all 3,144 counties; 0 = not designated):
  permit_nonattainment_current        1 if any part of the county is nonattainment for any in-force NAAQS now
  permit_nonattainment_ozone_severity 0 none, 1 marginal, 2 moderate, 3 serious, 4 severe/extreme (2008/2015 8-hr ozone)
  permit_nonattainment_naaqs_n        number of distinct in-force NAAQS the county is nonattainment for
  permit_maintenance_area             1 if in a maintenance area for an in-force (non-revoked) NAAQS
"""
from __future__ import annotations

import re
import sys
import warnings
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, raw_dir, write_county_metrics, write_source  # noqa: E402

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from build_geography import PEA_LOOKUP_ALIAS  # noqa: E402

SID = "epa_greenbook"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
BASE = "https://www3.epa.gov/airquality/greenbook/downld/"
FILES = ["nayro.xls", "areadata.xls", "phistory.xls", "allpolls_naa.xls"]
RENAMED = {"02261": ["02063", "02066"], "02270": ["02158"], "46113": ["46102"], "51515": ["51019"]}


def sev(cls: str) -> int:
    c = str(cls).lower()
    if "extreme" in c or "severe" in c:
        return 4
    if "serious" in c:
        return 3
    if "moderate" in c:
        return 2
    if "marginal" in c:
        return 1
    return 0


MAJOR_TPY = {0: "", 1: "100", 2: "100", 3: "50", 4: "25 (10 if Extreme)"}


def load() -> tuple[pd.DataFrame, pd.DataFrame]:
    rd = raw_dir(SID)
    for f in FILES:
        p = rd / f
        if not p.exists():
            r = requests.get(BASE + f, headers=UA, timeout=300)
            r.raise_for_status()
            p.write_bytes(r.content)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        n = pd.read_excel(rd / "nayro.xls", dtype=str)
        a = pd.read_excel(rd / "areadata.xls", dtype=str)
    n["fips"] = n.fips_state.str.zfill(2) + n.fips_cnty.str.zfill(3)
    return n, a


def main() -> None:
    n, a = load()
    yrcols = sorted(c for c in n.columns if re.fullmatch(r"yr\d{4}", c))
    cur_col = yrcols[-1]
    cur_year = cur_col[2:]
    export = str(n.exportdt.dropna().iloc[0])[:10]
    print("current year column:", cur_col, "export date:", export)

    n["in_force"] = n.revoked_naaqs.isna()
    cur = n[n[cur_col].notna() & n.in_force].copy()
    cur["sev"] = [sev(c) if "Ozone" in p else 0 for c, p in zip(cur["class"], cur.pollutant)]
    status = a.set_index("composid").status.to_dict()
    n["area_status"] = n.composid.map(status)
    maint = n[(n.area_status == "Maint") & n.in_force & n[cur_col].isna()].copy()

    # county x attribute tables keyed on Green Book FIPS (CT = old counties)
    def desc(df):
        return df.assign(d=df.pollutant + " " + df["class"].fillna("").str.strip() + " ["
                         + df.part.map({"W": "whole", "P": "part"}).fillna("") + "]").groupby("fips").d.apply(
            lambda s: "; ".join(sorted(set(s))))

    g = pd.DataFrame(index=sorted(set(n.fips)))
    g["nonatt"] = g.index.isin(cur.fips).astype(int)
    g["oz_sev"] = cur.groupby("fips").sev.max().reindex(g.index).fillna(0).astype(int)
    g["n_naaqs"] = cur.groupby("fips").pollutant.nunique().reindex(g.index).fillna(0).astype(int)
    g["maint"] = g.index.isin(maint.fips).astype(int)
    g["nonatt_desc"] = desc(cur).reindex(g.index)
    g["maint_desc"] = maint.groupby("fips").pollutant.apply(lambda s: "; ".join(sorted(set(s)))).reindex(g.index)
    g["note_extra"] = ""

    # Re-key old Connecticut counties to planning regions (majority old county) and renamed counties
    rev = {}
    for new, old in PEA_LOOKUP_ALIAS.items():
        if new.startswith("09"):
            rev.setdefault(old, []).append(new)
    for old, news in {**rev, **RENAMED}.items():
        if old in g.index:
            for new in news:
                row = g.loc[old].copy()
                row["note_extra"] = f"values of pre-2022 county {old} assigned (majority-overlap approximation)"
                g.loc[new] = row
            g = g.drop(old)

    cf = counties()
    g = g.reindex(cf.county_fips)
    for c in ["nonatt", "oz_sev", "n_naaqs", "maint"]:
        g[c] = g[c].fillna(0).astype(int)
    g = g.fillna({"nonatt_desc": "", "maint_desc": "", "note_extra": ""})
    vint = f"Green Book export {export} (status as of {cur_year})"

    def note(r, kind):
        bits = []
        if kind in ("nonatt", "n") and r.nonatt_desc:
            bits.append("nonattainment: " + r.nonatt_desc)
        if kind == "oz" and r.oz_sev:
            bits.append(f"major-source VOC/NOx threshold {MAJOR_TPY[r.oz_sev]} tpy; " + "; ".join(
                x for x in r.nonatt_desc.split("; ") if "Ozone" in x))
        if kind == "maint" and r.maint_desc:
            bits.append("maintenance: " + r.maint_desc)
        if r.note_extra:
            bits.append(r.note_extra)
        return " | ".join(bits)

    rows = []
    for fips, r in g.iterrows():
        rows += [
            (fips, "permit_nonattainment_current", r.nonatt, "0/1", note(r, "nonatt")),
            (fips, "permit_nonattainment_ozone_severity", r.oz_sev, "0-4 (0 none,1 marginal,2 moderate,3 serious,4 severe/extreme)", note(r, "oz")),
            (fips, "permit_nonattainment_naaqs_n", r.n_naaqs, "count of in-force NAAQS", note(r, "n")),
            (fips, "permit_maintenance_area", r.maint, "0/1", note(r, "maint")),
        ]
    out = pd.DataFrame(rows, columns=["county_fips", "metric_id", "value", "unit", "notes"])
    out["vintage"], out["tag"] = vint, "P"
    write_county_metrics(SID, out)
    print("counties nonattainment:", g.nonatt.sum(), "| ozone severity dist:", g.oz_sev.value_counts().to_dict(),
          "| maintenance:", g.maint.sum())

    write_source(
        SID, name="EPA Green Book: Nonattainment Areas for Criteria Pollutants",
        publisher="US EPA Office of Air Quality Planning and Standards",
        url="https://www.epa.gov/green-book/green-book-data-download", license="US government public domain",
        vintage=vint, tag="P", geography="county (part or whole)",
        method=("nayro.xls county x NAAQS rows: a county is currently nonattainment when the latest year column "
                f"({cur_col}) is populated for a NAAQS that is not revoked. Ozone severity is the highest "
                "classification across the 2008 and 2015 8-hour ozone NAAQS (Severe-15/17 and Extreme -> 4). "
                "Maintenance = county in an area whose areadata.xls status is 'Maint' for a non-revoked NAAQS "
                "(and not currently nonattainment for that row). Pre-2022 Connecticut counties are re-keyed to "
                "planning regions by assigning each region the values of the old county holding most of it "
                "(build_geography.PEA_LOOKUP_ALIAS reversed); CT is ozone nonattainment statewide so the flag "
                "itself is unaffected, but classification can differ at the NY-NJ-CT / Greater CT boundary."),
        limitations=("Partial-county designations are flagged as whole-county 1s (the notes say [part]); a "
                     "candidate site may lie outside the nonattainment portion. Designations for revoked "
                     "standards (1-hr ozone, 1997 ozone) are excluded although anti-backsliding obligations can "
                     "still apply. Nonattainment raises Nonattainment New Source Review requirements (offsets, "
                     "LAER) for major sources; it does not capture PSD increment consumption, Class I area "
                     "proximity, or state air permit processing times. Monitored design values near the standard "
                     "(future designation risk, e.g. the 2024 PM2.5 NAAQS) are not captured."))


if __name__ == "__main__":
    main()
