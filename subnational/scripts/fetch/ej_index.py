"""Environmental justice / community burden: CEQ CEJST v2.0 (archived, via the Public Environmental
Data Partners mirror) and CDC/ATSDR Environmental Justice Index 2024 (archived on Zenodo).

County metrics (tag P):
  people_disadvantaged_pop_share  share of county population living in CEJST v2.0 disadvantaged tracts
  people_disadvantaged_pop        numerator (persons)            people_cejst_tract_pop  denominator
  people_disadvantaged_tracts_n   number of CEJST disadvantaged tracts
  people_eji_high_burden_pop_share share of population in tracts with EJI 2024 overall rank >= 0.75
  people_eji_high_burden_pop / people_eji_tract_pop  numerator / denominator
  people_eji_rank_popwt           population-weighted mean EJI percentile rank (0-1)
Run: python scripts/fetch/ej_index.py
"""
from __future__ import annotations

import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import raw_dir, write_county_metrics, write_source  # noqa: E402
from _partner_helpers import counties, download, long_metrics, rekey_rate  # noqa: E402

SID = "ej_index"
CEJST_URL = "https://dblew8dgr6ajz.cloudfront.net/data-versions/2.0/data/score/downloadable/2.0-communities.csv"
EJI_URL = "https://zenodo.org/api/records/14675861/files/EJI_2024_United_States.csv/content"
EJI_DICT_URL = "https://zenodo.org/api/records/14675861/files/EJI_DATADICTIONARY_2024.csv/content"


def cejst(frame: pd.DataFrame) -> pd.DataFrame:
    p = download(CEJST_URL, raw_dir(SID) / "cejst_2.0-communities.csv")
    c = pd.read_csv(p, usecols=["Census tract 2010 ID", "Identified as disadvantaged", "Total population"],
                    dtype={"Census tract 2010 ID": str})
    c["tract"] = c["Census tract 2010 ID"].str.zfill(11)
    c["fips"] = c.tract.str[:5]
    c = c[c.fips.str[:2].isin(set(frame.county_fips.str[:2]))]
    c["pop"] = c["Total population"].fillna(0)
    c["dac"] = c["Identified as disadvantaged"].astype(str).str.lower().eq("true")
    c["dac_pop"] = np.where(c.dac, c["pop"], 0)
    g = c.groupby("fips", as_index=False).agg(dac_pop=("dac_pop", "sum"), pop=("pop", "sum"),
                                              dac_n=("dac", "sum"), n=("dac", "size"))
    # CEJST carries no population for tracts of renamed counties (46113 Shannon, 02270 Wade Hampton):
    # use the share of tracts and the county's 2023 population instead.
    popmap = frame.set_index("county_fips").population
    for i, r in g[g["pop"] == 0].iterrows():
        news = {"46113": "46102", "02270": "02158"}.get(r.fips, r.fips)
        p = float(popmap.get(news, 0))
        g.loc[i, "pop"] = p
        g.loc[i, "dac_pop"] = p * r.dac_n / r.n
    dac_n = g.set_index("fips").dac_n.rename(index={"46113": "46102", "02270": "02158", "51515": "51019"})
    dac_n = dac_n.groupby(level=0).sum()
    g = rekey_rate(g.rename(columns={"fips": "county_fips"}), "county_fips", "dac_pop", "pop")
    g["dac_n"] = g.county_fips.map(dac_n)  # NaN for split counties (count not divisible)
    g["share"] = g.dac_pop / g["pop"].replace(0, np.nan)
    return g


def eji(frame: pd.DataFrame) -> pd.DataFrame:
    download(EJI_DICT_URL, raw_dir(SID) / "EJI_DATADICTIONARY_2024.csv")
    p = download(EJI_URL, raw_dir(SID) / "EJI_2024_United_States.csv")
    e = pd.read_csv(p, usecols=["GEOID", "E_TOTPOP", "RPL_EJI"], dtype={"GEOID": str})
    e["GEOID"] = e.GEOID.str.zfill(11)
    e["fips"] = e.GEOID.str[:5]
    e = e[e.fips.str[:2].isin(set(frame.county_fips.str[:2]))]
    e["pop"] = pd.to_numeric(e.E_TOTPOP, errors="coerce").clip(lower=0).fillna(0)
    e["rpl"] = pd.to_numeric(e.RPL_EJI, errors="coerce").where(lambda s: s >= 0)
    e = e[e.rpl.notna()]
    e["hb_pop"] = np.where(e.rpl >= 0.75, e["pop"], 0)
    e["rpl_x_pop"] = e.rpl * e["pop"]
    g = e.groupby("fips", as_index=False).agg(hb_pop=("hb_pop", "sum"), pop=("pop", "sum"),
                                              rpl_x_pop=("rpl_x_pop", "sum"))
    w = rekey_rate(g.rename(columns={"fips": "county_fips"}), "county_fips", "rpl_x_pop", "pop")
    g = rekey_rate(g.rename(columns={"fips": "county_fips"}), "county_fips", "hb_pop", "pop")
    g = g.merge(w[["county_fips", "rpl_x_pop"]], on="county_fips")
    g["share"] = g.hb_pop / g["pop"].replace(0, np.nan)
    g["rank"] = g.rpl_x_pop / g["pop"].replace(0, np.nan)
    return g


def main() -> None:
    frame = counties()
    valid = set(frame.county_fips)
    c = cejst(frame)
    c = c[c.county_fips.isin(valid)]
    e = eji(frame)
    e = e[e.county_fips.isin(valid)]
    note_c = "CEJST v2.0 (2010 tracts, ACS 2015-2019); Connecticut planning regions and 02063/02066 inherit their dominant old county's share (numerator rescaled to 2023 population)"
    note_e = "EJI 2024 (2020 tracts, ACS 2018-2022); high burden = overall RPL_EJI >= 0.75 (national tract percentile)"
    m1 = long_metrics(c.rename(columns={"share": "s"}), {
        "s": ("people_disadvantaged_pop_share", "share"),
        "dac_pop": ("people_disadvantaged_pop", "persons"),
        "pop": ("people_cejst_tract_pop", "persons"),
        "dac_n": ("people_disadvantaged_tracts_n", "tracts"),
    }, vintage="CEJST v2.0 (Dec 2024)", tag="P",
        notes={k: note_c for k in ["people_disadvantaged_pop_share", "people_disadvantaged_pop",
                                   "people_cejst_tract_pop", "people_disadvantaged_tracts_n"]})
    m2 = long_metrics(e, {
        "share": ("people_eji_high_burden_pop_share", "share"),
        "hb_pop": ("people_eji_high_burden_pop", "persons"),
        "pop": ("people_eji_tract_pop", "persons"),
        "rank": ("people_eji_rank_popwt", "percentile (0-1)"),
    }, vintage="EJI 2024", tag="P",
        notes={k: note_e for k in ["people_eji_high_burden_pop_share", "people_eji_high_burden_pop",
                                   "people_eji_tract_pop", "people_eji_rank_popwt"]})
    m = pd.concat([m1, m2], ignore_index=True)
    p = write_county_metrics(SID, m)
    print(p, len(m), m.groupby("metric_id").county_fips.nunique().to_dict())
    write_source(
        SID,
        name="Climate and Economic Justice Screening Tool v2.0 (archived) and CDC/ATSDR Environmental Justice Index 2024",
        publisher="White House CEQ (CEJST; withdrawn Jan 2025, mirrored by Public Environmental Data Partners); CDC/ATSDR (EJI; archived copy on Zenodo record 14675861)",
        url=f"{CEJST_URL} ; {EJI_URL}",
        license="US federal government works (public domain); mirrors are unofficial copies",
        vintage="CEJST v2.0 (Dec 2024; ACS 2015-2019, 2010 tracts); EJI 2024 (ACS 2018-2022, 2020 tracts)",
        tag="P",
        geography="census tract -> county (population-weighted)",
        method=("people_disadvantaged_pop_share = population in CEJST 'Identified as disadvantaged' tracts / county "
                "tract population. EJI: share of population in tracts with overall EJI percentile rank >= 0.75 and "
                "population-weighted mean rank. Publish numerators/denominators so candidates aggregate by sum."),
        limitations=("CEJST was taken offline by CEQ in Jan 2025 and is no longer an official federal designation "
                     "(Justice40 rescinded); it is used here as a consistent national measure of cumulative burden + "
                     "low income, from an unofficial mirror. CEJST uses 2010 tracts and ACS 2015-2019 populations; "
                     "Connecticut planning regions, Chugach/Copper River (02063/02066) inherit the dominant old county's "
                     "share (Tolland tracts dropped); tract counts are left blank for split counties. EJI 2024 was "
                     "removed from CDC sites in early 2025 and later restored; the Zenodo archive copy is used. EJI "
                     "ranks are national percentiles; the 0.75 threshold is a convention, not an official designation. "
                     "Neither index captures community priorities, benefit practices or local acceptance (needs "
                     "stakeholder engagement, tag S)."),
    )


if __name__ == "__main__":
    main()
