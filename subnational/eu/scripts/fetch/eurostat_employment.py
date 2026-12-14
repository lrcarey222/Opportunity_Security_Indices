"""Manufacturing employment by NUTS3 (Eurostat nama_10r_3empers) -> data/interim/eurostat_employment__nuts3.csv.

source_id: eurostat_employment   (Phase 1 industrial-opportunity screen; US pilot: BLS QCEW)

Employed persons (national-accounts concept, place of work) in NACE C (manufacturing), B-E (industry
excluding construction) and all activities, for the data year and 2019. The EU-27 manufacturing share
in the same table is the reference for location quotients. Values are thousands in the source and
persons here.
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from eu_common import CONFIG, INTERIM, eurostat, log, nuts3_frame, raw_dir, write_source  # noqa: E402

YEAR = str(CONFIG["data_year"])


def main() -> None:
    d = raw_dir("eurostat")
    common = dict(wstatus="EMP", unit="THS", nace_r2=["TOTAL", "B-E", "C"], time=[YEAR, "2019"])
    df = eurostat("nama_10r_3empers", d / f"nama_10r_3empers_nuts3_{YEAR}.json", geoLevel="nuts3", **common)
    eu = eurostat("nama_10r_3empers", d / f"nama_10r_3empers_eu27_{YEAR}.json", geo="EU27_2020", **common)
    n3 = nuts3_frame()
    df = df[df.geo.isin(n3.nuts3)]
    w = df.pivot_table(index="geo", columns=["nace_r2", "time"], values="value", aggfunc="first") * 1000
    out = pd.DataFrame({
        "nuts3": w.index,
        "emp_total": w[("TOTAL", YEAR)].values, "emp_industry_be": w[("B-E", YEAR)].values,
        "emp_mfg": w[("C", YEAR)].values,
        "emp_total_2019": w[("TOTAL", "2019")].values, "emp_mfg_2019": w[("C", "2019")].values,
    })
    e = eu.pivot_table(index="nace_r2", columns="time", values="value", aggfunc="first")
    eu_share = float(e.loc["C", YEAR] / e.loc["TOTAL", YEAR])
    out["eu27_mfg_share"] = eu_share
    missing = sorted(set(n3.nuts3) - set(out.dropna(subset=["emp_mfg"]).nuts3))
    out.to_csv(INTERIM / "eurostat_employment__nuts3.csv", index=False)
    log(f"employment: {len(out)} NUTS3; manufacturing {out.emp_mfg.sum()/1e6:.2f}M jobs; EU-27 mfg share "
        f"{eu_share:.3f}; regions without manufacturing data: {missing}")
    write_source("eurostat_employment", name="Employment by NUTS 3 region and NACE A*10 (nama_10r_3empers)",
                 publisher="Eurostat", url="https://ec.europa.eu/eurostat/databrowser/view/nama_10r_3empers/",
                 license="Eurostat free re-use with attribution", vintage=f"{YEAR} (and 2019 base)", tag="P",
                 geography="NUTS3", method=__doc__.strip().split("\n\n")[1],
                 limitations="Manufacturing in total only: no subsector detail at NUTS3 (the US pilot uses QCEW "
                             "NAICS 3-4 digit). Recent years are provisional in several countries.")


if __name__ == "__main__":
    main()
