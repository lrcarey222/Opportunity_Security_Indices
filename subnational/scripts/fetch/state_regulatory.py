"""State regulatory context from the Electro-Industrial readiness system (read in place) + county solar
ordinance flags.

Inputs (../Electro-Industrial-Geos, read-only):
  data/raw/state_sepa.csv                                    state environmental policy act (SEPA / "little NEPA")
  data/raw/CPCN_Requirements_and_Enactment_Years_by_State_GPT.csv  CPCN required for utility-scale generation
  data/raw/Regdata_subnational.csv                           QuantGov State RegData restriction counts
  data/raw/Solar Ordinances.csv                              local utility-scale solar siting ordinances
  outputs/reg_friction.csv                                   v1 regulatory-ease components (ease-oriented 0-1)
  outputs/current/execution_current.csv                      v2 execution pillar + subpillar scores (state rows)

Outputs:
  data/interim/state_regulatory__state.csv
  data/interim/state_regulatory__county_metrics.csv  permit_solar_ordinance_present, permit_solar_ordinance_restrictive,
                                                     permit_solar_structure_setback_m, permit_state_sepa,
                                                     permit_state_cpcn_required
  data/interim/state_regulatory__source.json
"""
from __future__ import annotations

import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, INTERIM, counties, write_county_metrics, write_source  # noqa: E402

SID = "state_regulatory"
RAW = EIG / "data" / "raw"
STRUCT_M = 152.4   # 500 ft from residences / structures
PROPLINE_M = 60.96  # 200 ft from property lines
STATE_TYPOS = {"Forida": "Florida"}
COUNTY_TYPOS = {"Gadsen": "Gadsden", "Dearborne": "Dearborn", "Koscuisko": "Kosciusko", "Fredrick": "Frederick",
                "Gladwind": "Gladwin", "Dinwiddle": "Dinwiddie", "King Williams": "King William"}


def norm(s: str) -> str:
    s = str(s).lower().replace("saint ", "st ").replace("st. ", "st ").replace("&", "and")
    s = re.sub(r"\b(county|parish|borough|census area|city and borough|municipality)\b", "", s)
    return re.sub(r"[^a-z]", "", s)


def main() -> None:
    cf = counties()
    stpop = cf.groupby("state").population.sum()
    st_names = (pd.read_csv(RAW / "state_sepa.csv").state.tolist())
    # state name <-> code from the county frame's state column and EIG reg_friction (has both)
    rf = pd.read_csv(EIG / "outputs" / "reg_friction.csv")
    name2ab = dict(zip(rf.state, rf.abbr))
    name2ab["District of Columbia"] = "DC"

    sepa = pd.read_csv(RAW / "state_sepa.csv").rename(columns={"has_sepa": "has_state_nepa"})
    cp = pd.read_csv(RAW / "CPCN_Requirements_and_Enactment_Years_by_State_GPT.csv")
    cp.columns = ["state", "cpcn_required", "cpcn_year"]
    cp["cpcn_required"] = (cp.cpcn_required.str.strip() == "Yes").astype(int)
    rg = pd.read_csv(RAW / "Regdata_subnational.csv")
    rg = rg[rg.Country == "United States"].rename(columns={"Jurisdiction": "state", "Year of Period Code": "regdata_year"})
    rg["regdata_restrictions"] = rg.Restrictions.str.replace(",", "").astype(float)
    rg["regdata_words"] = rg.Words.str.replace(",", "").astype(float)

    st = pd.DataFrame({"state_name": sorted(set(st_names) | {"District of Columbia"})})
    st["state"] = st.state_name.map(name2ab)
    st = st.merge(sepa.rename(columns={"state": "state_name"}), on="state_name", how="left")
    st = st.merge(cp.rename(columns={"state": "state_name"}), on="state_name", how="left")
    st = st.merge(rg[["state", "regdata_year", "regdata_restrictions", "regdata_words"]].rename(columns={"state": "state_name"}),
                  on="state_name", how="left")
    st["population"] = st.state.map(stpop)
    st["regdata_restrictions_per_1000_pop"] = (st.regdata_restrictions / st.population * 1000).round(3)
    st["regdata_restrictions_pctile"] = st.regdata_restrictions.rank(pct=True).round(3)
    st = st.merge(rf[["abbr", "regdata_index", "ease_index"]].rename(
        columns={"abbr": "state", "regdata_index": "eig_regdata_index", "ease_index": "eig_reg_ease_index_v1"}),
        on="state", how="left")

    ex = pd.read_csv(EIG / "outputs" / "current" / "execution_current.csv")
    ex = ex[ex.geo_level == "state"].copy()
    ex["state_fips"] = ex.geo_id.str.split(":").str[1].str.zfill(2)
    fips2ab = cf.drop_duplicates("state").set_index(cf.drop_duplicates("state").county_fips.str[:2]).state
    ex["state"] = ex.state_fips.map(fips2ab)
    keep = {"execution_score": "eig_execution_score", "execution_rank": "eig_execution_rank",
            "subpillar_permitting_rules": "eig_subpillar_permitting_rules",
            "subpillar_policy_quality": "eig_subpillar_policy_quality",
            "subpillar_policy_activity": "eig_subpillar_policy_activity",
            "subpillar_construction_workforce": "eig_subpillar_construction_workforce",
            "evidence_status": "eig_execution_evidence_status", "data_vintage": "eig_execution_vintage"}
    st = st.merge(ex[["state", *keep]].rename(columns=keep), on="state", how="left")

    # ---- solar ordinances -> counties
    so = pd.read_csv(RAW / "Solar Ordinances.csv", encoding="latin1")
    so = so.dropna(how="all").rename(columns={"City/Town": "city", "Feature Type": "feature", "Value Type": "vtype"})
    so["State"] = so.State.str.strip().replace(STATE_TYPOS).ffill()  # one row has a blank state inside a block
    so["County"] = so.County.str.strip().replace(COUNTY_TYPOS)
    so["st"] = so.State.map(name2ab)
    so["feature"] = so.feature.str.strip().str.lower()
    so["v"] = pd.to_numeric(so.Value, errors="coerce")
    so["is_m"] = so.vtype.astype(str).str.strip().str.lower().str.startswith("meter")
    so["key"] = so.st + "|" + so.County.map(lambda x: norm(x) if pd.notna(x) else "")
    lut = dict(zip(cf.state + "|" + cf.county_name.map(norm), cf.county_fips))
    # Virginia independent cities share names with counties; ordinance rows name counties, so the county wins
    so["county_fips"] = so.key.map(lut)
    unmatched = so[so.County.notna() & so.county_fips.isna()][["State", "County"]].drop_duplicates()
    muni_only = so[so.County.isna()]
    print("ordinance rows:", len(so), "| matched to county:", so.county_fips.notna().sum(),
          "| municipal-only rows (not placed):", len(muni_only), muni_only.city.unique().tolist(), "| unmatched county names:", len(unmatched))
    if len(unmatched):
        print(unmatched.head(20).to_string())
    m = so[so.county_fips.notna()].copy()
    ban = m.feature.isin(["banned", "moratorium"])
    strict = ban | (m.is_m & (m.feature == "structures") & (m.v >= STRUCT_M)) | \
        (m.is_m & m.feature.str.startswith("property line") & (m.v >= PROPLINE_M))
    m["strict"] = strict
    g = m.groupby("county_fips").agg(n=("feature", "size"), strict=("strict", "max"),
                                     ban=("feature", lambda s: s.isin(["banned", "moratorium"]).any()),
                                     yr=("Ordinance Year", "max"))
    sb = m[m.is_m & (m.feature == "structures")].groupby("county_fips").v.max().dropna()  # all-NaN groups -> unknown, omit

    d = cf[["county_fips", "state"]].copy()
    d["present"] = d.county_fips.isin(g.index).astype(int)
    d["strict"] = d.county_fips.map(g.strict).fillna(False).astype(int)
    vint_so = "ordinances captured 2009-2021 (database ~2022)"
    caveat = "0 = no ordinance captured in the database (not confirmed absence)"
    rows = [
        d.assign(metric_id="permit_solar_ordinance_present", value=d.present, unit="0/1",
                 notes=np.where(d.present == 1, d.county_fips.map(g.n).astype("Int64").astype(str) + " coded provisions",
                                caveat)),
        d.assign(metric_id="permit_solar_ordinance_restrictive", value=d.strict, unit="0/1",
                 notes=np.where(d.county_fips.map(g.ban).fillna(False), "ban or moratorium recorded",
                                np.where(d.strict == 1, "setback >=500 ft from structures or >=200 ft from property lines",
                                         np.where(d.present == 1, "", caveat)))),
    ]
    sbd = d[d.county_fips.isin(sb.index)]
    rows.append(sbd.assign(metric_id="permit_solar_structure_setback_m", value=sbd.county_fips.map(sb).round(1),
                           unit="metres", notes="max utility-scale solar setback from structures/residences"))
    cm = pd.concat(rows)
    cm["vintage"], cm["tag"] = vint_so, "P"
    # broadcast statewide rules to counties so they aggregate with the other permitting metrics
    stx = st.set_index("state")
    bc = []
    for mid, col, unit, note in [("permit_state_sepa", "has_state_nepa", "0/1",
                                  "state environmental policy act (state-level environmental review of state actions/permits); statewide value"),
                                 ("permit_state_cpcn_required", "cpcn_required", "0/1",
                                  "state CPCN required for utility-scale generation; statewide value")]:
        v = d.state.map(stx[col])
        dd = d[v.notna()].assign(metric_id=mid, value=v[v.notna()].astype(int), unit=unit, notes=note,
                                 vintage="EIG readiness system raw table (2025)", tag="R")
        bc.append(dd)
    cm = pd.concat([cm, *bc])
    write_county_metrics(SID, cm[["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"]])

    so_state = m.groupby("st").agg(solar_ord_counties_n=("county_fips", "nunique"))
    so_state["solar_ord_restrictive_counties_n"] = m[m.strict].groupby("st").county_fips.nunique()
    st = st.merge(so_state.reset_index().rename(columns={"st": "state"}), on="state", how="left")
    st[["solar_ord_counties_n", "solar_ord_restrictive_counties_n"]] = st[
        ["solar_ord_counties_n", "solar_ord_restrictive_counties_n"]].fillna(0).astype(int)
    st["notes"] = np.where(st.state == "DC", "DC not covered by the readiness-system SEPA/CPCN/execution tables", "")
    st = st.drop(columns=["population"])
    st.to_csv(INTERIM / f"{SID}__state.csv", index=False)
    print(st.head(3).T.to_string())
    print("states:", len(st), "| SEPA states:", int(st.has_state_nepa.sum()), "| CPCN states:", int(st.cpcn_required.sum()),
          "| counties with solar ordinance:", d.present.sum(), "| restrictive:", d.strict.sum())

    write_source(
        SID, name="State regulatory context (Electro-Industrial readiness system tables) + local solar ordinances",
        publisher="RMI Electro-Industrial readiness system; QuantGov (RegData); local ordinance database (OpenEI/NREL)",
        url=str(EIG / "data" / "raw") + " ; " + str(EIG / "outputs"),
        license="Internal derived tables; RegData CC BY 4.0; ordinance database public", vintage=
        "SEPA/CPCN tables 2025; RegData 2021-22; execution_current data_vintage " + str(ex.data_vintage.iloc[0]),
        tag="R", geography="state (broadcast to counties for SEPA/CPCN); county (solar ordinances)",
        method=("State table joins SEPA flag, CPCN requirement/year, RegData restriction and word counts "
                "(per 1,000 residents using 2023 county population sums), the v1 regulatory-ease components "
                "(reg_friction.csv: ease-oriented, 1 = least friction) and v2 execution scores/subpillars "
                "(execution_current.csv, 0-100, higher = more execution-ready). Solar ordinance rows are matched "
                "to counties by state + normalised county name; restrictive = ban/moratorium, or a setback "
                f">= {STRUCT_M} m (500 ft) from structures, or >= {PROPLINE_M} m (200 ft) from property lines."),
        limitations=("SEPA and CPCN flags are binary, maintained by the readiness system (CPCN table was "
                     "compiled with an LLM and only partly verified) and say nothing about review duration. "
                     "CPCN applies to generation/transmission, not manufacturing plants. RegData counts "
                     "restrictive words across all state code, not industrial permitting specifically. The "
                     "execution subpillars are composite indices of the readiness system (state-level, no DC). "
                     "Solar ordinance database covers ordinances found up to ~2021 in 34 states; absence of a "
                     "record is not evidence of no ordinance, municipal-only records are not placed, and many "
                     "counties have adopted or tightened ordinances since 2022 (e.g. Ohio SB 52 township/county "
                     "vetoes). Thresholds for 'restrictive' are analyst choices."))


if __name__ == "__main__":
    main()
