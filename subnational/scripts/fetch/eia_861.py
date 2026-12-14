"""EIA-861 (2024) annual electric power industry report -> utility x county table + county power-price metrics.

Files (cached in data/raw/eia_861/, downloaded from EIA's f8612024.zip if missing):
  Sales_Ult_Cust_2024.xlsx   sales to ultimate customers by utility x state x part (A bundled, B energy-only,
                             C delivery-only, D bundled by retail marketers); revenue in thousand $, sales in MWh
  Service_Territory_2024.xlsx utility x state x county name (distribution service territory)
  Utility_Data_2024.xlsx     ownership type for long-form respondents
  Short_Form_2024.xlsx       EIA-861S small utilities (ownership + total sales only; no sector split)

Industrial price per utility-state (cents/kWh):
  (rev_A + rev_C + mwh_C x state energy-only price[Part B]) / (mwh_A + mwh_C)
i.e. bundled customers at their bundled price and delivery-only customers at their delivery charge
plus the state's average competitive energy price. Texas wires-only utilities in the ERCOT
competitive area (Oncor, CenterPoint, AEP Texas, TNMP) file no sales; their customers are
assigned the state average Part D (retail-provider bundled) industrial price.

Outputs: eia_861__utility_county.csv, eia_861__county_metrics.csv, eia_861__source.json
"""
from __future__ import annotations

import io
import sys
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import INTERIM, counties, raw_dir, write_county_metrics, write_source  # noqa: E402
from _power_geo import resolve_name  # noqa: E402

SOURCE_ID = "eia_861"
YEAR = 2024
URL = f"https://www.eia.gov/electricity/data/eia861/zip/f861{YEAR}.zip"
FILES = [f"Sales_Ult_Cust_{YEAR}.xlsx", f"Service_Territory_{YEAR}.xlsx", f"Utility_Data_{YEAR}.xlsx",
         f"Short_Form_{YEAR}.xlsx"]
PUBLIC = {"Municipal", "Cooperative", "Political Subdivision", "State", "Federal", "Municipal Mktg Authority"}
TX_WIRES = {44372, 8901, 3278, 20404, 40051}   # Oncor, CenterPoint, AEP Texas Central/North, TNMP
MIN_MWH = 5000.0                               # utilities below this industrial volume are not used for county prices
# Federal power marketing administrations and OVEC sell to a few federal/DOE or direct-service customers at
# wholesale-like prices; they are not retail suppliers a new plant could normally take service from.
NOT_RETAIL = {27000, 1738, 14015}               # WAPA, BPA, Ohio Valley Electric Corp
PRICE_OK = (2.0, 60.0)                         # plausible industrial price window, cents/kWh


def ensure_files() -> Path:
    d = raw_dir(SOURCE_ID)
    if all((d / f).exists() for f in FILES):
        return d
    zp = d / f"f861{YEAR}.zip"
    if not zp.exists():
        r = requests.get(URL, headers={"User-Agent": "aiz-landscape-pilot/0.1 (research)"}, timeout=300)
        r.raise_for_status()
        zp.write_bytes(r.content)
    with zipfile.ZipFile(zp) as z:
        for f in FILES:
            if not (d / f).exists():
                (d / f).write_bytes(z.read(f))
    return d


def main() -> None:
    d = ensure_files()
    s = pd.read_excel(d / FILES[0], sheet_name="States", header=2)
    s.columns = ["year", "uid", "uname", "part", "svc", "dtype", "state", "own", "ba",
                 "res_rev", "res_mwh", "res_n", "com_rev", "com_mwh", "com_n", "ind_rev", "ind_mwh", "ind_n",
                 "tr_rev", "tr_mwh", "tr_n", "tot_rev", "tot_mwh", "tot_n"]
    s = s[pd.to_numeric(s.year, errors="coerce") == YEAR].copy()
    for c in ["uid", "ind_rev", "ind_mwh", "ind_n"]:
        s[c] = pd.to_numeric(s[c], errors="coerce").fillna(0.0)
    s["uid"] = s.uid.astype(int)

    # state competitive-retail prices (thousand $ per MWh), incl. adjustment/withheld rows
    st = s.groupby(["state", "part"])[["ind_rev", "ind_mwh"]].sum().unstack("part").fillna(0.0)
    r_B = (st[("ind_rev", "B")] / st[("ind_mwh", "B")]).replace([np.inf], np.nan)
    r_D = (st[("ind_rev", "D")] / st[("ind_mwh", "D")]).replace([np.inf], np.nan)
    tot_ind = st["ind_mwh"][["A", "B", "D"]].sum(axis=1)
    choice_share = (st["ind_mwh"][["B", "D"]].sum(axis=1) / tot_ind).fillna(0.0)
    print("state energy-only industrial price (c/kWh), choice states:",
          (r_B.dropna() * 100).round(2).to_dict())
    print("TX retail-provider bundled price (c/kWh):", round(r_D.get("TX", np.nan) * 100, 2))

    # utility-state industrial price
    u = s[(s.uid < 88888) & s.part.isin(["A", "C"])]
    p = u.pivot_table(index=["uid", "state"], columns="part", values=["ind_rev", "ind_mwh"], aggfunc="sum").fillna(0.0)
    p.columns = [f"{a}_{b}" for a, b in p.columns]
    for c in ["ind_rev_A", "ind_mwh_A", "ind_rev_C", "ind_mwh_C"]:
        if c not in p:
            p[c] = 0.0
    p = p.reset_index()
    p["rB"] = p.state.map(r_B)
    energy = np.where(p.ind_mwh_C > 0, p.ind_mwh_C * p.rB.fillna(0.0), 0.0)
    p["ind_sales_mwh"] = p.ind_mwh_A + p.ind_mwh_C
    p["ind_price_cents_kwh"] = np.where(p.ind_sales_mwh > 0,
                                        (p.ind_rev_A + p.ind_rev_C + energy) / p.ind_sales_mwh * 100, np.nan)
    p["price_basis"] = np.select(
        [(p.ind_mwh_A > 0) & (p.ind_mwh_C > 0), p.ind_mwh_A > 0, p.ind_mwh_C > 0],
        ["bundled + delivery-only (state energy price added)", "bundled", "delivery-only + state energy price"],
        default="no industrial sales")
    p.loc[(p.ind_mwh_C > 0) & p.rB.isna(), "price_basis"] += " [no state energy price: delivery charge only]"

    # ownership and names
    ud = pd.read_excel(d / FILES[2], sheet_name="States", header=1)
    ud = ud.rename(columns={"Utility Number": "uid", "State": "state", "Ownership Type": "ownership",
                            "Utility Name": "utility_name"})[["uid", "state", "ownership", "utility_name"]]
    sf = pd.read_excel(d / FILES[3], sheet_name=0)
    sf = sf.rename(columns={"Utility Number": "uid", "State": "state", "Ownership": "ownership",
                            "Utility Name": "utility_name"})[["uid", "state", "ownership", "utility_name"]]
    sown = s.rename(columns={"own": "ownership", "uname": "utility_name"})[["uid", "state", "ownership", "utility_name"]]
    owners = pd.concat([ud, sf, sown]).dropna(subset=["uid"])
    owners["uid"] = pd.to_numeric(owners.uid, errors="coerce")
    owners = owners.dropna(subset=["uid"]).astype({"uid": int})
    owners = owners[owners.ownership.notna() & (owners.ownership.astype(str).str.strip() != "")]
    own_any = owners.drop_duplicates("uid").set_index("uid").ownership   # fallback: ownership reported in another state
    owners = owners.drop_duplicates(["uid", "state"])
    short_form = set(zip(pd.to_numeric(sf.uid, errors="coerce"), sf.state))

    # service territory -> FIPS
    t = pd.read_excel(d / FILES[1], sheet_name="Counties_States")
    t = t.rename(columns={"Utility Number": "uid", "Utility Name": "tname", "State": "state", "County": "county"})
    t = t[t.state.isin(set(counties().state))]
    t["fips"] = [resolve_name(a, b) for a, b in zip(t.state, t.county)]
    bad = t[(t.fips.str.len() == 0) & (t.county != "Not Applicable")]
    print(f"territory rows {len(t):,}; unmatched county names: {len(bad)}",
          bad[["state", "county"]].drop_duplicates().values.tolist()[:30])
    t = t.explode("fips").dropna(subset=["fips"]).rename(columns={"fips": "county_fips"})
    t = t.drop_duplicates(["uid", "state", "county_fips"])

    uc = t.merge(owners, on=["uid", "state"], how="left").merge(
        p[["uid", "state", "ind_price_cents_kwh", "ind_sales_mwh", "price_basis"]], on=["uid", "state"], how="left")
    uc["utility_name"] = uc.utility_name.fillna(uc.tname)
    uc["ownership"] = uc.ownership.fillna(uc.uid.map(own_any))
    uc["short_form"] = [(a, b) in short_form for a, b in zip(uc.uid, uc.state)]
    no_sales = uc.price_basis.isna()
    uc.loc[no_sales, "price_basis"] = np.where(uc.loc[no_sales, "short_form"],
                                               "short-form (EIA-861S) utility: no sector detail",
                                               "no sales record")
    tx = uc.uid.isin(TX_WIRES) & (uc.state == "TX") & no_sales
    uc.loc[tx, "ind_price_cents_kwh"] = r_D["TX"] * 100
    uc.loc[tx, "price_basis"] = "TX competitive area: state avg retail-provider (Part D) industrial price"
    uc["weight_mwh"] = uc.ind_sales_mwh
    uc.loc[tx, "weight_mwh"] = st.loc["TX", ("ind_mwh", "D")]
    uc["public_power"] = uc.ownership.isin(PUBLIC).astype(int)
    uc["price_used"] = (uc.ind_price_cents_kwh.between(*PRICE_OK) & (uc.weight_mwh >= MIN_MWH)
                        & ~uc.uid.isin(NOT_RETAIL)).astype(int)
    print("ownership missing for", int(uc.ownership.isna().sum()), "utility-county rows")

    outcols = ["uid", "utility_name", "ownership", "state", "county_fips", "ind_price_cents_kwh", "ind_sales_mwh",
               "price_basis", "price_used", "public_power"]
    ut = uc[outcols].rename(columns={"uid": "utility_id"}).copy()
    ut["ind_price_cents_kwh"] = ut.ind_price_cents_kwh.round(3)
    ut.insert(0, "source_id", SOURCE_ID)
    ut["vintage"] = f"EIA-861 {YEAR}"
    ut.sort_values(["county_fips", "utility_id"]).to_csv(INTERIM / f"{SOURCE_ID}__utility_county.csv", index=False)
    print(f"utility_county rows: {len(ut):,}; utilities: {ut.utility_id.nunique():,}")

    # county metrics
    allc = counties()[["county_fips", "state"]]
    used = uc[uc.price_used == 1]
    wmean = used.groupby("county_fips").apply(
        lambda g: np.average(g.ind_price_cents_kwh, weights=g.weight_mwh), include_groups=False)
    agg = pd.DataFrame({
        "power_n_utilities": uc.groupby("county_fips").uid.nunique(),
        "power_ind_price_min_cents_kwh": used.groupby("county_fips").ind_price_cents_kwh.min(),
        "power_ind_price_mean_cents_kwh": wmean,
        "power_public_power_present": uc.groupby("county_fips").public_power.max(),
    })
    agg = allc.set_index("county_fips").join(agg)
    agg["power_ind_retail_choice_share"] = agg.state.map(choice_share).fillna(0.0)
    agg = agg.drop(columns="state")
    meta = {
        "power_n_utilities": ("utilities", "Distinct distribution utilities whose EIA-861 service territory includes the county (incl. short-form)"),
        "power_ind_price_min_cents_kwh": ("cents/kWh", f"Lowest industrial average price among utilities serving the county (utility-state average; >= {MIN_MWH:,.0f} MWh industrial sales)"),
        "power_ind_price_mean_cents_kwh": ("cents/kWh", "Industrial-sales-weighted mean of utility-state industrial average prices across utilities serving the county (weights are statewide utility sales, not county sales)"),
        "power_public_power_present": ("0/1", "1 if a municipal, cooperative, PUD/political subdivision, state or federal utility serves the county"),
        "power_ind_retail_choice_share": ("share (0-1)", "STATE-level share of industrial MWh bought from competitive retail suppliers (EIA-861 Parts B+D); repeated for each county"),
    }
    rows = []
    for mid, (unit, note) in meta.items():
        dd = agg[[mid]].reset_index().rename(columns={mid: "value"}).dropna(subset=["value"])
        dd["metric_id"], dd["unit"], dd["notes"] = mid, unit, note
        dd["value"] = dd["value"].round(3)
        rows.append(dd)
    out = pd.concat(rows)
    out["vintage"], out["tag"] = f"EIA-861 {YEAR}", "P"
    write_county_metrics(SOURCE_ID, out)
    print(out.groupby("metric_id").value.describe().round(2).to_string())

    # sanity: regional reference counties
    g = counties().set_index("county_fips")
    chk = {"53077": "Yakima WA", "53025": "Grant WA (PUD)", "47065": "Hamilton TN (TVA)", "47157": "Shelby TN",
           "06037": "Los Angeles CA", "06001": "Alameda CA", "25017": "Middlesex MA", "09110": "Capitol CT",
           "48201": "Harris TX", "39035": "Cuyahoga OH", "21227": "Warren KY", "22019": "Calcasieu LA",
           "36029": "Erie NY", "41051": "Multnomah OR"}
    print(agg.loc[list(chk)].assign(name=list(chk.values())).round(2).to_string())

    write_source(
        SOURCE_ID,
        name="EIA-861 Annual Electric Power Industry Report (sales to ultimate customers, service territory)",
        publisher="U.S. Energy Information Administration",
        url="https://www.eia.gov/electricity/data/eia861/",
        license="Public domain (U.S. government work)",
        vintage=f"EIA-861 {YEAR} (final, released 2025-10)",
        tag="P",
        geography="Utility x state prices joined to counties through the utility service-territory list",
        method=("Industrial average price = revenue / sales from Sales_Ult_Cust (revenue thousand $, sales MWh; "
                "c/kWh = 100 x rev / MWh). Utility-state price = (rev_A + rev_C + MWh_C x state Part-B energy-only "
                "price) / (MWh_A + MWh_C). TX wires-only utilities (Oncor, CenterPoint, AEP Texas Central/North, TNMP) "
                "take the TX Part-D (retail-provider bundled) industrial average. Territories (utility x state x county "
                "name) matched to FIPS by normalised name; Connecticut's old counties assigned to planning regions by "
                "reverse PEA_LOOKUP_ALIAS (+ Tolland -> Capitol); Valdez-Cordova etc. split to successor areas. "
                f"County min / sales-weighted mean use utilities with >= {MIN_MWH:,.0f} MWh industrial sales and a "
                f"price within {PRICE_OK[0]}-{PRICE_OK[1]} c/kWh, excluding WAPA, BPA and OVEC (federal/DOE or direct-service "
                "sales at wholesale-like prices). Ownership from Utility_Data, Short_Form, Sales (fallback: same "
                "utility in another state). "
                "Public power = municipal, cooperative, political subdivision (PUD), state, federal, municipal "
                "marketing authority."),
        limitations=("Utility prices are statewide averages across all industrial customers of a utility (mixing "
                     "transmission- and distribution-voltage customers and load factors); a new large load's tariff "
                     "can differ substantially, and economic-development / large-load rates are not observable here. "
                     "County weighting uses statewide utility sales, not county sales. About 1,700 small EIA-861S "
                     "short-form utilities report no sector split, so counties served only by them have no price "
                     "(they still count in n_utilities and public power). In retail-choice states the energy component "
                     "is a state average of competitive suppliers. Service-territory lists are utility-reported and "
                     "include counties with tiny service areas, so n_utilities overstates practical choice of supplier. "
                     "Utilities sometimes classify large customers as commercial, leaving no industrial price. "
                     "Price data are calendar 2024 and do not reflect 2025-26 increases."),
    )


if __name__ == "__main__":
    main()
