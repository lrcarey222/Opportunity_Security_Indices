"""BLS Local Area Unemployment Statistics (LAUS), county annual averages (People readiness).

Preferred file: BLS laucnty24.xlsx (2024 annual averages). www.bls.gov returns HTTP 403 to scripted
requests (Akamai bot protection), as does download.bls.gov; the keyless BLS API is capped at 25
series/query and 25 queries/day, far short of 3,144 counties. So the script falls back to the USDA
Economic Research Service county unemployment file, which republishes LAUS county annual averages
unchanged (latest year 2023). If a copy of laucnty24.xlsx is placed in data/raw/bls_laus/ (e.g. saved
from a browser), the script uses it instead.

Outputs: data/interim/bls_laus__county_metrics.csv, bls_laus__source.json
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, raw_dir, write_county_metrics, write_source  # noqa: E402

SOURCE_ID = "bls_laus"
BLS_URL = "https://www.bls.gov/lau/laucnty24.xlsx"
ERS_URL = ("https://www.ers.usda.gov/media/5497/unemployment-and-median-household-income-for-the-united-"
           "states-states-and-counties-2000-23.csv?v=50478")
BROWSER_UA = {"User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) "
                            "Chrome/126.0 Safari/537.36"}
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}


def fetch(url: str, dest: Path, headers: dict) -> Path | None:
    if dest.exists() and dest.stat().st_size > 10_000:
        return dest
    try:
        r = requests.get(url, headers=headers, timeout=120)
        if r.status_code != 200 or r.content[:15].lower().startswith(b"<!doctype html"):
            print(f"  {url} -> HTTP {r.status_code}")
            return None
        dest.write_bytes(r.content)
        return dest
    except requests.RequestException as e:
        print(f"  {url} failed: {e}")
        return None


def from_bls(p: Path) -> pd.DataFrame:
    d = pd.read_excel(p, header=None, dtype=str)
    # data rows: LAUS code, state fips, county fips, name, year, (blank), labor force, employed, unemployed, rate
    d = d[d[1].fillna("").str.fullmatch(r"\d{1,2}") & d[2].fillna("").str.fullmatch(r"\d{1,3}")]
    d = d.dropna(axis=1, how="all")
    d.columns = ["laus", "st", "co", "name", "year", "lf", "emp", "unemp", "rate"][: d.shape[1]]
    return pd.DataFrame({"county_fips": d.st.str.zfill(2) + d.co.str.zfill(3),
                         "lf": pd.to_numeric(d.lf, errors="coerce"), "unemp": pd.to_numeric(d.unemp, errors="coerce"),
                         "rate": pd.to_numeric(d.rate, errors="coerce"), "year": d.year.iloc[0]})


def from_ers(p: Path, year: int = 2023) -> pd.DataFrame:
    d = pd.read_csv(p, dtype={"FIPS_Code": str})
    d["county_fips"] = d.FIPS_Code.str.zfill(5)
    w = d[d.Attribute.isin([f"Civilian_labor_force_{year}", f"Unemployed_{year}", f"Unemployment_rate_{year}"])]
    w = w.pivot_table(index="county_fips", columns="Attribute", values="Value", aggfunc="first")
    return pd.DataFrame({"county_fips": w.index, "lf": pd.to_numeric(w[f"Civilian_labor_force_{year}"]).values,
                         "unemp": pd.to_numeric(w[f"Unemployed_{year}"]).values,
                         "rate": pd.to_numeric(w[f"Unemployment_rate_{year}"]).values, "year": str(year)})


# Connecticut planning region (2022) <- pre-2022 county holding most of it (build_geography.PEA_LOOKUP_ALIAS)
CT_ALIAS = {"09110": "09003", "09120": "09001", "09130": "09007", "09140": "09009", "09150": "09015",
            "09160": "09005", "09170": "09009", "09180": "09011", "09190": "09001"}


def rekey_connecticut(d: pd.DataFrame, geo: pd.DataFrame) -> pd.DataFrame:
    """If the file is on pre-2022 CT counties, approximate planning-region values: unemployment rate from the
    predominant old county; labor force = region population x Connecticut's labor-force/population ratio
    (old-county totals cannot be split without town data); unemployed = labor force x rate."""
    if set(CT_ALIAS) & set(d.county_fips):
        return d.assign(approx="")
    old = d.set_index("county_fips")
    ct_lf = old.loc[[c for c in old.index if c.startswith("09") and c != "09000"], "lf"].sum()
    ct_pop = geo.loc[geo.state_fips.astype(str).str.zfill(2) == "09", "population"].sum()
    pops = geo.set_index("county_fips").population
    new = []
    for region, oc in CT_ALIAS.items():
        if oc not in old.index:
            continue
        lf = round(pops[region] * ct_lf / ct_pop)
        rate = old.at[oc, "rate"]
        new.append({"county_fips": region, "lf": lf, "unemp": round(lf * rate / 100), "rate": rate,
                    "year": old.at[oc, "year"],
                    "approx": f"; APPROXIMATION: file is on pre-2022 CT counties - rate from {oc}, labor force = "
                              "region population x CT labor-force/population ratio"})
    print(f"  re-keyed {len(new)} Connecticut planning regions from pre-2022 counties")
    return pd.concat([d.assign(approx=""), pd.DataFrame(new)], ignore_index=True)


def main() -> None:
    rd = raw_dir(SOURCE_ID)
    p = fetch(BLS_URL, rd / "laucnty24.xlsx", BROWSER_UA)
    if p is not None:
        d, via = from_bls(p), "BLS laucnty24.xlsx"
    else:
        p = fetch(ERS_URL, rd / "ers_unemployment_2000_23.csv", UA)
        if p is None:
            raise RuntimeError("neither BLS nor ERS LAUS county file could be fetched")
        d, via = from_ers(p), "USDA ERS county unemployment file (LAUS annual averages)"
    year = d.year.iloc[0]
    geo = counties()
    frame = set(geo.county_fips)
    d = rekey_connecticut(d, geo)
    d = d[d.county_fips.isin(frame)]
    missing = sorted(frame - set(d.county_fips))
    print(f"{via}, {year}: {len(d)} counties; missing {len(missing)} {missing[:10]}")

    vint = f"{year} annual average"
    note = f"LAUS {year} annual average (via {via}); place of residence"
    rows = []
    for metric, col, unit, extra in [
        ("people_labor_force", "lf", "persons", ""),
        ("people_unemployed", "unemp", "persons", ""),
        ("people_unemployment_rate", "rate", "percent",
         "; candidate rate = sum(people_unemployed)/sum(people_labor_force)"),
    ]:
        s = d[["county_fips", col, "approx"]].dropna(subset=[col])
        rows.append(pd.DataFrame({"county_fips": s.county_fips, "metric_id": metric, "value": s[col],
                                  "unit": unit, "vintage": vint, "tag": "P", "notes": note + extra + s.approx}))
    out = pd.concat(rows, ignore_index=True)
    print(write_county_metrics(SOURCE_ID, out), len(out))
    print(out.groupby("metric_id").value.describe().round(2))

    write_source(
        SOURCE_ID,
        name="Local Area Unemployment Statistics (LAUS), county annual averages",
        publisher="US Bureau of Labor Statistics (republished by USDA Economic Research Service)",
        url=f"{BLS_URL} (preferred); fallback used: {ERS_URL}" if "ERS" in via else BLS_URL,
        license="Public domain (US Government work)",
        vintage=vint,
        tag="P",
        geography="County (50 states + DC; Connecticut planning regions, Chugach/Copper River AK)",
        method=(f"Read via {via}. Civilian labor force, unemployed persons and unemployment rate per county. "
                "Rows kept for counties in the 2023 national frame."),
        limitations=(
            "The BLS 2024 county file (laucnty24.xlsx) could not be retrieved by script: www.bls.gov and "
            "download.bls.gov return HTTP 403 to non-browser clients, and the keyless BLS API's daily quota is far "
            "below 3,144 counties x 2 series. Connecticut: the ERS file carries 2023 values only for the pre-2022 counties, so planning-region values are approximated (rate from the predominant old county; labor force from region population x the state labor-force/population ratio). Kalawao HI (15005) is published combined with Maui and is omitted. The ERS republication (identical LAUS values) currently ends at "
            "2023, so this is one year older than QCEW. To upgrade, save laucnty24.xlsx (or laucnty25.xlsx) from "
            "a browser into data/raw/bls_laus/ and re-run. LAUS county estimates are model-based (small counties "
            "have wide error), by place of residence (QCEW is by place of work), and annual averages mask "
            "seasonal and very recent changes. Unemployment rate is a weak discriminator of skilled-labour "
            "availability for manufacturing; occupation-level supply (welders, electricians, technicians) "
            "needs commercial job-posting/skills data (e.g. Lightcast) or workforce-board engagement (C/S)."),
    )


if __name__ == "__main__":
    main()
