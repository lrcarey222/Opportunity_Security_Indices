"""BLS QCEW county employment, manufacturing and electro-industrial industries (People / Competitiveness).

Source: BLS Quarterly Census of Employment and Wages open-data CSV "industry slices"
(https://data.bls.gov/cew/data/api/{year}/a/industry/{code}.csv). One file per NAICS code carries every
geography (national, state, MSA, county), so ~20 requests cover all US counties for two years.

Slices already cached by the readiness system (../Electro-Industrial-Geos/data/raw_cache/qcew) are read
in place; anything else is downloaded to data/raw/bls_qcew/.

Lessons carried over from the readiness system (docs/bls_qcew_options.md there):
  * suppressed cells (disclosure_code 'N') arrive as literal 0 -> treated as UNKNOWN, never 0;
  * establishment counts are published even when employment is suppressed;
  * suppression is decided per period, so growth is computed only on matched (both-years disclosed) cells;
  * a county with no row in an industry slice has no covered establishments in it -> a true zero.

Outputs: data/interim/bls_qcew__county_metrics.csv, bls_qcew__source.json
"""
from __future__ import annotations

import io
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import EIG, counties, raw_dir, write_county_metrics, write_source  # noqa: E402

SOURCE_ID = "bls_qcew"
YEAR, BASE_YEAR = 2024, 2019
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
URL = "https://data.bls.gov/cew/data/api/{year}/a/industry/{code}.csv"
EIG_CACHE = EIG / "data" / "raw_cache" / "qcew"

# Detailed industries published as comp_naics_<code>_emp / _lq (private ownership unless noted)
DETAIL = {
    "325": "Chemical manufacturing",
    "331": "Primary metal manufacturing",
    "332": "Fabricated metal product manufacturing",
    "333": "Machinery manufacturing",
    "335": "Electrical equipment, appliance and component manufacturing",
    "3344": "Semiconductor and other electronic component manufacturing",
    "3353": "Electrical equipment manufacturing (transformers, switchgear, motors)",
    "3359": "Other electrical equipment and component manufacturing (incl. batteries, wire)",
    "3361": "Motor vehicle manufacturing",
    "3363": "Motor vehicle parts manufacturing",
    "3364": "Aerospace product and parts manufacturing",
    "2211": "Electric power generation, transmission and distribution (all ownerships)",
    "23821": "Electrical contractors and other wiring installation contractors",
}
# The readiness system's electro-industrial MANUFACTURING codes (Electro-Industrial-Geos
# R/v2/adapters_public.R: V2_QCEW_BUNDLE manufacturing part + sector LQ codes 3344, 3361, 3363).
ELECTRO_MFG = ["3342", "3344", "3351", "3353", "3359", "3361", "3363"]
ALL_OWNERSHIP = {"2211"}  # public power (federal TVA/BPA, state, municipal/PUD) is a large share of utility jobs

# Re-keying of the 2019 vintage to the 2023 frame. Growth is transferred as a RATE computed over an area that
# is identical in both years: Valdez-Cordova AK (02261) = Chugach (02063) + Copper River (02066) exactly;
# Connecticut's 2022 planning regions do not nest in the old counties, so the only like-for-like area is the
# whole state -> every planning region takes Connecticut's statewide 2019-2024 rate.
REKEY_2019 = {
    "02261": (["02261"], ["02063", "02066"]),
    "CT": (["09001", "09003", "09005", "09007", "09009", "09011", "09013", "09015"],
           ["09110", "09120", "09130", "09140", "09150", "09160", "09170", "09180", "09190"]),
}


def get_slice(year: int, code: str) -> pd.DataFrame | None:
    """One annual-average industry slice; EIG cache first, then data/raw/bls_qcew, then download."""
    fname = f"{year}_a_{code.replace('-', '_')}.csv"
    for p in (EIG_CACHE / fname, raw_dir(SOURCE_ID) / fname):
        if p.exists() and p.stat().st_size > 1000:
            return pd.read_csv(p, dtype=str)
    url = URL.format(year=year, code=code)
    for attempt in range(3):
        try:
            r = requests.get(url, headers=UA, timeout=120)
            if r.status_code == 404:
                print(f"  404 {url}")
                return None
            r.raise_for_status()
            (raw_dir(SOURCE_ID) / fname).write_bytes(r.content)
            print(f"  downloaded {fname} ({len(r.content)/1e6:.1f} MB)")
            return pd.read_csv(io.BytesIO(r.content), dtype=str)
        except requests.RequestException as e:
            print(f"  attempt {attempt+1} failed for {url}: {e}")
            time.sleep(3 * (attempt + 1))
    raise RuntimeError(f"could not fetch {url}")


def county_rows(df: pd.DataFrame, own: str | set[str]) -> pd.DataFrame:
    """County rows (5-digit numeric FIPS, not state totals 'ss000', not unknown 'ss999')."""
    own = {own} if isinstance(own, str) else own
    d = df[df.area_fips.str.fullmatch(r"\d{5}") & ~df.area_fips.str.endswith(("000", "999"))
           & df.own_code.isin(own)].copy()
    for c in ["annual_avg_estabs", "annual_avg_emplvl", "avg_annual_pay", "lq_annual_avg_emplvl"]:
        d[c] = pd.to_numeric(d[c], errors="coerce")
    d["suppressed"] = d.disclosure_code.fillna("").eq("N")
    return d


def us_row(df: pd.DataFrame, own: str) -> pd.Series:
    r = df[(df.area_fips == "US000") & (df.own_code == own)]
    return r.iloc[0] if len(r) else None


def industry_frame(year: int, code: str, frame: pd.Index) -> pd.DataFrame:
    """Per-county emp / estabs / lq / pay for one industry, indexed by county_fips over `frame`.

    status: 'disclosed', 'suppressed' (employment unknown) or 'absent' (no establishments -> true 0).
    """
    df = get_slice(year, code)
    if df is None:
        return None
    if code in ALL_OWNERSHIP:
        d = county_rows(df, {"1", "2", "3", "5"})
        g = d.groupby("area_fips").agg(emp=("annual_avg_emplvl", "sum"), estabs=("annual_avg_estabs", "sum"),
                                       any_supp=("suppressed", "any"))
        g["lq"] = np.nan  # computed later against total covered employment
        g["pay"] = np.nan
        g["status"] = np.where(g.any_supp, "suppressed", "disclosed")
        g = g.drop(columns="any_supp")
    else:
        d = county_rows(df, "5").set_index("area_fips")
        g = pd.DataFrame({"emp": d.annual_avg_emplvl, "estabs": d.annual_avg_estabs,
                          "lq": d.lq_annual_avg_emplvl, "pay": d.avg_annual_pay,
                          "status": np.where(d.suppressed, "suppressed", "disclosed")})
        g.loc[d.lq_disclosure_code.fillna("").eq("N").values, "lq"] = np.nan
    g = g.reindex(frame)
    g["status"] = g["status"].fillna("absent")
    g.loc[g.status == "absent", ["emp", "estabs", "lq"]] = 0.0
    g.loc[g.status == "suppressed", ["emp", "lq", "pay"]] = np.nan
    return g


def main() -> None:
    geo = counties()
    frame = pd.Index(geo.county_fips, name="county_fips")
    rows: list[pd.DataFrame] = []
    vint = f"{YEAR} annual average"

    def emit(metric, s, unit, notes="", vintage=vint, tag="P"):
        s = s.dropna()
        if isinstance(notes, pd.Series):
            notes = notes.reindex(s.index).fillna("").values
        rows.append(pd.DataFrame({"county_fips": s.index.values, "metric_id": metric, "value": s.values,
                                  "unit": unit, "vintage": vintage, "tag": tag, "notes": notes}))

    # ---- totals --------------------------------------------------------------------------------
    tot = get_slice(YEAR, "10")
    t_all = county_rows(tot, "0").set_index("area_fips")
    t_prv = county_rows(tot, "5").set_index("area_fips")
    total_emp = t_all.annual_avg_emplvl.where(~t_all.suppressed).reindex(frame)
    priv_emp = t_prv.annual_avg_emplvl.where(~t_prv.suppressed).reindex(frame)
    emit("people_total_emp", total_emp, "jobs",
         "QCEW covered employment, all ownerships (industry 10, own_code 0); place of work")
    emit("people_private_emp", priv_emp, "jobs", "QCEW covered employment, private ownership (own_code 5)")
    us_tot = float(us_row(tot, "0").annual_avg_emplvl)

    # ---- manufacturing --------------------------------------------------------------------------
    mfg = industry_frame(YEAR, "31-33", frame)
    mfg0 = industry_frame(BASE_YEAR, "31-33", frame.union(pd.Index(sorted({o for olds, _ in REKEY_2019.values() for o in olds}))))
    emit("people_mfg_emp", mfg.emp, "jobs",
         "Private manufacturing (NAICS 31-33) employment; omitted where BLS suppresses (disclosure N)")
    emit("people_mfg_estabs", mfg.estabs, "establishments",
         "Private manufacturing establishments (published even where employment is suppressed)")
    emit("people_mfg_avg_annual_wage", mfg.pay, "USD/yr",
         "Average annual pay per private manufacturing job; aggregate as mean weighted by people_mfg_emp")
    share = (mfg.emp / priv_emp * 100).where(priv_emp > 0)
    emit("people_mfg_share", share, "percent",
         "Manufacturing as % of private employment; candidate value = sum(people_mfg_emp)/sum(people_private_emp)")
    emit("people_mfg_lq", mfg.lq, "LQ",
         "BLS-published location quotient vs US (private employment base); aggregate as mean weighted by people_private_emp")

    # matched-basket growth 2019 -> 2024 (both years disclosed; 'absent' = true zero)
    e24 = mfg.emp
    e19 = mfg0.emp.reindex(frame)
    change = e24 - e19
    growth_rate = (change / e19).where(e19 > 0)
    notes_g = pd.Series("Matched basket: counties with known manufacturing employment in both 2019 and 2024",
                        index=frame)
    # re-keyed counties: take the growth rate of the smallest like-for-like area (see REKEY_2019)
    for key, (olds, news) in REKEY_2019.items():
        if key == "CT":  # published state rows (09000): disclosed in both years, unlike some CT county cells
            st = [get_slice(y, "31-33") for y in (YEAR, BASE_YEAR)]
            v24, v19 = [float(d[(d.area_fips == "09000") & (d.own_code == "5")].annual_avg_emplvl.iloc[0]) for d in st]
            rate = v24 / v19 - 1
        else:
            s24, s19 = mfg.emp.reindex(news), mfg0.emp.reindex(olds)
            ok = s24.notna().all() and s19.notna().all() and s19.sum() > 0
            rate = s24.sum() / s19.sum() - 1 if ok else np.nan
        area = "Connecticut statewide" if key == "CT" else f"predecessor county {key} (= " + "+".join(news) + ")"
        for n in news:
            growth_rate[n] = rate
            change[n] = mfg.emp[n] * rate / (1 + rate) if pd.notna(rate) and rate > -1 else np.nan
            notes_g[n] = (f"APPROXIMATION: {BASE_YEAR} data are on pre-2022 counties; this county takes the "
                          f"{BASE_YEAR}-{YEAR} rate of {area}, applied to its own {YEAR} level")
    gv = f"{BASE_YEAR}-{YEAR} annual averages"
    emit("comp_mfg_emp_change_2019_2024", change.round(1), "jobs", notes_g.reindex(change.dropna().index), vintage=gv)
    gp = (growth_rate * 100).where(np.isfinite(growth_rate))
    emit("comp_mfg_emp_growth_2019_2024_pct", gp.round(2), "percent",
         notes_g.reindex(gp.dropna().index).str.cat(
             pd.Series("; candidate rate = sum(change)/sum(people_mfg_emp - change)", index=gp.dropna().index)),
         vintage=gv)

    # ---- detailed industries ----------------------------------------------------------------------
    supp_stats = {}
    for code, label in DETAIL.items():
        f = industry_frame(YEAR, code, frame)
        if f is None:
            print(f"WARNING: no slice for {code}")
            continue
        if code in ALL_OWNERSHIP:
            us = get_slice(YEAR, code)
            us_emp = pd.to_numeric(us[(us.area_fips == "US000") & us.own_code.isin(["1", "2", "3", "5"])]
                                   .annual_avg_emplvl).sum()
            f["lq"] = ((f.emp / total_emp) / (us_emp / us_tot)).where(total_emp > 0)
            base_note = "all ownerships (private + federal + state + local); LQ vs total covered employment"
        else:
            base_note = "private ownership; BLS-published LQ vs private employment"
        n_present = (f.status != "absent").sum()
        n_supp = (f.status == "suppressed").sum()
        supp_stats[code] = (int(n_present), int(n_supp))
        emit(f"comp_naics_{code}_emp", f.emp, "jobs",
             f"NAICS {code} {label}; {base_note}; 0 = no covered establishments; omitted where suppressed")
        emit(f"comp_naics_{code}_lq", f.lq.round(3), "LQ",
             f"NAICS {code} {label}; {base_note}; aggregate as mean weighted by people_private_emp")

    # ---- electro-industrial manufacturing bundle ----------------------------------------------------
    emp_sum = pd.Series(0.0, index=frame)
    est_sum = pd.Series(0.0, index=frame)
    known = pd.Series(0, index=frame)
    for code in ELECTRO_MFG:
        f = industry_frame(YEAR, code, frame)
        emp_sum += f.emp.fillna(0)
        est_sum += f.estabs.fillna(0)
        known += (f.status != "suppressed").astype(int)
        supp_stats.setdefault(code, (int((f.status != "absent").sum()), int((f.status == "suppressed").sum())))
    dshare = known / len(ELECTRO_MFG)
    codes_txt = ", ".join(ELECTRO_MFG)
    emit("comp_electro_mfg_emp", emp_sum, "jobs",
         f"Sum of disclosed private employment in the readiness system's electro-industrial manufacturing NAICS "
         f"({codes_txt}); a LOWER BOUND where comp_electro_mfg_disclosed_share < 1")
    emit("comp_electro_mfg_disclosed_share", dshare.round(3), "share",
         f"Share of the {len(ELECTRO_MFG)} code cells whose employment is known (disclosed, or no establishments); "
         "aggregate as min or mean")
    emit("comp_electro_mfg_estabs", est_sum, "establishments",
         f"Private establishments in NAICS {codes_txt} (never suppressed)")

    out = pd.concat(rows, ignore_index=True)
    out = out[out.county_fips.isin(frame)]
    p = write_county_metrics(SOURCE_ID, out)
    print(f"wrote {p} ({len(out)} rows, {out.metric_id.nunique()} metrics)")
    cov = out.groupby("metric_id").county_fips.nunique()
    print(cov.to_string())
    print("suppression (counties with establishments, of which employment suppressed):", supp_stats)

    supp_txt = "; ".join(f"{c}: {s}/{n}" for c, (n, s) in supp_stats.items())
    write_source(
        SOURCE_ID,
        name="Quarterly Census of Employment and Wages (QCEW), annual averages by county and industry",
        publisher="US Bureau of Labor Statistics",
        url="https://data.bls.gov/cew/data/api/{year}/a/industry/{code}.csv",
        license="Public domain (US Government work)",
        vintage=f"{YEAR} annual averages (growth vs {BASE_YEAR}); the {YEAR + 1} annual file is also published",
        tag="P",
        geography="County (50 states + DC; 2023 county frame, Connecticut planning regions in 2024 data)",
        method=(
            "Industry slices (one national file per NAICS code: 10, 31-33, " + ", ".join(DETAIL) + ", "
            + codes_txt + ") for 2024 and 2019; county rows only (5-digit area_fips, excluding ss000 state totals, "
            "ss999 'unknown county' and MSA C-codes). Private ownership (own_code 5) except totals (own_code 0) "
            "and NAICS 2211 (sum of own_codes 1,2,3,5 because public power is a large share of utility jobs). "
            "disclosure_code 'N' -> employment, pay and LQ omitted (unknown); counties with no row in a slice "
            "-> 0 (no covered establishments). LQs are BLS-published (lq_annual_avg_emplvl) except 2211, "
            "computed against total covered employment. Growth 2019-2024 uses only counties disclosed in both "
            "years (matched basket). Electro-industrial manufacturing = the readiness system's codes "
            f"({codes_txt}), summed where disclosed, with the known-cell share published alongside. Slices "
            "already cached by Electro-Industrial-Geos are read in place; others cached in data/raw/bls_qcew."),
        limitations=(
            "QCEW suppresses any cell that would disclose an employer; at county x 3/4-digit NAICS suppression "
            "is heavy (counties with establishments / suppressed: " + supp_txt + "). Suppressed cells are "
            "omitted, so candidate sums of comp_naics_* and comp_electro_mfg_emp are LOWER BOUNDS; use "
            "establishment counts (never suppressed) and the disclosed-share metric to judge reliability. "
            "Suppression is per period, so growth is only for matched cells. Place-of-work, UI-covered jobs "
            "only (excludes self-employed, most agricultural, military). Connecticut 2019 data are on "
            "pre-2022 counties, which do not nest in the planning regions: every CT region carries the statewide "
            "2019-2024 manufacturing growth rate (no within-state discrimination); Valdez-Cordova AK (02261) "
            "was split into 02063/02066 and both take its rate. An employer-level estimate of "
            "suppressed cells would need commercial data (e.g. Lightcast, Dun & Bradstreet) or state LMI "
            "confidential-data partnerships."),
    )


if __name__ == "__main__":
    main()
