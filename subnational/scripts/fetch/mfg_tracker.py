"""IndustrialSage U.S. Manufacturing Investment Tracker (licensed export) -> county aggregates only (tag C).

Reads the emailed export in place from the readiness system, plus that system's project registry
(outputs/review/project_registry_industrialsage.csv: parsed states, programme-level flag, CIM match class).
Free-text locations are resolved to counties with the Census 2024 Gazetteer (places + county subdivisions)
and county names. NO project rows, names or locations are written - only county sums.

Run: python scripts/fetch/mfg_tracker.py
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
from common import EIG, counties, county_of, raw_dir, write_county_metrics, write_source  # noqa: E402

SOURCE_ID = "mfg_tracker"
TRACKER = EIG / "data/raw/US-Manufacturing-Investment-Tracker_10-16-26.csv"
REGISTRY = EIG / "outputs/review/project_registry_industrialsage.csv"
GAZ = "https://www2.census.gov/geo/docs/maps-data/data/gazetteer/2024_Gazetteer/{}"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
SUFFIX = re.compile(r"\s+(city|town|village|borough|CDP|township|municipality|charter township|plantation|"
                    r"city and borough|unified government.*|consolidated government.*|metro government.*|"
                    r"urban county|corporation)(\s*\(balance\))?$", re.I)


def gazetteer(fname: str) -> pd.DataFrame:
    p = raw_dir(SOURCE_ID) / fname
    if not p.exists():
        r = requests.get(GAZ.format(fname), headers=UA, timeout=120)
        r.raise_for_status()
        p.write_bytes(r.content)
    with zipfile.ZipFile(p) as z:
        df = pd.read_csv(io.BytesIO(z.read(z.namelist()[0])), sep="\t", dtype=str, encoding="latin1")
    df.columns = [c.strip() for c in df.columns]
    return df


def norm(s: str) -> str:
    s = s.lower().replace("saint ", "st ").replace("st. ", "st ").replace("ft. ", "fort ")
    s = re.sub(r"\bmt\.?\s", "mount ", s)
    return re.sub(r"[^a-z0-9]", "", s)


def build_lookup(geo: pd.DataFrame) -> dict[tuple[str, str], str]:
    """(state, normalized place name) -> county FIPS of the place's internal point."""
    look: dict[tuple[str, str], tuple[int, str]] = {}
    for fname, rank in (("2024_Gaz_cousubs_national.zip", 2), ("2024_Gaz_place_national.zip", 1)):
        g = gazetteer(fname)
        g = g[g.USPS.isin(set(geo.state))]
        for st, nm, la, lo, aland in zip(g.USPS, g.NAME, g.INTPTLAT, g.INTPTLONG, g.ALAND):
            base = SUFFIX.sub("", nm)
            keys = [((st, norm(base)), rank)]
            if re.search(r"\sCity$", base):  # 'Boise City city' -> also 'Boise'
                keys.append(((st, norm(re.sub(r"\sCity$", "", base))), rank + 2))
            for key, rk in keys:
                pri = (rk, -float(aland or 0))  # prefer places over county subdivisions, then larger
                if key not in look or pri < look[key][0]:
                    look[key] = (pri, (float(la), float(lo)))
    out = {}
    for k, (_, (la, lo)) in look.items():
        out[k] = county_of(la, lo)
    return {k: v for k, v in out.items() if v}


STATE_NAMES = None


def segments(loc: str) -> list[str]:
    return [s for s in re.split(r"\s*(?:\+|&|;| and |/)\s*", loc) if s.strip()]


def resolve(seg: str, states: list[str], geo: pd.DataFrame, look: dict) -> list[str]:
    """County FIPS for one location segment ([] if only a state or unresolvable)."""
    global STATE_NAMES
    if STATE_NAMES is None:
        STATE_NAMES = {}
        for st in geo.state.unique():
            STATE_NAMES[st.lower()] = st
    full = {"alabama": "AL", "alaska": "AK", "arizona": "AZ", "arkansas": "AR", "california": "CA", "colorado": "CO",
            "connecticut": "CT", "delaware": "DE", "florida": "FL", "georgia": "GA", "hawaii": "HI", "idaho": "ID",
            "illinois": "IL", "indiana": "IN", "iowa": "IA", "kansas": "KS", "kentucky": "KY", "louisiana": "LA",
            "maine": "ME", "maryland": "MD", "massachusetts": "MA", "michigan": "MI", "minnesota": "MN",
            "mississippi": "MS", "missouri": "MO", "montana": "MT", "nebraska": "NE", "nevada": "NV",
            "new hampshire": "NH", "new jersey": "NJ", "new mexico": "NM", "new york": "NY", "north carolina": "NC",
            "north dakota": "ND", "ohio": "OH", "oklahoma": "OK", "oregon": "OR", "pennsylvania": "PA",
            "rhode island": "RI", "south carolina": "SC", "south dakota": "SD", "tennessee": "TN", "texas": "TX",
            "utah": "UT", "vermont": "VT", "virginia": "VA", "washington": "WA", "west virginia": "WV",
            "wisconsin": "WI", "wyoming": "WY", "district of columbia": "DC"}
    # explicit state in the segment overrides the row's states
    work, st_here = seg, []
    for k in sorted(full, key=len, reverse=True):  # longest first: 'West Virginia' before 'Virginia'
        if re.search(rf"\b{k}\b", work, re.I) and not re.search(rf"\b{k}\s+(springs|city|beach)\b", work, re.I):
            st_here.append(full[k])
            work = re.sub(rf"\b{k}\b", " ", work, flags=re.I)
    st_here += [a for a in re.findall(r"\b([A-Z]{2})\b", seg) if a in STATE_NAMES.values()]
    cand_states = list(dict.fromkeys(st_here)) or states
    if len(cand_states) != 1:
        return []
    st = cand_states[0]
    g = geo[geo.state == st]
    # 1) explicit county / parish names
    hits = []
    for m in re.finditer(r"([A-Z][\w.'\- ]+?)\s+(County|Parish|Borough)\b", seg):
        nm = m.group(1).split(",")[-1].strip()
        nm = re.sub(r"^.*\(", "", nm).strip()
        sel = g[g.county_name.str.lower() == f"{nm} {m.group(2)}".lower()]
        if len(sel):
            hits.append(sel.county_fips.iloc[0])
    if hits:
        return list(dict.fromkeys(hits))
    # 2) places: parenthetical first, then the main text
    paren = re.findall(r"\(([^)]*)\)", seg)
    main = re.sub(r"\([^)]*\)", " ", seg)

    def places(text: str) -> list[str]:
        found = []
        for tok in re.split(r",|\bnear\b|\bin\b", text):
            t = tok.strip()
            if t.lower() in full or t.upper() in STATE_NAMES.values():  # a bare state name is not a place
                continue
            if t and look.get((st, norm(t))):  # e.g. 'Colorado Springs', 'Virginia Beach'
                found.append(look[(st, norm(t))])
                continue
            t = re.sub(r"\b(" + "|".join(sorted(full, key=len, reverse=True)) + r")\b", "", t, flags=re.I)
            t = re.sub(r"\b[A-Z]{2}\b", "", t)
            t = re.sub(r"\b(area|region|metro|statewide|township|twp\.?|port of|greater|campus|site|plant|hq|arsenal)\b", "",
                       t, flags=re.I).strip(" .-")
            if not t:
                continue
            f = look.get((st, norm(t)))
            if f:
                found.append(f)
        return found

    for text in paren + [main]:
        f = places(text)
        if f:
            return list(dict.fromkeys(f))
    return []


def main() -> None:
    geo = counties()
    look = build_lookup(geo)
    raw = pd.read_csv(TRACKER, skiprows=2)
    reg = pd.read_csv(REGISTRY)
    reg = reg[reg.source == "industrialsage"]
    assert len(reg) == len(raw), "registry is out of step with the tracker export"
    total_usd = reg.amount_usd.sum()

    alloc = []  # (county, share_of_project, amount, new_to_cim)
    status = {}
    for _, r in reg.iterrows():
        if bool(r.programme_level) or r.n_states == 0 or pd.isna(r.location):
            status[r.source_row] = "programme_or_national"
            continue
        states = str(r.states).split("|") if pd.notna(r.states) else []
        states = [s.strip() for s in re.split(r"[|;, ]+", ",".join(states)) if s.strip()]
        segs = segments(str(r.location))
        res = [resolve(s, states, geo, look) for s in segs]
        if not any(res):
            status[r.source_row] = "state_only_or_unresolved"
            continue
        status[r.source_row] = "county_resolved" if all(res) else "partly_resolved"
        # a partly located corporate pledge ('Wilson NC + 3 other sites') says nothing about the named site's share:
        # count the project where it is named, but do not attribute dollars
        amt = float(r.amount_usd or 0) if all(res) else 0.0
        for counties_ in res:
            for c in counties_:
                alloc.append((c, amt / len(segs) / len(counties_), r.match_class == "new_to_cim", r.source_row))
    a = pd.DataFrame(alloc, columns=["county_fips", "usd", "new_to_cim", "row"])
    st = pd.Series(status).value_counts()
    usd_by = reg.assign(st=reg.source_row.map(status)).groupby("st").amount_usd.sum() / 1e9
    print(st.to_dict()); print(usd_by.round(1).to_dict())
    print(f"allocated ${a.usd.sum()/1e9:,.1f}B of ${total_usd/1e9:,.1f}B to {a.county_fips.nunique()} counties")

    fr = geo.county_fips
    note = ("IndustrialSage tracker (announcements >= $50M, Jan 2025 - Oct 2026), county-resolved projects only; "
            "multi-site projects split equally across named sites; projects with unlocated extra sites are counted but carry no dollars; programme-level / national pledges and state-only "
            "locations excluded. Licensed (C): county aggregates only.")
    rows = []
    for mid, s, unit in [
        ("comp_tracker_projects_n", a.groupby("county_fips").row.nunique(), "projects"),
        ("comp_tracker_capex_musd", a.groupby("county_fips").usd.sum() / 1e6, "USD million (announced, nominal)"),
        ("comp_tracker_new_to_cim_capex_musd", a[a.new_to_cim].groupby("county_fips").usd.sum() / 1e6,
         "USD million (announced, nominal)"),
    ]:
        s = s.reindex(fr).fillna(0.0)
        n = note + (" Only projects the readiness-system registry classed new_to_cim (not already in CIM)."
                    if "new_to_cim" in mid else "")
        rows.append(pd.DataFrame({"county_fips": s.index, "metric_id": mid, "value": s.values.round(3), "unit": unit, "notes": n}))
    m = pd.concat(rows, ignore_index=True)
    m["vintage"] = "export 2026-10-16 (announcements 2025-01 to 2026-10)"
    m["tag"] = "C"
    write_county_metrics(SOURCE_ID, m)

    pct = 100 * a.usd.sum() / total_usd
    write_source(
        SOURCE_ID,
        name="IndustrialSage U.S. Manufacturing Investment Tracker (emailed CSV export)",
        publisher="IndustrialSage, Inc.",
        url="https://www.industrialsage.com/us-manufacturing-investment-tracker/",
        license=("Licensed / unresolved: file states CC BY 4.0 but site Terms restrict use to personal, non-commercial "
                 "purposes. Treated as commercial (C); only county aggregates are written, no project rows."),
        vintage="export dated 2026-10-16; announcements Jan 2025 - Oct 2026",
        tag="C",
        geography="free-text location -> county (Census 2024 Gazetteer places / county subdivisions -> county by internal point; explicit county names)",
        method=("Read in place from ../Electro-Industrial-Geos together with its project registry (parsed states, "
                "programme-level flag, CIM match class). Location text split into sites on '+', '&', ';', 'and', '/'; each "
                "site resolved to a county via an explicit 'X County/Parish' name, else a Gazetteer place/county-subdivision "
                "name match in the site's state (parenthetical detail first). Amount split equally across sites and "
                f"across counties within a site; partly located pledges (named site + unnamed others) are counted but get no dollars. {st.to_dict()}; ${a.usd.sum()/1e9:,.0f}B of ${total_usd/1e9:,.0f}B "
                f"({pct:.0f}%) of announced value is allocated to counties."),
        limitations=("Announcements only (>= $50M since Jan 2025): no status, no cancellations, no coordinates, no sector or "
                     "jobs field (jobs appear only in free-text purpose, so comp_tracker_jobs is not produced). Headline "
                     "pledges are often multi-year, multi-site corporate totals; programme-level pledges (most of the "
                     "dollar value, e.g. Apple, IBM, pharma pledges) cannot be located and are excluded, so county totals "
                     "understate investment in places named only at state level. Overlaps CIM for batteries/solar/EV - use "
                     "comp_tracker_new_to_cim_capex_musd to avoid double counting. Gazetteer matching can mis-assign "
                     "ambiguous place names; amounts are nominal announced values, not capex estimates. Licence unresolved."),
    )
    print(m.groupby("metric_id").value.agg(["sum", lambda v: (v > 0).sum()]))


if __name__ == "__main__":
    main()
