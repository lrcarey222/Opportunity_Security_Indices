"""Europe candidate geographies: NUTS3 frame and the longlist.

The US pilot builds candidates from counties: metro areas split at state lines, plus non-metro counties
grouped by economic area within each state, so every candidate has exactly one state partner. The
European equivalent:

* building blocks: NUTS 2024 level-3 regions (GISCO 1:3M boundaries; Eurostat regional tables now use
  NUTS 2024);
* metro candidates: Eurostat **metropolitan regions** (NUTS3 approximations of functional urban areas
  of >= 250,000 people, from the "NUTS-3 Typologies" sheet of Eurostat's NUTS2021-NUTS2024.xlsx), **split at the
  boundary of the partner region** (config partner_level) so each has one regional partner:
  `<partner>-M<metro code>`;
* non-metro candidates: the remaining NUTS3 regions grouped by NUTS2 within the partner region (for
  countries whose partner is NUTS3, each region stands alone): `<code>-R`.

Excluded: France's outermost regions (FRY), the Canary Islands (ES70), Ceuta and Melilla (ES63, ES64):
off the continental grid.

Outputs: data/interim/geo_nuts3.csv, geo_candidates.csv, eu_nuts3.geojson.
"""
from __future__ import annotations

import json

import pandas as pd
from shapely.geometry import mapping, shape

from eu_common import (CONFIG, COUNTRIES, INTERIM, NUTS3_GEOJSON_URL, NUTS_XLSX_URL, download, eurostat, log,
                       raw_dir, read_excel_safe, write_source)

EXCLUDE_PREFIX = ("FRY", "ES70", "ES63", "ES64")


def main() -> None:
    d = raw_dir("gisco")
    gj = json.loads(download(NUTS3_GEOJSON_URL.format(lvl=3), d / "NUTS_RG_03M_2024_4326_LEVL_3.geojson")
                    .read_text(encoding="utf-8"))
    xl = download(NUTS_XLSX_URL, raw_dir("eurostat") / "NUTS2021-NUTS2024.xlsx")

    names = read_excel_safe(xl, sheet_name="NUTS2024")
    name_of = names.set_index("NUTS Code")["NUTS label"].to_dict()

    met = read_excel_safe(xl, sheet_name="NUTS-3 Typologies")
    met = met.rename(columns={"NUTS-3 Code": "nuts3", "Metro ID": "metro_code", "Metro name": "metro_label"})
    met = met.set_index("nuts3")[["metro_code", "metro_label"]]

    pop = eurostat("demo_r_pjanaggr3", raw_dir("eurostat") / f"demo_r_pjanaggr3_{CONFIG['data_year']}.json",
                   sex="T", age="TOTAL", unit="NR", time=str(CONFIG["data_year"]), geoLevel="nuts3")
    pop = pop.set_index("geo")["value"]

    rows, feats = [], []
    for f in gj["features"]:
        p = f["properties"]
        code, cc = p["NUTS_ID"], p["CNTR_CODE"]
        if cc not in COUNTRIES or code.startswith(EXCLUDE_PREFIX):
            continue
        lvl = CONFIG["partner_level"][cc]
        g = shape(f["geometry"])
        c = g.representative_point()
        m = met.loc[code] if code in met.index else None
        is_metro = m is not None and isinstance(m.metro_code, str) and m.metro_code.strip() != ""
        rows.append({
            "nuts3": code, "nuts3_name": p["NAME_LATN"], "country": cc, "nuts1": code[:3], "nuts2": code[:4],
            "partner_region": code[:2 + lvl], "partner_name": name_of.get(code[:2 + lvl], ""),
            "partner_type": CONFIG["partner_label"][cc],
            "metro_code": m.metro_code if is_metro else "", "metro_label": m.metro_label if is_metro else "",
            "population": pop.get(code), "lat": round(c.y, 5), "lon": round(c.x, 5),
        })
        feats.append({"type": "Feature", "properties": {"nuts3": code}, "geometry": mapping(g)})
    n3 = pd.DataFrame(rows)

    # candidates
    def cid(r):
        if r.metro_code:
            return f"{r.partner_region}-M{r.metro_code}"
        lvl = CONFIG["partner_level"][r.country]
        return f"{r.nuts2 if lvl <= 2 else r.nuts3}-R"
    n3["candidate_id"] = n3.apply(cid, axis=1)
    split = n3[n3.metro_code != ""].groupby("metro_code")["partner_region"].nunique()

    def cname(r):
        if r.metro_code:
            nm = r.metro_label
            if split.get(r.metro_code, 1) > 1:
                nm += f" ({r.partner_name} part)"
            return nm
        lvl = CONFIG["partner_level"][r.country]
        return f"{name_of.get(r.nuts2, r.nuts2)} (non-metro)" if lvl <= 2 else f"{r.nuts3_name} (non-metro)"
    n3["candidate_name"] = n3.apply(cname, axis=1)
    n3["settlement_type"] = n3.metro_code.map(
        lambda m: "Capital metro" if m.endswith("MC") else ("Metro" if m else "Non-metro"))
    n3.to_csv(INTERIM / "geo_nuts3.csv", index=False)

    cand = (n3.groupby("candidate_id")
            .agg(candidate_name=("candidate_name", "first"), country=("country", "first"),
                 partner_region=("partner_region", "first"), partner_name=("partner_name", "first"),
                 partner_type=("partner_type", "first"), settlement_type=("settlement_type", "first"),
                 population=("population", "sum"), n_nuts3=("nuts3", "count"),
                 nuts3_list=("nuts3", lambda s: ";".join(s)))
            .reset_index())
    cand.to_csv(INTERIM / "geo_candidates.csv", index=False)
    (INTERIM / "eu_nuts3.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": feats}),
                                              encoding="utf-8")
    write_source("geography", name="NUTS 2021 regions, metropolitan-region typology and population",
                 publisher="Eurostat / GISCO",
                 url=f"{NUTS3_GEOJSON_URL.format(lvl=3)}; {NUTS_XLSX_URL}; Eurostat demo_r_pjanaggr3",
                 license="(c) EuroGeographics for the administrative boundaries; Eurostat data free re-use with attribution",
                 vintage=f"NUTS 2024; population 1 January {CONFIG['data_year']}", tag="P",
                 geography="NUTS3", method=__doc__.strip().split("\n\n")[1])
    log(f"NUTS3 regions: {len(n3)} in {n3.country.nunique()} countries; candidates: {len(cand)} "
        f"({(cand.settlement_type != 'Non-metro').sum()} metro, {(cand.settlement_type == 'Non-metro').sum()} non-metro); "
        f"metros split across partner regions: {int((split > 1).sum())}; missing population: {n3.population.isna().sum()}")
    print(cand.groupby("country").size().to_string())


if __name__ == "__main__":
    main()
