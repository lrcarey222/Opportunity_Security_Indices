"""Census AIANNH cartographic boundaries x county polygons -> tribal land shares.

Metrics (all 3,144 counties; 0 = no overlap):
  permit_tribal_land_share   share of county area inside federally recognised American Indian reservations
                             and off-reservation trust land (MTFCC G2100, AIANNHCE < 9000)
  permit_tribal_areas_n      number of distinct federal reservation / trust-land areas overlapping the county
                             by >= 0.5 km2 (each is a sovereign government to consult/partner with)
  permit_tribal_otsa_share   share of county area inside Oklahoma Tribal Statistical Areas (MTFCC G2140); after
                             McGirt v. Oklahoma (2020) several of these Five Tribes reservations are recognised as
                             Indian country, so this is context for Oklahoma counties
State reservations (AIANNHCE 9000-9499), Hawaiian Home Lands, ANVSAs, SDTSAs and TDSAs are excluded.
"""
from __future__ import annotations

import json
import sys
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
import requests
import shapefile
from shapely import get_coordinates, set_coordinates
from shapely.geometry import shape
from shapely.strtree import STRtree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import INTERIM, counties, raw_dir, to_xy_km, write_county_metrics, write_evidence, write_source  # noqa: E402

SID = "tribal_lands"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
URL = "https://www2.census.gov/geo/tiger/GENZ2023/shp/cb_2023_us_aiannh_500k.zip"

EVIDENCE = [  # geo_id, dimension_id, finding, direction, source_name, source_url, source_date
    ("US", "rdy_permitting",
     "NHPA Section 106: the federal agency must consult any Indian tribe that attaches religious and cultural "
     "significance to historic properties affected by an undertaking, and this applies regardless of the location of "
     "the historic property - so federally permitted or funded AIZ projects (e.g. Clean Water Act 404 permits, federal "
     "grants) trigger tribal consultation even off reservation land", "0",
     "36 CFR 800.2(c)(2)(ii) (Cornell LII)", "https://www.law.cornell.edu/cfr/text/36/800.2", "current CFR"),
    ("US", "rdy_permitting",
     "Air permits on reservations: the Federal Indian Country Minor NSR program (40 CFR 49.151-165) applies in all "
     "Indian reservation lands where no EPA-approved program is in place, so state air permits do not govern new "
     "industrial sources there; sources register with the EPA/tribal reviewing authority", "0",
     "40 CFR 49.151 (Cornell LII)", "https://www.law.cornell.edu/cfr/text/40/49.151", "current CFR"),
    ("US", "rdy_partner",
     "ACHP recognises the government-to-government relationship with federally recognised tribes and advises that "
     "early consultation and coordination with tribes, ideally at the pre-application stage, can be beneficial - "
     "tribes are partners to engage early, not only a late permitting step", "0",
     "Advisory Council on Historic Preservation, Indian Tribes and Native Hawaiians",
     "https://www.achp.gov/indian-tribes-and-native-hawaiians", "accessed 2026-11-13"),
]


def area_km2(geom) -> float:
    if geom.is_empty:
        return 0.0
    c = geom.centroid
    xy = to_xy_km(get_coordinates(geom)[:, 1], get_coordinates(geom)[:, 0], c.y, c.x)
    return float(set_coordinates(geom, xy).area)


def main() -> None:
    rd = raw_dir(SID)
    zp = rd / "cb_2023_us_aiannh_500k.zip"
    if not zp.exists():
        r = requests.get(URL, headers=UA, timeout=300)
        r.raise_for_status()
        zp.write_bytes(r.content)
    shp_dir = rd / "shp"
    if not (shp_dir / "cb_2023_us_aiannh_500k.shp").exists():
        zipfile.ZipFile(zp).extractall(shp_dir)
    rdr = shapefile.Reader(str(shp_dir / "cb_2023_us_aiannh_500k.shp"))
    areas = []
    for sr in rdr.iterShapeRecords():
        rec = sr.record.as_dict()
        code = int(rec["AIANNHCE"])
        if rec["MTFCC"] == "G2100" and code < 9000:
            kind = "federal"
        elif rec["MTFCC"] == "G2140":
            kind = "otsa"
        else:
            continue
        g = shape(sr.shape.__geo_interface__)
        if not g.is_valid:
            g = g.buffer(0)
        areas.append({"kind": kind, "geoid": rec["GEOID"], "name": rec["NAMELSAD"], "geom": g})
    print("areas kept:", pd.Series([a["kind"] for a in areas]).value_counts().to_dict())

    gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
    cgeo = {f["properties"]["county_fips"]: shape(f["geometry"]) for f in gj["features"]}
    fips = list(cgeo)
    geoms = [g if g.is_valid else g.buffer(0) for g in cgeo.values()]
    tree = STRtree(geoms)
    carea = {f: area_km2(g) for f, g in zip(fips, geoms)}

    rows = []
    for a in areas:
        for i in tree.query(a["geom"], predicate="intersects"):
            inter = geoms[i].intersection(a["geom"])
            ak = area_km2(inter)
            if ak > 0:
                rows.append({"county_fips": fips[i], "kind": a["kind"], "geoid": a["geoid"], "name": a["name"], "km2": ak})
    ov = pd.DataFrame(rows)
    ov.to_csv(rd / "county_aiannh_overlaps.csv", index=False)

    cf = counties()
    d = cf[["county_fips"]].copy()
    d["carea"] = d.county_fips.map(carea)
    fed = ov[ov.kind == "federal"]
    d["fed_km2"] = d.county_fips.map(fed.groupby("county_fips").km2.sum()).fillna(0)
    d["otsa_km2"] = d.county_fips.map(ov[ov.kind == "otsa"].groupby("county_fips").km2.sum()).fillna(0)
    big = fed[fed.km2 >= 0.5]
    d["n_areas"] = d.county_fips.map(big.groupby("county_fips").geoid.nunique()).fillna(0).astype(int)
    names = big.sort_values("km2", ascending=False).groupby("county_fips").name.apply(lambda s: "; ".join(s.head(4)))
    d["names"] = d.county_fips.map(names).fillna("")
    d["fed_share"] = (d.fed_km2 / d.carea).clip(upper=1).round(4)
    d["otsa_share"] = (d.otsa_km2 / d.carea).clip(upper=1).round(4)

    vint = "Census AIANNH 2023 cartographic boundaries (1:500k)"
    out = pd.concat([
        d.assign(metric_id="permit_tribal_land_share", value=d.fed_share, unit="share of county area",
                 notes=np.where(d.fed_km2 > 0, d.fed_km2.round(1).astype(str) + " km2 of " + d.carea.round(0).astype(int).astype(str)
                                + " km2; " + d.names, "")),
        d.assign(metric_id="permit_tribal_areas_n", value=d.n_areas, unit="count of reservation/trust areas",
                 notes=d.names),
        d.assign(metric_id="permit_tribal_otsa_share", value=d.otsa_share, unit="share of county area",
                 notes=np.where(d.otsa_km2 > 0, "Oklahoma Tribal Statistical Area overlap", "")),
    ])
    out["vintage"], out["tag"] = vint, "P"
    write_county_metrics(SID, out[["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"]])
    print("counties with federal tribal land:", (d.fed_km2 > 0).sum(), "| share>=10%:", (d.fed_share >= 0.1).sum(),
          "| share>=50%:", (d.fed_share >= 0.5).sum(), "| OTSA counties:", (d.otsa_km2 > 0).sum())
    print(d.sort_values("fed_share", ascending=False).head(12)[["county_fips", "fed_share", "n_areas", "names"]].to_string())

    if EVIDENCE:
        write_evidence(SID, pd.DataFrame(EVIDENCE, columns=["geo_id", "dimension_id", "finding", "direction",
                                                            "source_name", "source_url", "source_date"]))

    write_source(
        SID, name="American Indian / Alaska Native / Native Hawaiian Areas (AIANNH), cartographic boundary file",
        publisher="US Census Bureau (boundaries reported by BIA and tribes via BAS)", url=URL,
        license="US government public domain", vintage=vint, tag="P", geography="polygon -> county",
        method=("Federal reservations and off-reservation trust lands (MTFCC G2100, code < 9000) and Oklahoma "
                "Tribal Statistical Areas (G2140) intersected with county polygons (us_counties.geojson) in "
                "shapely; areas in a local equirectangular projection (common.to_xy_km) around each piece. "
                "Share = overlap / county polygon area (polygons are 1:500k generalised and include some inland "
                "water). Areas counted only if overlap >= 0.5 km2."),
        limitations=("Boundaries are Census statistical depictions, not legal surveys; trust parcels are "
                     "generalised and small allotments may be missed. Share of county area is not share of "
                     "developable land and does not identify land status checkerboarding inside reservations "
                     "(fee vs trust), which governs which government permits. Alaska Native lands (ANCSA "
                     "corporation lands, ANVSAs) and state-recognised reservations are excluded; Hawaiian Home "
                     "Lands excluded. Tribal interests extend beyond reservation boundaries (ceded territories, "
                     "treaty rights, sacred sites) and are not captured — consultation needs stakeholder (S) "
                     "engagement."))


if __name__ == "__main__":
    main()
