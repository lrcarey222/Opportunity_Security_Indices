"""Write outputs/aiz_map.gpkg: the assessment as map layers for QGIS (or ArcGIS Pro), with default styles.

Layers (EPSG:4326):
  candidates             every candidate geography (dissolved counties, simplified ~300 m) with the Phase 3
                         comparison: tier, rank, Fit/Readiness totals, the ten ratings, archetype, constraints
  focal_zones            the top three industrial-land clusters of each shortlisted candidate
  industrial_clusters    all usable industrial-land clusters (>= 20 ac) with distances to power, rail and ports
  substations_ge230kv    substations at 230 kV and above (OSM), for context

Default styles are stored in the GeoPackage's `layer_styles` table, which QGIS applies when a layer is
added. Plain Python (sqlite3 + shapely); no GDAL needed. Run after assess.py:

    python scripts/export_gis.py
"""
from __future__ import annotations

import json
import sqlite3
import struct
import sys
from pathlib import Path
from xml.sax.saxutils import escape

import numpy as np
import pandas as pd
import shapely
from shapely.geometry import MultiPolygon, Polygon, shape

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import DB_PATH, INTERIM, OUTPUTS  # noqa: E402

GPKG = OUTPUTS / "aiz_map.gpkg"
SIMPLIFY_DEG = 0.003
LBL = {0: "Low", 1: "Moderate", 2: "High"}
DIM_COLS = {"fit_competitiveness": "r_competitiveness", "fit_decarbonization": "r_decarbonization",
            "fit_feasibility": "r_feasibility", "fit_catalytic": "r_catalytic", "fit_demonstration": "r_demonstration",
            "rdy_people": "r_people", "rdy_property": "r_property", "rdy_power": "r_power",
            "rdy_permitting": "r_permitting", "rdy_partner": "r_partner"}

# ----------------------------------------------------------------------------------- GeoPackage writer


def gpkg_blob(geom, srs_id: int = 4326) -> bytes:
    """GeoPackage geometry blob: 'GP' header (little-endian, xy envelope) + ISO WKB."""
    if geom is None or geom.is_empty:
        return None
    minx, miny, maxx, maxy = geom.bounds
    header = b"GP" + bytes([0, 0b00000011]) + struct.pack("<i", srs_id) + struct.pack("<4d", minx, maxx, miny, maxy)
    return header + shapely.to_wkb(geom, byte_order=1, flavor="iso")


SQLTYPE = {"i": "INTEGER", "u": "INTEGER", "b": "INTEGER", "f": "REAL"}


def init_gpkg(con: sqlite3.Connection) -> None:
    con.execute("PRAGMA application_id = 1196444487")  # 'GPKG'
    con.execute("PRAGMA user_version = 10300")
    con.executescript("""
    CREATE TABLE gpkg_spatial_ref_sys (srs_name TEXT NOT NULL, srs_id INTEGER PRIMARY KEY, organization TEXT NOT NULL,
      organization_coordsys_id INTEGER NOT NULL, definition TEXT NOT NULL, description TEXT);
    CREATE TABLE gpkg_contents (table_name TEXT NOT NULL PRIMARY KEY, data_type TEXT NOT NULL, identifier TEXT UNIQUE,
      description TEXT DEFAULT '', last_change DATETIME NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ','now')),
      min_x DOUBLE, min_y DOUBLE, max_x DOUBLE, max_y DOUBLE, srs_id INTEGER,
      CONSTRAINT fk_gc_r_srs_id FOREIGN KEY (srs_id) REFERENCES gpkg_spatial_ref_sys(srs_id));
    CREATE TABLE gpkg_geometry_columns (table_name TEXT NOT NULL, column_name TEXT NOT NULL,
      geometry_type_name TEXT NOT NULL, srs_id INTEGER NOT NULL, z TINYINT NOT NULL, m TINYINT NOT NULL,
      CONSTRAINT pk_geom_cols PRIMARY KEY (table_name, column_name),
      CONSTRAINT fk_gc_tn FOREIGN KEY (table_name) REFERENCES gpkg_contents(table_name),
      CONSTRAINT fk_gc_srs FOREIGN KEY (srs_id) REFERENCES gpkg_spatial_ref_sys (srs_id));
    """)
    wgs84 = ('GEOGCS["WGS 84",DATUM["WGS_1984",SPHEROID["WGS 84",6378137,298.257223563,AUTHORITY["EPSG","7030"]],'
             'AUTHORITY["EPSG","6326"]],PRIMEM["Greenwich",0,AUTHORITY["EPSG","8901"]],UNIT["degree",0.0174532925199433,'
             'AUTHORITY["EPSG","9122"]],AUTHORITY["EPSG","4326"]]')
    con.executemany("INSERT INTO gpkg_spatial_ref_sys VALUES (?,?,?,?,?,?)", [
        ("Undefined cartesian SRS", -1, "NONE", -1, "undefined", "undefined cartesian coordinate reference system"),
        ("Undefined geographic SRS", 0, "NONE", 0, "undefined", "undefined geographic coordinate reference system"),
        ("WGS 84 geodetic", 4326, "EPSG", 4326, wgs84, "longitude/latitude coordinates in decimal degrees on the WGS 84 spheroid"),
    ])


def write_layer(con, name: str, df: pd.DataFrame, geoms: list, geom_type: str, description: str) -> None:
    cols = [c for c in df.columns]
    defs = []
    for c in cols:
        kind = df[c].dtype.kind
        defs.append(f'"{c}" {SQLTYPE.get(kind, "TEXT")}')
    con.execute(f'CREATE TABLE "{name}" (fid INTEGER PRIMARY KEY AUTOINCREMENT, geom {geom_type}, {", ".join(defs)})')
    rows = []
    for g, rec in zip(geoms, df.itertuples(index=False)):
        vals = []
        for v in rec:
            if v is None or (isinstance(v, float) and np.isnan(v)) or v is pd.NA:
                vals.append(None)
            elif isinstance(v, (np.integer,)):
                vals.append(int(v))
            elif isinstance(v, (np.floating,)):
                vals.append(float(v))
            elif isinstance(v, (np.bool_, bool)):
                vals.append(int(v))
            else:
                vals.append(v)
        rows.append([gpkg_blob(g)] + vals)
    ph = ",".join("?" * (len(cols) + 1))
    con.executemany(f'INSERT INTO "{name}" (geom, {", ".join(chr(34) + c + chr(34) for c in cols)}) VALUES ({ph})', rows)
    b = np.array([g.bounds for g in geoms if g is not None and not g.is_empty])
    con.execute("INSERT INTO gpkg_contents (table_name, data_type, identifier, description, min_x, min_y, max_x, max_y, srs_id) "
                "VALUES (?,?,?,?,?,?,?,?,?)", (name, "features", name, description, b[:, 0].min(), b[:, 1].min(),
                                               b[:, 2].max(), b[:, 3].max(), 4326))
    con.execute("INSERT INTO gpkg_geometry_columns VALUES (?,?,?,?,0,0)", (name, "geom", geom_type, 4326))


# ----------------------------------------------------------------------------------- QGIS styles (QML)

def _symbol(kind: str, name: str, props: dict, layer_class: str) -> str:
    p = "".join(f'<prop k="{k}" v="{escape(str(v))}"/>' for k, v in props.items())
    return (f'<symbol type="{kind}" name="{name}" alpha="1" clip_to_extent="1" force_rhr="0">'
            f'<layer class="{layer_class}" enabled="1" locked="0" pass="0">{p}</layer></symbol>')


def fill(name, rgba, outline="110,110,110,255", width=0.1):
    return _symbol("fill", name, {"color": rgba, "outline_color": outline, "outline_style": "solid",
                                  "outline_width": width, "outline_width_unit": "MM", "style": "solid",
                                  "joinstyle": "bevel"}, "SimpleFill")


def marker(name, rgba, size, shape_="circle", outline="255,255,255,255", width=0.2):
    return _symbol("marker", name, {"color": rgba, "name": shape_, "outline_color": outline, "outline_style": "solid",
                                    "outline_width": width, "outline_width_unit": "MM", "size": size,
                                    "size_unit": "MM", "joinstyle": "bevel"}, "SimpleMarker")


def qml(renderer: str, map_tip: str = "", display_field: str = "") -> str:
    tip = f"<mapTip>{escape(map_tip)}</mapTip>" if map_tip else ""
    disp = f"<previewExpression>{escape(display_field)}</previewExpression>" if display_field else ""
    return ("<!DOCTYPE qgis PUBLIC 'http://mrcc.com/qgis.dtd' 'SYSTEM'>"
            f'<qgis version="3.34.0" styleCategories="AllStyleCategories">{renderer}{tip}{disp}'
            '<layerGeometryType>{}</layerGeometryType></qgis>')


def categorized(attr: str, cats: list[tuple[str, str, str]]) -> str:
    c = "".join(f'<category value="{escape(v)}" symbol="{i}" label="{escape(lbl)}" render="true"/>'
                for i, (v, lbl, _) in enumerate(cats))
    s = "".join(sym.replace('name="X"', f'name="{i}"') for i, (_, _, sym) in enumerate(cats))
    return (f'<renderer-v2 type="categorizedSymbol" attr="{attr}" symbollevels="0" enableorderby="0" forceraster="0">'
            f"<categories>{c}</categories><symbols>{s}</symbols></renderer-v2>")


def single(sym: str) -> str:
    sym = sym.replace('name="X"', 'name="0"')
    return ('<renderer-v2 type="singleSymbol" symbollevels="0" enableorderby="0" forceraster="0">'
            f"<symbols>{sym}</symbols></renderer-v2>")


def write_styles(con, styles: dict[str, tuple[str, int]]) -> None:
    con.execute("""CREATE TABLE layer_styles (id INTEGER PRIMARY KEY AUTOINCREMENT, f_table_catalog TEXT(256),
      f_table_schema TEXT(256), f_table_name TEXT(256), f_geometry_column TEXT(256), styleName TEXT(30),
      styleQML TEXT, styleSLD TEXT, useAsDefault BOOLEAN, description TEXT, owner TEXT(30), ui TEXT(30),
      update_time DATETIME DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ','now')))""")
    con.execute("INSERT INTO gpkg_contents (table_name, data_type, identifier, description) VALUES "
                "('layer_styles', 'attributes', 'layer_styles', 'QGIS default layer styles')")
    for table, (doc, gtype) in styles.items():
        con.execute("INSERT INTO layer_styles (f_table_catalog, f_table_schema, f_table_name, f_geometry_column, "
                    "styleName, styleQML, styleSLD, useAsDefault, description, owner, ui) VALUES "
                    "('', '', ?, 'geom', ?, ?, '', 1, 'AIZ pilot default style', '', '')",
                    (table, table, doc.replace("<layerGeometryType>{}</layerGeometryType>",
                                               f"<layerGeometryType>{gtype}</layerGeometryType>")))


# ----------------------------------------------------------------------------------- data

def main() -> None:
    db = sqlite3.connect(DB_PATH)
    comp = pd.read_sql("select * from candidate_comparison", db)
    scr = pd.read_sql("select candidate_id, screening_rationale from phase1_screening", db)
    geo = pd.read_sql("select county_fips, candidate_id from geo_county", db)
    zf = pd.read_sql("select * from zone_focus", db)
    zones = pd.read_sql("select * from industrial_zone", db)
    rat = pd.read_sql("select candidate_id, basis from rating", db)
    subs = pd.read_sql("select name, lat, lon, county_fips, candidate_id, attrs from asset_point "
                       "where layer = 'substation'", db)
    num = ["acres", "gross_acres", "largest_parcel_acres", "lat", "lon", "mi_hv_230", "mi_substation_ge115kv",
           "mi_substation_ge345kv", "mi_txline_ge345kv", "mi_rail_mainline", "mi_port", "zone_rank", "eligible_phase1"]
    for d in (zf, zones):
        for col in num:
            if col in d:
                d[col] = pd.to_numeric(d[col], errors="coerce")

    # candidate polygons: dissolve counties
    gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
    cshape = {f["properties"]["county_fips"]: shape(f["geometry"]) for f in gj["features"]}
    poly = {}
    for cid, g in geo.groupby("candidate_id"):
        parts = [cshape[f] for f in g.county_fips if f in cshape]
        u = shapely.union_all(parts).simplify(SIMPLIFY_DEG, preserve_topology=True)
        if isinstance(u, Polygon):
            u = MultiPolygon([u])
        elif not isinstance(u, MultiPolygon):
            u = MultiPolygon([p for p in getattr(u, "geoms", []) if isinstance(p, Polygon)])
        poly[cid] = u

    researched = set(rat[rat.basis.str.contains("research", na=False)].candidate_id)
    c = comp.merge(scr, on="candidate_id", how="left")
    out = pd.DataFrame({
        "candidate_id": c.candidate_id, "candidate_name": c.candidate_name, "state": c.state,
        "settlement_type": c.settlement_type, "population": pd.to_numeric(c.population).astype("int64"),
        "priority_tier": c.priority_tier, "rank_overall": c.rank_overall.astype("int64"),
        "rank_in_tier": c.rank_in_tier.astype("int64"), "shortlisted": c.shortlisted.astype("int64"),
        "overall_fit": c.overall_fit, "fit_total": c.fit_total.astype("int64"),
        "overall_readiness": c.overall_readiness, "readiness_total": c.readiness_total.astype("int64"),
        "overall_confidence": c.overall_confidence, "archetype": c.archetype,
        "weakest_readiness": c.binding_constraint})
    for d, col in DIM_COLS.items():
        out[col] = c[d].map(lambda v: LBL.get(int(v)) if pd.notna(v) else None)
    out["researched"] = c.candidate_id.isin(researched).astype("int64")
    tier1 = (c.priority_tier == "Tier 1") | c.candidate_id.isin(researched)
    out["profile"] = np.where(tier1, "profiles/" + c.candidate_id + ".md", "")
    out["screening_rationale"] = c.screening_rationale
    # draw order: not shortlisted first, Tier 1 last (on top)
    order = {"Not shortlisted": 0, "Tier 3": 1, "Tier 2": 2, "Tier 1": 3}
    out = out.assign(_o=out.priority_tier.map(order)).sort_values(["_o", "rank_overall"]).drop(columns="_o")
    out = out[out.candidate_id.isin(poly)]
    cand_geoms = [poly[i] for i in out.candidate_id]

    # focal zones
    names = comp.set_index("candidate_id")
    fz = pd.DataFrame({
        "zone_id": zf.zone_id, "candidate_id": zf.candidate_id,
        "candidate_name": zf.candidate_id.map(names.candidate_name),
        "priority_tier": zf.candidate_id.map(names.priority_tier), "zone_rank": zf.zone_rank.astype("int64"),
        "near_place": zf.nearest_place, "named_sites": zf.member_names, "usable_acres": zf.acres.round(0),
        "largest_parcel_acres": zf.largest_parcel_acres.round(0), "mi_to_230kv": zf.mi_hv_230.round(2),
        "mi_to_substation_115kv": zf.mi_substation_ge115kv.round(2), "mi_to_rail_mainline": zf.mi_rail_mainline.round(2),
        "mi_to_port": zf.mi_port.round(1)})
    fz_geoms = [shapely.Point(x, y) for x, y in zip(zf.lon, zf.lat)]

    # all clusters
    iz = pd.DataFrame({
        "zone_id": zones.zone_id, "candidate_id": zones.candidate_id, "county_fips": zones.county_fips,
        "near_place": zones.nearest_place, "named_sites": zones.member_names, "usable_acres": zones.acres.round(0),
        "gross_acres": zones.gross_acres.round(0), "restricted_site_note": zones.restricted_site_note,
        "mi_to_230kv": zones.mi_hv_230.round(2), "mi_to_345kv": np.fmin(zones.mi_substation_ge345kv,
                                                                        zones.mi_txline_ge345kv).round(2),
        "mi_to_substation_115kv": zones.mi_substation_ge115kv.round(2),
        "mi_to_rail_mainline": zones.mi_rail_mainline.round(2), "mi_to_port": zones.mi_port.round(1),
        "eligible_phase1": zones.eligible_phase1.astype("int64")})
    iz_geoms = [shapely.Point(x, y) for x, y in zip(zones.lon, zones.lat)]

    # substations >= 230 kV
    a = subs["attrs"].apply(lambda s: json.loads(s) if isinstance(s, str) else {})
    subs["lat"], subs["lon"] = pd.to_numeric(subs.lat, errors="coerce"), pd.to_numeric(subs.lon, errors="coerce")
    subs["max_kv"] = pd.to_numeric(a.apply(lambda d: d.get("max_kv")), errors="coerce")
    subs["operator"] = a.apply(lambda d: d.get("operator"))
    subs = subs[subs.max_kv >= 230].dropna(subset=["lat", "lon"])
    sb = pd.DataFrame({"name": subs.name, "operator": subs.operator, "max_kv": subs.max_kv,
                       "county_fips": subs.county_fips, "candidate_id": subs.candidate_id})
    sb_geoms = [shapely.Point(x, y) for x, y in zip(subs.lon, subs.lat)]

    # ------------------------------------------------------------------ write
    if GPKG.exists():
        GPKG.unlink()
    con = sqlite3.connect(GPKG)
    init_gpkg(con)
    write_layer(con, "candidates", out, cand_geoms, "MULTIPOLYGON",
                "AIZ candidate geographies with Phase 3 comparison, priority tier and the ten ratings")
    write_layer(con, "focal_zones", fz, fz_geoms, "POINT", "Top three industrial-land clusters per shortlisted candidate")
    write_layer(con, "industrial_clusters", iz, iz_geoms, "POINT",
                "Usable industrial-land clusters (OSM, >= 20 ac) with distances to power, rail and ports")
    write_layer(con, "substations_ge230kv", sb, sb_geoms, "POINT", "Substations >= 230 kV (OpenStreetMap)")

    n1 = int((out.priority_tier == "Tier 1").sum())
    n2 = int((out.priority_tier == "Tier 2").sum())
    n3 = int((out.priority_tier == "Tier 3").sum())
    nn = int((out.priority_tier == "Not shortlisted").sum())
    cand_style = categorized("priority_tier", [
        ("Tier 1", f"Tier 1 – Priority pilot candidates ({n1})", fill("X", "26,152,80,230", "40,40,40,255", 0.2)),
        ("Tier 2", f"Tier 2 – Emerging opportunities ({n2})", fill("X", "254,204,92,220")),
        ("Tier 3", f"Tier 3 – Long-term / lower priority ({n3})", fill("X", "244,145,96,200")),
        ("Not shortlisted", f"Not shortlisted ({nn})", fill("X", "225,225,225,110", "190,190,190,255", 0.05)),
    ])
    tip = ('<b>[% "candidate_name" %]</b><br>[% "priority_tier" %] · rank [% "rank_overall" %]<br>'
           'Fit [% "overall_fit" %] ([% "fit_total" %]/10) · Readiness [% "overall_readiness" %] '
           '([% "readiness_total" %]/10)<br>Archetype: [% "archetype" %]<br>Weakest: [% "weakest_readiness" %]')
    write_styles(con, {
        "candidates": (qml(cand_style, tip, '"candidate_name"'), 2),
        "focal_zones": (qml(single(marker("X", "31,73,155,255", 2.6, "star", "255,255,255,255", 0.3)),
                            '<b>[% "near_place" %]</b> · [% "usable_acres" %] ac<br>[% "named_sites" %]<br>'
                            '[% "mi_to_230kv" %] mi to 230 kV · [% "mi_to_rail_mainline" %] mi to rail',
                            '"near_place"'), 0),
        "industrial_clusters": (qml(single(marker("X", "90,90,90,170", 1.0, "circle", "0,0,0,0", 0)),
                                    '[% "near_place" %] · [% "usable_acres" %] ac', '"near_place"'), 0),
        "substations_ge230kv": (qml(single(marker("X", "176,48,96,220", 1.2, "square", "0,0,0,0", 0)),
                                    '[% "name" %] · [% "max_kv" %] kV', '"name"'), 0),
    })
    con.commit()
    con.close()
    print(f"wrote {GPKG}: candidates {len(out)}, focal_zones {len(fz)}, industrial_clusters {len(iz)}, "
          f"substations_ge230kv {len(sb)}; {GPKG.stat().st_size / 1e6:.1f} MB")


if __name__ == "__main__":
    main()
