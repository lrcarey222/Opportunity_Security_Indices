"""OpenStreetMap industrial land and >= 220 kV grid for the pilot countries, from the Overture Maps extract.

source_ids: osm_industrial_land, osm_grid

download  Overture Maps' base theme (land_use and infrastructure types) is an OSM-derived GeoParquet
          that keeps the original OSM tags (source_tags). It is read anonymously from S3, only the row
          groups whose bounding-box statistics overlap a pilot country, keeping OSM landuse=industrial|
          port|brownfield and industrial=port (the US pilot's selectors), power=substation and
          power=line|cable with a voltage value >= 220 kV. One cached parquet per row group in
          data/raw/overture/. (The US pilot used the Overpass API; this machine is banned from
          overpass-api.de, and Overture is the bulk route.)
build     Land: polygons, classification (the US pilot's classify(), plus European names for mines,
          quarries and solar/wind parks), clusters of polygons whose edges are within ~150 m (the US
          pilot's cluster_state(), run per NUTS1 region), restricted-site screen (US list plus
          European military/research terms), NUTS3 of each cluster.
          Grid: substations with max voltage, line vertices resampled every 1 km.

Usage:  python scripts/fetch/osm_eu.py [--download-only|--build-only]
"""
from __future__ import annotations

import argparse
import concurrent.futures as cf
import json
import re
import sys
import threading
import time
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from eu_common import INTERIM, log, nuts3_of, raw_dir, write_source  # noqa: E402

import osm_industrial_land as US  # noqa: E402  (the US pilot's module: geometry, classify, cluster)
from _infra_helpers import resample  # noqa: E402
from grid_infrastructure import parse_kv  # noqa: E402

OVT_BUCKET = "overturemaps-us-west-2/release"
LAND_TAGS = {"industrial", "port", "brownfield"}
VINTAGE = None   # set from the Overture release


# ------------------------------------------------------------------------------------------- download
def country_boxes() -> list[tuple[float, float, float, float]]:
    """(xmin, xmax, ymin, ymax) per pilot country, from the NUTS3 frame geometry."""
    from shapely.geometry import shape
    gj = json.loads((INTERIM / "eu_nuts3.geojson").read_text(encoding="utf-8"))
    by = {}
    for f in gj["features"]:
        b = shape(f["geometry"]).bounds
        cc = f["properties"]["nuts3"][:2]
        o = by.get(cc, [180, -180, 90, -90])
        by[cc] = [min(o[0], b[0]), max(o[1], b[2]), min(o[2], b[1]), max(o[3], b[3])]
    return [tuple(v) for v in by.values()]


def _keep(cls: str, tags: dict) -> str | None:
    if tags.get("landuse") in LAND_TAGS or tags.get("industrial") == "port":
        return "land"
    p = tags.get("power")
    if p in ("substation", "line", "cable"):
        kvs = parse_kv(tags.get("voltage"))
        if kvs and max(kvs) >= 220:
            return "sub" if p == "substation" else "line"
    return None


def download() -> str:
    import pyarrow as pa
    import pyarrow.fs as pafs
    import pyarrow.parquet as pq
    s3 = pafs.S3FileSystem(anonymous=True, region="us-west-2")
    out_dir = raw_dir("overture")
    rel_file = out_dir / "_release.json"
    if rel_file.exists():
        rel = json.loads(rel_file.read_text(encoding="utf-8"))["release"]
    else:
        rel = sorted(f.path for f in s3.get_file_info(pafs.FileSelector(OVT_BUCKET)))[-1]
        rel_file.write_text(json.dumps({"release": rel}), encoding="utf-8")
    boxes = country_boxes()
    tasks = []
    for typ in ("land_use", "infrastructure"):
        files = [f.path for f in s3.get_file_info(pafs.FileSelector(f"{rel}/theme=base/type={typ}/"))
                 if f.path.endswith(".parquet")]
        with cf.ThreadPoolExecutor(16) as ex:
            metas = dict(zip(files, ex.map(lambda p: pq.ParquetFile(p, filesystem=s3).metadata, files)))
        for p, md in metas.items():
            cols = {md.schema.column(j).path: j for j in range(md.num_columns)}
            for i in range(md.num_row_groups):
                st = {k: md.row_group(i).column(cols[f"bbox.{k}"]).statistics for k in ("xmin", "xmax", "ymin", "ymax")}
                if any(st[k] is None or not st[k].has_min_max for k in st):
                    tasks.append((typ, p, i, metas[p]))
                    continue
                if any(st["xmin"].min <= b[1] and st["xmax"].max >= b[0] and st["ymin"].min <= b[3]
                       and st["ymax"].max >= b[2] for b in boxes):
                    tasks.append((typ, p, i, metas[p]))
    log(f"Overture {rel.split('/')[-1]}: {len(tasks)} row groups overlap the pilot countries")
    local = threading.local()

    def one(task):
        typ, p, i, md = task
        fp = out_dir / f"{typ}_{Path(p).stem[5:13]}_{i:04d}.parquet"
        if fp.exists():
            return 0
        cache = getattr(local, "pf", None)
        if cache is None:
            cache = local.pf = {}
        if p not in cache:
            cache[p] = pq.ParquetFile(p, filesystem=s3, metadata=md)
        for attempt in range(4):
            try:
                t = cache[p].read_row_group(i, columns=["id", "class", "source_tags", "geometry", "bbox"])
                break
            except Exception:  # noqa: BLE001
                if attempt == 3:
                    raise
                time.sleep(5 * (attempt + 1))
        cls = t.column("class").to_pylist()
        tags = t.column("source_tags").to_pylist()
        bb = t.column("bbox").to_pylist()
        keep, kinds, tj = [], [], []
        for k in range(t.num_rows):
            tg = dict(tags[k] or [])
            kind = _keep(cls[k], tg)
            if kind is None:
                continue
            cx, cy = (bb[k]["xmin"] + bb[k]["xmax"]) / 2, (bb[k]["ymin"] + bb[k]["ymax"]) / 2
            if not any(b[0] <= cx <= b[1] and b[2] <= cy <= b[3] for b in boxes):
                continue
            keep.append(k)
            kinds.append(kind)
            tj.append(json.dumps(tg, ensure_ascii=False))
        sub = t.take(pa.array(keep, pa.int64()))
        res = pa.table({"id": sub.column("id"), "kind": pa.array(kinds, pa.string()), "tags": pa.array(tj, pa.string()),
                        "geometry": sub.column("geometry")})
        pq.write_table(res, fp)
        return len(keep)

    n = 0
    with cf.ThreadPoolExecutor(24) as ex:
        futs = [ex.submit(one, t) for t in tasks]
        for k, fut in enumerate(cf.as_completed(futs)):
            n += fut.result()
            if k % 100 == 0:
                log(f"  {k}/{len(tasks)} row groups; kept {n:,} features so far")
    log(f"download done: {len(tasks)} row groups")
    return rel.split("/")[-1]


def features(kind: str):
    """(id, tags, shapely geometry) for cached Overture features of one kind (land|sub|line)."""
    import pyarrow.parquet as pq
    import shapely
    seen = set()
    for fp in sorted(raw_dir("overture").glob("*.parquet")):
        t = pq.read_table(fp)
        if not t.num_rows:
            continue
        ks = t.column("kind").to_pylist()
        idx = [i for i, k in enumerate(ks) if k == kind]
        if not idx:
            continue
        ids = t.column("id").to_pylist()
        tags = t.column("tags").to_pylist()
        geoms = shapely.from_wkb(t.column("geometry").to_pylist())
        for i in idx:
            if ids[i] in seen:
                continue
            seen.add(ids[i])
            yield ids[i], json.loads(tags[i]), geoms[i]


def release() -> str:
    f = raw_dir("overture") / "_release.json"
    return json.loads(f.read_text(encoding="utf-8"))["release"].split("/")[-1] if f.exists() else "unknown"


# ------------------------------------------------------------------------------------------- land
EU_EXTRACTIVE = re.compile(r"(tagebau|kiesgrube|kieswerk|sandgrube|steinbruch|bergwerk|zeche|carri[eè]re|cava\b|"
                           r"cantera|mina\b|kopalnia|ż[wv]irownia|gruva|t[aä]kt|lom\b|d[uů]l\b|halde|abraum)", re.I)
EU_SOLAR_WIND = re.compile(r"(solarpark|photovoltaik|pv-?anlage|freifl[aä]chen|windpark|parc (solaire|[ée]olien)|"
                           r"centrale (solaire|photovolta)|fotovoltai|impianto (fotovoltaico|eolico)|parque (solar|e[óo]lico)|"
                           r"planta (solar|fotovolt)|farma (fotowoltaiczna|wiatrowa|słoneczna)|zonnepark|windpark|"
                           r"solcellspark|vindpark|fotovoltaick|sol[aá]rn[ií] (park|elektr))", re.I)
EU_RESTRICTED = re.compile(r"(bundeswehr|kaserne|truppen[üu]bungsplatz|munitions?(depot|anstalt)|milit[aä]r|"
                           r"base a[ée]rienne|camp militaire|terrain militaire|caserma|aeronautica militare|"
                           r"poligono (militare|de tiro)|base a[ée]rea|cuartel|jednostka wojskowa|wojskow|"
                           r"f[öo]rsvarsmakten|regemente|kasárn|vojensk|defensie|kazerne|"
                           r"forschungszentrum|cea (cadarache|marcoule|saclay|valduc)|centre d'[ée]tudes|"
                           r"centrale nucl[ée]aire|kernkraftwerk|kerncentrale|elektrownia j[aą]drowa)", re.I)


def classify_eu(tags: dict) -> str | None:
    k = US.classify(tags)
    if k == "industrial":
        name = tags.get("name") or ""
        if EU_SOLAR_WIND.search(name):
            return "solar_wind"
        if EU_EXTRACTIVE.search(name) and "umspann" not in name.lower():
            return "extractive"
    return k


def land_polygons() -> pd.DataFrame:
    """Classified OSM land polygons (>= MIN_ACRES) with a NUTS3 code; also written, without geometry, to
    osm_industrial_land__polygons.csv so finer candidate geographies can re-aggregate them."""
    rows = []
    for oid, tags, g in features("land"):
        kind = classify_eu(tags)
        if kind is None or g is None or g.geom_type not in ("Polygon", "MultiPolygon"):
            continue
        if not g.is_valid:
            g = g.buffer(0)
        a = US._acres(g)
        if not np.isfinite(a) or a < US.MIN_ACRES:
            continue
        c = g.representative_point()
        rows.append({"osm_id": oid, "kind": kind, "name": tags.get("name"), "acres": a, "lat": c.y, "lon": c.x,
                     "geom": g})
    df = pd.DataFrame(rows)
    log(f"land polygons: {len(df)}; by kind {df.kind.value_counts().to_dict()}")
    df["nuts3"] = nuts3_of(df.lat.values, df.lon.values)
    df = df[df.nuts3.notna()].reset_index(drop=True)
    df["nuts1"] = df.nuts3.str[:3]
    df.drop(columns="geom").round({"acres": 2, "lat": 5, "lon": 5}).to_csv(
        INTERIM / "osm_industrial_land__polygons.csv", index=False)
    return df


def build_land() -> None:
    df = land_polygons()

    # NUTS3 totals (all kinds, so excluded land is visible)
    tot = df.pivot_table(index="nuts3", columns="kind", values="acres", aggfunc="sum").fillna(0)
    tot.columns = [f"osm_{c}_acres" for c in tot.columns]
    tot.reset_index().to_csv(INTERIM / "osm_industrial_land__nuts3.csv", index=False)

    use = df[df.kind.isin(["industrial", "port"])].reset_index(drop=True)
    clusters = []
    for n1, g in use.groupby("nuts1"):
        g = g.reset_index(drop=True)
        lab = US.cluster_state(g, "geom")
        g["cl"] = lab
        for k, m in g.groupby("cl"):
            m = m.sort_values("acres", ascending=False)
            named = m.name.dropna()
            named = named[named.str.strip() != ""]
            w = m.acres.values
            lat, lon = float(np.average(m.lat, weights=w)), float(np.average(m.lon, weights=w))
            clusters.append({"cluster_id": f"{n1}-{k}", "nuts1": n1, "acres": w.sum(),
                             "largest_parcel_acres": w[0], "n_polygons": len(m),
                             "port_acres": m.loc[m.kind == "port", "acres"].sum(),
                             "member_names": "; ".join(named.head(5)), "lat": lat, "lon": lon,
                             "largest_nuts3": m.nuts3.iloc[0]})
    cl = pd.DataFrame(clusters)
    n3 = nuts3_of(cl.lat.values, cl.lon.values)
    cl["nuts3"] = np.where(pd.isna(n3), cl.largest_nuts3, n3)

    # restricted-site screen (US terms + European terms), applied as in the US build_db
    from build_db import RESTRICTED_RE
    parts = cl.member_names.fillna("").apply(lambda s: [x.strip() for x in s.split(";") if x.strip()])
    hit = parts.apply(lambda xs: [bool(RESTRICTED_RE.search(x) or EU_RESTRICTED.search(x)) for x in xs])
    all_hit = hit.apply(lambda h: len(h) > 0 and all(h))
    first_hit = hit.apply(lambda h: len(h) > 0 and h[0]) & ~all_hit
    cl["gross_acres"] = cl.acres
    cl["excluded_acres"] = np.where(all_hit, cl.acres, np.where(first_hit, cl.largest_parcel_acres, 0.0))
    cl["acres"] = (cl.acres - cl.excluded_acres).clip(lower=0)
    cl["restricted_site_note"] = np.where(all_hit, "excluded: restricted military/research/nuclear site",
                                          np.where(first_hit, "largest parcel excluded (restricted site)", ""))
    log(f"clusters: {len(cl)}; restricted screen dropped {int(all_hit.sum())}, trimmed {int(first_hit.sum())}, "
        f"{cl.excluded_acres.sum():,.0f} ac removed")
    cl = cl[cl.acres >= US.POINT_MIN_ACRES].drop(columns="largest_nuts3")
    cl["equiv_radius_km"] = np.sqrt(cl.acres * 4046.86 / np.pi) / 1000
    cl.round(4).to_csv(INTERIM / "osm_industrial_land__clusters.csv", index=False)
    log(f"clusters >= {US.POINT_MIN_ACRES:.0f} ac: {len(cl)}; >= 100 ac: {(cl.acres >= 100).sum()}")
    write_source("osm_industrial_land", name="OpenStreetMap industrial, port and brownfield land use (via Overture Maps)",
                 publisher="OpenStreetMap contributors", url="https://docs.overturemaps.org/ (base theme, OSM source_tags)",
                 license="ODbL 1.0 (c) OpenStreetMap contributors (Overture Maps base theme, ODbL)", vintage=f"OSM via Overture Maps {release()}", tag="P",
                 geography="polygons -> clusters -> NUTS3", method=__doc__.strip().split("\n\n")[1],
                 limitations="Land use, not zoning or vacancy; mapping completeness varies by country and region. "
                             "Name-based extractive, solar/wind and restricted-site filters are keyword lists.")


# ------------------------------------------------------------------------------------------- grid
def build_grid() -> None:
    subs, verts = [], []
    for oid, t, g in features("sub"):
        kvs = parse_kv(t.get("voltage"))
        c = g.centroid if g.geom_type != "Point" else g
        subs.append({"osm_id": oid, "name": t.get("name", ""), "operator": t.get("operator", ""),
                     "max_kv": max(kvs), "lat": c.y, "lon": c.x})
    for oid, t, g in features("line"):
        kvs = parse_kv(t.get("voltage"))
        for part in getattr(g, "geoms", [g]):
            if part.geom_type != "LineString":
                continue
            for la, lo in resample(list(part.coords), step_km=1.0):
                verts.append({"line_id": oid, "max_kv": max(kvs), "power": t.get("power"), "lat": la, "lon": lo})
    s, v = pd.DataFrame(subs), pd.DataFrame(verts)
    s.to_csv(INTERIM / "osm_grid__substations.csv", index=False)
    v.round(5).to_csv(INTERIM / "osm_grid__line_vertices.csv", index=False)
    log(f"substations >= 220 kV: {(s.max_kv >= 220).sum()} (of {len(s)}); line vertices: {len(v)} "
        f"from {v.line_id.nunique()} lines")
    write_source("osm_grid", name="OpenStreetMap substations and transmission lines/cables >= 220 kV (via Overture Maps)",
                 publisher="OpenStreetMap contributors", url="https://docs.overturemaps.org/ (base theme, OSM source_tags)",
                 license="ODbL 1.0 (c) OpenStreetMap contributors (Overture Maps base theme, ODbL)", vintage=f"OSM via Overture Maps {release()}", tag="P",
                 geography="points", method="power=substation and power=line|cable with a voltage value >= 220 kV; line "
                                            "vertices every 1 km for distance queries.",
                 limitations="Proximity is not capacity. Voltage tags are near-complete for the European "
                             "transmission grid in OSM but not verified against ENTSO-E.")


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--download-only", action="store_true")
    ap.add_argument("--build-only", action="store_true")
    ap.add_argument("--polygons-only", action="store_true", help="only rewrite osm_industrial_land__polygons.csv")
    a = ap.parse_args()
    if a.polygons_only:
        land_polygons()
        return
    if not a.build_only:
        download()
    if not a.download_only:
        build_grid()
        build_land()


if __name__ == "__main__":
    main()
