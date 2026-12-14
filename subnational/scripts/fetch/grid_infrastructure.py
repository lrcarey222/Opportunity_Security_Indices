"""grid_infrastructure: substations (OpenStreetMap) and high-voltage transmission lines (EIA U.S. Energy
Atlas, HIFLD-derived) for every county in the 50 states + DC.

Outputs (data/interim/):
  grid_infrastructure__county_metrics.csv  power_* metrics, all counties (0 where none)
  grid_infrastructure__points.csv          layers 'substation' and 'tx_vertex' (~2 km along >=230 kV lines)
  grid_infrastructure__source.json

Usage:
  python scripts/fetch/grid_infrastructure.py                 # download (cached) + build
  python scripts/fetch/grid_infrastructure.py --download-subs W N   # worker W of N for OSM downloads
  python scripts/fetch/grid_infrastructure.py --download-tx         # transmission lines only
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import counties, raw_dir, to_ecef_km, write_county_metrics, write_points, write_source  # noqa: E402
from _infra_helpers import (OVERPASS, STATES, arcgis_layer, counties_of, log, overpass_state,  # noqa: E402
                            resample, seg_table)

SOURCE_ID = "grid_infrastructure"
RAW = raw_dir(SOURCE_ID)
SUB_DIR = RAW / "osm_substations"
TX_DIR = RAW / "eia_atlas_tx_lines"
TX_BASE = ("https://services2.arcgis.com/FiaPA4ga0iQKduv3/arcgis/rest/services/"
           "US_Electric_Power_Transmission_Lines/FeatureServer/0")
TX_PAGE = "https://atlas.eia.gov/datasets/electric-power-transmission-lines"
SUB_BODY = 'nwr["power"="substation"](area.a);'
TX_FIELDS = "OBJECTID_1,ID,TYPE,STATUS,OWNER,VOLTAGE,VOLT_CLASS,INFERRED,SUB_1,SUB_2,SOURCEDATE,VAL_DATE"
STEP_KM = 2.0
SNAP_KM = 0.75          # OSM substation <-> transmission-line endpoint match radius for inferred voltage
STD_KV = {34.5, 46, 69, 115, 138, 161, 230, 287, 345, 500, 765}


# ------------------------------------------------------------------------------------------ download
def download_substations(worker=0, nworkers=1):
    for st in STATES[worker::nworkers]:
        overpass_state(st, SUB_BODY, SUB_DIR, first_endpoint=worker % len(OVERPASS))


def download_tx():
    return arcgis_layer(TX_BASE, TX_DIR, out_fields=TX_FIELDS, oid="OBJECTID_1")


OVT_BUCKET = "overturemaps-us-west-2/release/"
OVT_DIR = RAW / "overture_substations"
US_ENV = (-180.0, -64.0, 17.5, 72.0)  # xmin, xmax, ymin, ymax (50 states incl. AK/HI; Aleutians west of 180 skipped)


def download_overture_substations():
    """Fallback bulk OSM source when the public Overpass servers are overloaded: the Overture Maps
    'base/infrastructure' GeoParquet (an OSM-derived extract that keeps the original OSM tags in
    source_tags), read anonymously from S3 with row-group pruning on the bbox statistics. Keeps
    class == 'substation' rows inside the US envelope; one cached parquet per source file."""
    import concurrent.futures as cf

    import pyarrow as pa
    import pyarrow.compute as pc
    import pyarrow.fs as pafs
    import pyarrow.parquet as pq

    OVT_DIR.mkdir(parents=True, exist_ok=True)
    s3 = pafs.S3FileSystem(anonymous=True, region="us-west-2")
    rel = sorted(f.path for f in s3.get_file_info(pafs.FileSelector(OVT_BUCKET)))[-1]
    files = [f.path for f in s3.get_file_info(pafs.FileSelector(rel + "/theme=base/type=infrastructure/"))
             if f.path.endswith(".parquet")]
    (OVT_DIR / "_release.json").write_text(json.dumps({"release": rel, "files": files}), encoding="utf-8")
    log(f"Overture release {rel}: {len(files)} infrastructure files")

    import threading

    out = OVT_DIR / "us_substations.parquet"
    if out.exists():
        return
    # Row groups are not spatially tight (bbox statistics prune almost nothing), and reads are
    # latency-bound, so fan out across (file, row group) with many threads.
    with cf.ThreadPoolExecutor(16) as ex:
        metas = dict(zip(files, ex.map(lambda p: pq.ParquetFile(p, filesystem=s3).metadata, files)))
    tasks = []
    for p, md in metas.items():
        cols = {md.schema.column(j).path: j for j in range(md.num_columns)}
        for i in range(md.num_row_groups):
            st = {k: md.row_group(i).column(cols[f"bbox.{k}"]).statistics for k in ("xmin", "xmax", "ymin", "ymax")}
            if all(s is not None and s.has_min_max for s in st.values()) and (
                    st["xmax"].max < US_ENV[0] or st["xmin"].min > US_ENV[1] or st["ymax"].max < US_ENV[2]
                    or st["ymin"].min > US_ENV[3]):
                continue
            tasks.append((p, i))
    log(f"  {len(tasks)} row groups to scan")
    local = threading.local()

    rg_dir = OVT_DIR / "rg_cache"
    rg_dir.mkdir(exist_ok=True)

    def one(task):
        p, i = task
        cf_path = rg_dir / f"{Path(p).stem[:40]}_{i:04d}.parquet"
        if cf_path.exists():
            return pq.read_table(cf_path)
        cache = getattr(local, "pf", None)
        if cache is None:
            cache = local.pf = {}
        if p not in cache:
            cache[p] = pq.ParquetFile(p, filesystem=s3, metadata=metas[p])
        for attempt in range(3):
            try:
                t = cache[p].read_row_group(i, columns=["class", "subtype", "names", "source_tags", "bbox"])
                break
            except Exception:  # noqa: BLE001
                if attempt == 2:
                    raise
        cx = pc.divide(pc.add(pc.struct_field(t["bbox"], "xmin"), pc.struct_field(t["bbox"], "xmax")), 2)
        cy = pc.divide(pc.add(pc.struct_field(t["bbox"], "ymin"), pc.struct_field(t["bbox"], "ymax")), 2)
        mask = pc.and_(pc.equal(t["class"], "substation"),
                       pc.and_(pc.and_(pc.greater_equal(cx, US_ENV[0]), pc.less_equal(cx, US_ENV[1])),
                               pc.and_(pc.greater_equal(cy, US_ENV[2]), pc.less_equal(cy, US_ENV[3]))))
        t = t.filter(mask)
        ids = pa.array([f"{Path(p).stem[5:13]}_{i}_{k}" for k in range(t.num_rows)], pa.string())
        res = pa.table({"id": ids, "subtype": t["subtype"], "name": pc.struct_field(t["names"], "primary"),
                         "source_tags": t["source_tags"],
                         "lon": pc.divide(pc.add(pc.struct_field(t["bbox"], "xmin"), pc.struct_field(t["bbox"], "xmax")), 2),
                         "lat": pc.divide(pc.add(pc.struct_field(t["bbox"], "ymin"), pc.struct_field(t["bbox"], "ymax")), 2)})
        pq.write_table(res, cf_path)
        return res

    tabs = []
    with cf.ThreadPoolExecutor(32) as ex:
        for k, fut in enumerate(cf.as_completed([ex.submit(one, t) for t in tasks])):
            tabs.append(fut.result())
            if k % 50 == 0:
                log(f"  scanned {k}/{len(tasks)}; substations so far {sum(x.num_rows for x in tabs)}")
    res = pa.concat_tables(tabs)
    pq.write_table(res, out)
    log(f"Overture US substations: {res.num_rows}")


# ------------------------------------------------------------------------------------------ parsing
_NUM = re.compile(r"(\d+(?:[.,]\d+)?)\s*(k?v)?", re.I)


def parse_kv(v):
    """OSM voltage tag -> list of kV values. '230000;115000' -> [230, 115]; '500 kV' -> [500].
    Unit-less values >= 1000 are volts; unit-less values < 1000 are kV only if they are a standard
    US transmission/sub-transmission voltage or < 100 (e.g. 12.47, 34.5); otherwise (240, 480, 600)
    they are taken as volts and dropped as low-voltage."""
    if v is None or (isinstance(v, float) and np.isnan(v)):
        return []
    out = []
    for part in re.split(r"[;,/]| and ", str(v)):
        m = _NUM.search(part.strip())
        if not m:
            continue
        x = float(m.group(1).replace(",", "."))
        unit = (m.group(2) or "").lower()
        if unit == "kv":
            kv = x
        elif x >= 1000:
            kv = x / 1000.0
        elif x in STD_KV or x < 100:
            kv = x
        else:
            kv = x / 1000.0
        if 0 < kv <= 1200:
            out.append(kv)
    return out


def _sub_row(oid, lat, lon, t, name=None):
    kvs = parse_kv(t.get("voltage"))
    return {"osm_id": oid, "lat": lat, "lon": lon, "name": name or t.get("name", "") or "",
            "operator": t.get("operator", ""), "substation_type": t.get("substation", ""),
            "voltage_tag": t.get("voltage", ""),
            "osm_max_kv": max(kvs) if kvs else np.nan, "osm_min_kv": min(kvs) if kvs else np.nan}


def load_substations() -> tuple[pd.DataFrame, str]:
    """Substations from the Overture extract of OSM if present (complete national pull), otherwise
    from the per-state Overpass JSON files. Returns (frame, provenance)."""
    ovt = OVT_DIR / "us_substations.parquet"
    if ovt.exists():
        import pyarrow.parquet as pq

        t = pq.read_table(ovt).to_pylist()
        rel = json.loads((OVT_DIR / "_release.json").read_text(encoding="utf-8"))["release"].split("/")[-1]
        rows = [_sub_row("ovt_" + r["id"], r["lat"], r["lon"], dict(r["source_tags"] or []), r["name"]) for r in t]
        df = pd.DataFrame(rows).drop_duplicates("osm_id")
        prov = f"OpenStreetMap via Overture Maps base/infrastructure release {rel} (class=substation)"
    else:
        df, prov = _load_overpass(), "OpenStreetMap via Overpass API (per-state queries)"
    xyz = to_ecef_km(df["lat"], df["lon"])
    pairs = cKDTree(xyz).query_pairs(0.3, output_type="ndarray")
    drop = set()
    nm = df["name"].fillna("").str.strip().str.lower().to_numpy()
    typ = df["osm_id"].str[0].to_numpy()
    for i, j in pairs:
        if nm[i] and nm[i] == nm[j]:
            # keep the area (way/relation) over the node; otherwise the first
            k = j if (typ[j] == "n" and typ[i] != "n") or typ[i] == typ[j] else i
            drop.add(k)
    log(f"substations ({prov}): {len(df)} elements, {len(drop)} same-name duplicates within 300 m dropped")
    return df.drop(df.index[list(drop)]).reset_index(drop=True), prov


def _load_overpass() -> pd.DataFrame:
    rows = []
    for st in STATES:
        p = SUB_DIR / f"{st}.json"
        if not p.exists():
            log(f"missing OSM substations for {st}")
            continue
        for e in json.loads(p.read_text(encoding="utf-8"))["elements"]:
            t = e.get("tags", {})
            if e["type"] == "node":
                lat, lon = e.get("lat"), e.get("lon")
            else:
                c = e.get("center") or {}
                lat, lon = c.get("lat"), c.get("lon")
            if lat is None:
                continue
            rows.append(_sub_row(f"{e['type'][0]}{e['id']}", lat, lon, t))
    return pd.DataFrame(rows).drop_duplicates("osm_id")  # border elements appear in two state areas


def load_tx() -> pd.DataFrame:
    feats = download_tx()
    recs = []
    for k, f in enumerate(feats):
        a = f["attributes"]
        paths = (f.get("geometry") or {}).get("paths") or []
        recs.append({**a, "fid": k, "gpaths": paths})
    return pd.DataFrame(recs)


# ------------------------------------------------------------------------------------------ build
def build():
    cty = counties()
    allf = cty["county_fips"].tolist()

    # ---------------- transmission lines
    tx = load_tx()
    log(f"transmission features: {len(tx)}")
    log(tx["STATUS"].value_counts(dropna=False).to_dict())
    log(tx["TYPE"].value_counts(dropna=False).to_dict())
    tx["kv"] = pd.to_numeric(tx["VOLTAGE"], errors="coerce")
    tx.loc[tx["kv"] <= 0, "kv"] = np.nan
    # VOLTAGE missing but VOLT_CLASS known: use the class floor (conservative)
    cls_floor = {"100-161": 100, "220-287": 220, "345": 345, "500": 500, "735 AND ABOVE": 735}
    fill = tx["kv"].isna() & tx["VOLT_CLASS"].isin(list(cls_floor))
    tx.loc[fill, "kv"] = tx.loc[fill, "VOLT_CLASS"].map(cls_floor)
    tx["kv_from_class"] = fill
    log(f"kv filled from VOLT_CLASS floor for {int(fill.sum())} lines")
    is_dc = tx["VOLT_CLASS"].astype(str).str.upper().eq("DC") | tx["TYPE"].astype(str).str.upper().str.contains("DC")
    status = tx["STATUS"].astype(str).str.upper()
    active = ~status.str.contains("PROPOSED|UNDER CONST|INACTIVE|RETIRED|DECOMMISSION|ABANDON")
    tx["use"] = active & ~is_dc
    log(f"lines kept (in service / status n.a., AC): {int(tx['use'].sum())}; DC dropped {int(is_dc.sum())}; "
        f"non-active dropped {int((~active).sum())}")
    use = tx[tx["use"]]
    fi, la, lo, km = seg_table((r.fid, p) for r in use.itertuples() for p in r.gpaths)
    seg = pd.DataFrame({"fid": fi.astype(int), "lat": la, "lon": lo, "km": km})
    seg["county_fips"] = counties_of(seg["lat"].to_numpy(), seg["lon"].to_numpy(), max_fallback_km=5)
    seg = seg.merge(tx[["fid", "kv", "VOLT_CLASS"]], on="fid", how="left")
    seg["kv_unknown"] = seg["kv"].isna() & ~seg["VOLT_CLASS"].isin(["UNDER 100", "SUB 100"])
    log(f"tx segments {len(seg)}; outside US (dropped) {seg['county_fips'].isna().sum()}; "
        f"US km {seg.loc[seg.county_fips.notna(), 'km'].sum():,.0f}")
    seg = seg[seg["county_fips"].notna()]

    def km_by(mask):
        return seg[mask].groupby("county_fips")["km"].sum()

    tx_km = {
        "power_tx_km_ge100kv": km_by(seg["kv"] >= 100),
        "power_tx_km_ge230kv": km_by(seg["kv"] >= 220),
        "power_tx_km_ge345kv": km_by(seg["kv"] >= 345),
        "power_tx_km_voltage_unknown": km_by(seg["kv_unknown"]),
    }
    tx_maxkv = seg[seg["kv"].notna()].groupby("county_fips")["kv"].max()

    # tx_vertex layer: ~2 km along AC lines >= 230 kV (VOLTAGE >= 220)
    hv = use[use["kv"] >= 220]
    vrows = []
    for r in hv.itertuples():
        n = 0
        for p in r.gpaths:
            for la_, lo_ in resample(p, STEP_KM):
                vrows.append((f"txv_{r.OBJECTID_1}_{n}", la_, lo_, r.kv, r.ID, r.OWNER))
                n += 1
    tv = pd.DataFrame(vrows, columns=["point_id", "lat", "lon", "kv", "line_id", "owner"])
    tv["county_fips"] = counties_of(tv["lat"].to_numpy(), tv["lon"].to_numpy(), max_fallback_km=5)
    tv = tv[tv["county_fips"].notna()].copy()
    tv["layer"] = "tx_vertex"
    tv["name"] = tv["kv"].map(lambda v: f"{v:g} kV line")
    log(f"tx_vertex points: {len(tv)}")

    # endpoints of in-service AC lines with known voltage, for inferring OSM substation voltage
    ep = []
    for r in use[use["kv"].notna()].itertuples():
        for p in r.gpaths:
            if len(p) >= 2:
                ep.append((p[0][1], p[0][0], r.kv))
                ep.append((p[-1][1], p[-1][0], r.kv))
    ep = pd.DataFrame(ep, columns=["lat", "lon", "kv"])

    # ---------------- substations
    sub, sub_prov = load_substations()
    sub["county_fips"] = counties_of(sub["lat"].to_numpy(), sub["lon"].to_numpy(), max_fallback_km=5)
    log(f"substations outside the 50 states + DC (dropped): {sub['county_fips'].isna().sum()}")
    sub = sub[sub["county_fips"].notna()].reset_index(drop=True)
    # infer voltage from the highest-voltage line ending within SNAP_KM
    etree = cKDTree(to_ecef_km(ep["lat"], ep["lon"]))
    hits = etree.query_ball_point(to_ecef_km(sub["lat"], sub["lon"]), r=SNAP_KM)
    ekv = ep["kv"].to_numpy()
    sub["line_end_max_kv"] = [ekv[h].max() if h else np.nan for h in hits]
    # OSM tag wins; line-endpoint inference only fills substations with no OSM voltage (taking the max of
    # both would lift a tagged distribution substation next to a transmission yard to the yard's voltage)
    sub["max_kv"] = sub["osm_max_kv"].fillna(sub["line_end_max_kv"])
    sub["min_kv"] = sub["osm_min_kv"]
    sub["kv_source"] = np.select([sub["osm_max_kv"].notna(), sub["line_end_max_kv"].notna()],
                                 ["osm_voltage_tag", "eia_line_endpoint"], default="unknown")
    minor = sub["substation_type"].isin(["minor_distribution"])
    unk = sub["max_kv"].isna() & ~minor
    log(f"substations in US: {len(sub)}; OSM voltage tag missing: {sub['osm_max_kv'].isna().mean():.1%}; "
        f"still unknown after line-endpoint inference: {sub['max_kv'].isna().mean():.1%}")
    sc = {
        "power_substations_ge115kv": sub[sub["max_kv"] >= 115].groupby("county_fips").size(),
        "power_substations_ge230kv": sub[sub["max_kv"] >= 220].groupby("county_fips").size(),
        "power_substations_ge345kv": sub[sub["max_kv"] >= 345].groupby("county_fips").size(),
        "power_substations_voltage_unknown": sub[unk].groupby("county_fips").size(),
    }
    sub_maxkv = sub[sub["max_kv"].notna()].groupby("county_fips")["max_kv"].max()

    # ---------------- metrics
    vint_tx = "EIA U.S. Energy Atlas transmission lines (HIFLD-derived), data edited 2025-08"
    vint_osm = f"{sub_prov}, retrieved {pd.Timestamp.today():%Y-%m-%d}"
    defs = {
        "power_substations_ge115kv": ("count", vint_osm, "OSM power=substation with max voltage >= 115 kV (OSM voltage tag; where untagged, the highest-voltage in-service EIA/HIFLD line ending within 0.75 km)"),
        "power_substations_ge230kv": ("count", vint_osm, "OSM substations with max voltage >= 230 kV class (>= 220 kV); same voltage rule"),
        "power_substations_ge345kv": ("count", vint_osm, "OSM substations with max voltage >= 345 kV; same voltage rule"),
        "power_substations_voltage_unknown": ("count", vint_osm, "OSM substations with no voltage tag and no in-service line ending within 0.75 km (excludes substation=minor_distribution); mostly distribution substations"),
        "power_tx_km_ge100kv": ("km", vint_tx, "km of in-service AC transmission line >= 100 kV (HIFLD 100-161 kV class and above; VOLT_CLASS floor where VOLTAGE missing), assigned to counties by segment midpoint"),
        "power_tx_km_ge230kv": ("km", vint_tx, "km of in-service AC transmission line >= 230 kV class (VOLTAGE >= 220), segment-midpoint county"),
        "power_tx_km_ge345kv": ("km", vint_tx, "km of in-service AC transmission line >= 345 kV, segment-midpoint county"),
        "power_tx_km_voltage_unknown": ("km", vint_tx, "km of in-service line with neither VOLTAGE nor a VOLT_CLASS (lines classed UNDER 100 kV are excluded)"),
    }
    rows = []
    for mid, (unit, vint, note) in defs.items():
        s = (sc.get(mid) if mid in sc else tx_km[mid]).reindex(allf).fillna(0)
        if unit == "km":
            s = s.round(2)
        for f, v in s.items():
            rows.append((f, mid, float(v), unit, vint, "P", note))
    for mid, s, vint, note in [
        ("power_substation_max_kv", sub_maxkv, vint_osm, "highest known voltage of any substation in the county (0 = none known); aggregate with max"),
        ("power_tx_max_kv", tx_maxkv, vint_tx, "highest voltage of any in-service AC line crossing the county (0 = none); aggregate with max"),
    ]:
        for f, v in s.reindex(allf).fillna(0).items():
            rows.append((f, mid, float(v), "kV", vint, "P", note))
    m = pd.DataFrame(rows, columns=["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"])
    write_county_metrics(SOURCE_ID, m)

    # ---------------- points
    sp = sub.assign(point_id="sub_" + sub["osm_id"], layer="substation")
    sp = sp[["point_id", "layer", "name", "lat", "lon", "county_fips", "operator", "max_kv", "min_kv",
             "kv_source", "voltage_tag", "substation_type", "osm_id"]]
    tvp = tv[["point_id", "layer", "name", "lat", "lon", "county_fips", "kv", "line_id", "owner"]]
    pts = pd.concat([sp, tvp], ignore_index=True)
    for c in ["lat", "lon"]:
        pts[c] = pts[c].round(6)
    write_points(SOURCE_ID, pts)

    stats = {
        "substations": int(len(sub)),
        "share_without_osm_voltage": round(float(sub["osm_max_kv"].isna().mean()), 3),
        "share_unknown_after_inference": round(float(sub["max_kv"].isna().mean()), 3),
        "ge115": int((sub["max_kv"] >= 115).sum()), "ge230": int((sub["max_kv"] >= 220).sum()),
        "ge345": int((sub["max_kv"] >= 345).sum()),
        "kv_source_counts": sub["kv_source"].value_counts().to_dict(),
        "tx_km": {k: round(float(v.sum())) for k, v in tx_km.items()},
        "tx_vertex_points": int(len(tv)),
        "tx_share_km_no_voltage": round(float(seg.loc[seg["kv_unknown"], "km"].sum() / seg["km"].sum()), 4),
        "tx_lines_kv_from_class": int(tx["kv_from_class"].sum()),
        "substation_provenance": sub_prov,
        "osm_voltage_missing_by_state": sub.assign(st=sub["county_fips"].map(cty.set_index("county_fips")["state"]))
            .groupby("st")["osm_max_kv"].apply(lambda x: round(float(x.isna().mean()), 3)).to_dict(),
    }
    (RAW / "build_stats.json").write_text(json.dumps(stats, indent=2), encoding="utf-8")
    log(json.dumps(stats, indent=2))

    write_source(
        SOURCE_ID,
        name="Grid infrastructure: substations (OpenStreetMap) and high-voltage transmission lines (EIA U.S. Energy Atlas)",
        publisher="OpenStreetMap contributors (substations); U.S. Energy Information Administration, U.S. Energy Atlas "
                  "'Electric Power Transmission Lines' (derived from the former HIFLD Open layer)",
        url=(f"{TX_BASE} ; {TX_PAGE} ; s3://{OVT_BUCKET} (Overture Maps base/infrastructure, class=substation; "
             "fallback https://overpass-api.de/ nwr[power=substation] per state)"),
        license="OSM: ODbL 1.0 (attribution 'OpenStreetMap contributors', share-alike for derived databases); "
                "EIA Energy Atlas: U.S. government public domain",
        vintage=f"{vint_tx}; {vint_osm}",
        tag="P",
        geography="county (50 states + DC); points for substations and ~2 km vertices along >= 230 kV lines",
        method=(
            "Transmission: all 94.6k features of the EIA Atlas layer paged via ArcGIS REST (outSR 4326); kept AC lines "
            "whose STATUS is not proposed/under construction/inactive; each polyline segment assigned to the county "
            "containing its midpoint (segments >5 km offshore or in Canada/Mexico dropped) and km summed by voltage class "
            "(>=100 kV class, >=230 class = VOLTAGE>=220, >=345; VOLT_CLASS floor where VOLTAGE is missing). Lines >=230 kV resampled every ~2 km into the tx_vertex layer "
            "(kv, line_id, owner). Substations: OSM power=substation features. The public Overpass servers were "
            "overloaded (502/504 on 1-degree tiles) on the retrieval date, so the national pull uses the Overture Maps "
            "base/infrastructure GeoParquet (OSM-derived, keeps OSM tags in source_tags) read from S3; the Overpass "
            "per-state path remains in the script. Point = bbox centre; "
            "voltage tag parsed to max_kv/min_kv (unit-less values >=1000 read as volts); same-name duplicates within "
            "300 m dropped; where OSM has no voltage tag, max_kv takes the highest voltage of an in-service "
            "EIA/HIFLD line whose endpoint lies within 0.75 km (kv_source records which). Counties assigned by "
            "point-in-polygon (2023 county polygons; Connecticut planning regions)."),
        limitations=(
            "Proximity is not capacity: substation headroom / hosting capacity for large new loads, queue position and "
            "upgrade cost are not public in a national file - they need utility, ISO/RTO and PMA (BPA, TVA, WAPA, SWPA, "
            "SEPA) engagement (S). OSM substation coverage and voltage tagging are volunteer-mapped and uneven by state: "
            f"{stats['share_without_osm_voltage']:.0%} of substations lack a voltage tag, and "
            f"{stats['share_unknown_after_inference']:.0%} remain unknown after line-endpoint inference (mostly "
            "distribution substations). Tagging varies sharply by state (missing voltage tag: "
            f"{min(stats['osm_voltage_missing_by_state'].values()):.0%} to {max(stats['osm_voltage_missing_by_state'].values()):.0%}; "
            "e.g. MS/TN/GA ~2%, OR/WY ~60%, AK ~73%; see data/raw/grid_infrastructure/build_stats.json), so counts of "
            ">=115/230/345 kV substations are lower bounds where "
            "mapping is thin, and may include generation, industrial-customer and traction substations. Line-endpoint "
            "inference (used only for untagged substations) can over-state a voltage where a line ends at a neighbouring "
            f"yard rather than the substation itself. Substations in Canada/Mexico (from the US envelope) are dropped by "
            f"county assignment. The HIFLD-derived line layer is a 2023-25 compilation: {stats['tx_share_km_no_voltage']:.1%} of in-service km has "
            f"no voltage or class (these km are counted in no voltage class), {stats['tx_lines_kv_from_class']} lines with only a "
            "voltage class are counted at the class floor, recent "
            "lines may be missing, ownership/status fields are partly inferred, and it carries no thermal rating or "
            "available transfer capability. Line km by segment midpoint can split a line between neighbouring counties "
            "imperfectly at boundaries. HVDC lines (no taps) are excluded from km. The public substation layer formerly "
            "on HIFLD Open (with voltages) is no longer public (HIFLD Secure), so OSM was used."),
    )


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "--download-subs":
        download_substations(int(sys.argv[2]), int(sys.argv[3]))
    elif len(sys.argv) > 1 and sys.argv[1] == "--download-tx":
        download_tx()
    else:
        download_tx()
        try:
            download_overture_substations()
        except Exception as e:  # noqa: BLE001
            log(f"Overture pull failed ({e}); falling back to Overpass per-state queries")
            download_substations()
        build()
