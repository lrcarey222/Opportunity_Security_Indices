"""Create (or update) the AIZ methodology explainer charts in Datawrapper from outputs/datawrapper/.

    python scripts/datawrapper/prepare_explainer.py
    python scripts/datawrapper/build_explainer.py              # create/update drafts in a folder
    python scripts/datawrapper/build_explainer.py --publish    # also publish and write embed codes
    python scripts/datawrapper/prepare_rankings.py
    python scripts/datawrapper/build_explainer.py --spec charts_rankings.json   # rankings & statistics series

Needs DATAWRAPPER_API_KEY. Chart ids are remembered in outputs/datawrapper/dw_state.json, so re-running
updates the same charts instead of making duplicates. Without --publish, charts stay unpublished drafts.
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from dw import DW  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "outputs" / "datawrapper"
STATE = OUT / "dw_state.json"


def slugify(s: str) -> str:
    return re.sub(r"[^a-z0-9]+", "_", s.lower()).strip("_")


def pick_theme(dw: DW, want: str | None) -> str | None:
    try:
        th = dw.req("GET", "/themes", params={"limit": 200})
        ids = [t["id"] for t in (th.get("list", []) if isinstance(th, dict) else th)]
    except Exception as e:  # noqa: BLE001
        print("themes: could not list", e)
        return None
    if want and want in ids:
        return want
    rmi = [i for i in ids if "rmi" in i.lower()]
    print(f"themes available: {len(ids)}; using {rmi[0] if rmi else 'account default'}")
    return rmi[0] if rmi else None


def resolve_team(dw: DW, team: str | None) -> str | None:
    """Team id from a team name or id among the token owner's teams (e.g. 'NEIS')."""
    if not team:
        return None
    teams = {t.get("id"): t.get("name") for t in dw.me.get("teams", [])}
    for tid, tname in teams.items():
        if team in (tid, tname) or team.lower() == str(tname).lower():
            return tid
    raise SystemExit(f"team {team!r} not among {list(teams.values())}")


def find_or_make_folder(dw: DW, name: str, team_id: str | None, state: dict) -> int | None:
    """Folder id remembered in dw_state.json; otherwise found (needs folder:read) or created in the team."""
    if state.get("_folder_id"):
        return state["_folder_id"]

    def walk(items):
        for f in items or []:
            if isinstance(f, dict):
                if f.get("name") == name and f.get("id"):
                    return f["id"]
                hit = walk(f.get("folders"))
                if hit:
                    return hit
        return None
    fid = None
    try:
        res = dw.req("GET", "/folders")
        items = res.get("list", res) if isinstance(res, dict) else res
        fid = walk(items)
    except Exception:  # noqa: BLE001  (token may lack folder:read)
        pass
    if not fid:
        try:
            body = {"name": name, **({"teamId": team_id} if team_id else {})}
            fid = dw.req("POST", "/folders", json=body)["id"]
            print(f"created folder {name!r} ({fid})")
        except Exception as e:  # noqa: BLE001
            print("folder: could not find/create, charts stay where they are:", e)
            return None
    state["_folder_id"] = fid
    STATE.write_text(json.dumps(state, indent=1), encoding="utf-8")
    return fid


def pick_basemap(dw: DW, hint: str) -> tuple[str, str]:
    """Newest US counties (or states) basemap and its FIPS-like key attribute."""
    res = dw.req("GET", "/basemaps")
    maps = res if isinstance(res, list) else res.get("list", res.get("basemaps", []))
    ids = [m["id"] if isinstance(m, dict) else m for m in maps]
    pat = r"^usa?-counties-(19|20)\d\d$" if hint == "counties" else r"^usa?-states(-(19|20)\d\d)?$"
    cands = [i for i in ids if re.search(pat, i, re.I)]
    if not cands:
        raise RuntimeError(f"no US {hint} basemap among {len(ids)} basemaps")
    def year(i):
        ys = re.findall(r"((?:19|20)\d\d)", i)
        return int(ys[-1]) if ys else 0
    cands.sort(key=year, reverse=True)
    for bid in cands:
        meta = dw.req("GET", f"/basemaps/{bid}")
        meta = meta.get("meta", meta) if isinstance(meta, dict) else {}
        keys = meta.get("keys", [])
        keys = [k.get("value", k) if isinstance(k, dict) else k for k in keys]
        for k in sorted(keys, key=lambda x: (0 if "fips" in x.lower() or "geoid" in x.lower() else 1, x)):
            try:
                vals = dw.req("GET", f"/basemaps/{bid}/{k}").get("values", [])
            except Exception:  # noqa: BLE001
                continue
            vals = [str(v.get("value", v)) if isinstance(v, dict) else str(v) for v in vals]
            if vals and sum(bool(re.fullmatch(r"\d{5}", v)) for v in vals) / len(vals) > 0.9:
                has_ct = any(v.startswith("091") for v in vals)
                print(f"basemap {bid} key {k}: {len(vals)} regions; CT planning regions: {has_ct}")
                return bid, k
    raise RuntimeError(f"no FIPS key found in {cands[:5]}")


def metadata_for(c: dict, basemap: tuple[str, str] | None) -> dict:
    md = {"describe": {"intro": c["intro"], "source-name": c["source_name"], "byline": ""},
          "annotate": {"notes": c.get("notes", "")}}
    t = c["type"]
    if t == "d3-maps-choropleth":
        order = list(c["categories"])
        md["axes"] = {"keys": c["key"], "values": c["value"]}
        md["visualize"] = {
            "basemap": basemap[0], "map-key-attr": basemap[1],
            "colorscale": {"enabled": True, "mode": "categorical", "map": c["categories"],
                           "categoryOrder": order, "categoryLabels": {}},
            "tooltip": {"enabled": True, **c.get("tooltip", {})},
            "legends": {"color": {"enabled": True, "position": "above", "title": "", "orientation": "horizontal"}},
            "zoomable": True}
    elif t == "d3-bars":
        md["visualize"] = {"sort-bars": False, "thick": False, "show-value-labels": True,
                           "value-label-format": c.get("value_format", "0,0")}
        if c.get("color_col"):  # colour each bar by a category column (e.g. priority tier), with a key
            md["axes"] = {"labels": c["label_col"], "bars": c["value_col"], "colors": c["color_col"]}
            md["visualize"].update({"color-by-column": True, "show-color-key": True,
                                    "color-category": {"map": c["categories"], "categoryOrder": list(c["categories"]),
                                                       "categoryLabels": {}}})
        else:
            md["visualize"]["base-color"] = c.get("bar_color")
    elif t in ("d3-bars-stacked", "stacked-column-chart"):
        cc = {"map": c["series_colors"], "categoryOrder": list(c["series_colors"]), "categoryLabels": {}}
        md["visualize"] = {"color-category": cc, "show-color-key": True}
        if t == "d3-bars-stacked":
            md["visualize"].update({"thick": True, "sort-bars": False,
                                    "stack-percentages": bool(c.get("percentages"))})
    elif t == "d3-dot-plot":
        md["axes"] = {"labels": c["label_col"], **({"groups": c["group_col"]} if c.get("group_col") else {})}
        md["visualize"] = {"color-category": {"map": c["categories"], "categoryOrder": list(c["categories"]),
                                              "categoryLabels": {}},
                           "show-color-key": True, "show-value-labels": False, "value-label-format": "0",
                           "custom-range": [0, 100], "range-extent": "custom",
                           "group-by-column": bool(c.get("group_col")), "show-group-labels": True}
    elif t == "d3-scatter-plot":
        md["axes"] = {"x": c["x"], "y": c["y"], "color": c["color"]}
        if c.get("size"):
            md["axes"]["size"] = c["size"]
        md["visualize"] = {"color-category": {"map": c["categories"], "categoryOrder": list(c["categories"]),
                                              "categoryLabels": {}},
                           "x-axis": {"range": [-0.5, 10.5]}, "y-axis": {"range": [-0.5, 10.5]},
                           "x-range": "-0.5,10.5", "y-range": "-0.5,10.5",
                           "tooltip": {"enabled": True, **c.get("tooltip", {})}, "show-color-key": True,
                           "max-size": 28, "opacity": 0.85}
    elif t == "tables":
        md["visualize"] = {"searchable": bool(c.get("searchable")), "showRank": False,
                           "pagination": {"enabled": bool(c.get("rows_per_page")), "rows": c.get("rows_per_page", 15)},
                           "perPage": c.get("rows_per_page", 15), "mobileFallback": True,
                           "firstColumnIsSticky": bool(c.get("sticky_first"))}
        if c.get("sort_by"):
            md["visualize"].update({"sortTable": True, "sortBy": c["sort_by"], "sortDirection": c.get("sort_dir", "desc")})
        if c.get("heat_cols"):  # categorical cell colours (e.g. H/M/L ratings)
            md["visualize"]["heatmap"] = {"enabled": True, "mode": "categorical", "map": c["heat_map"],
                                          "categoryOrder": list(c["heat_map"]), "categoryLabels": {}}
            md["visualize"]["columns"] = {col: {"heatmap": {"enabled": True}, "alignment": "center"}
                                          for col in c["heat_cols"]}
    return md


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--publish", action="store_true", help="publish charts and write embed codes")
    ap.add_argument("--folder", default="AIZ Landscape Assessment – methodology explainer")
    ap.add_argument("--theme", default="neis", help="Datawrapper theme id")
    ap.add_argument("--team", default="NEIS", help="Datawrapper team name or id the charts belong to")
    ap.add_argument("--only", default=None, help="comma-separated chart numbers to (re)build")
    ap.add_argument("--spec", default="charts.json", help="chart spec in outputs/datawrapper/ "
                    "(charts.json = method explainer; charts_rankings.json = rankings & statistics)")
    a = ap.parse_args()

    charts = json.loads((OUT / a.spec).read_text(encoding="utf-8"))
    if a.only:
        keep = {int(x) for x in a.only.split(",")}
        charts = [c for c in charts if c["n"] in keep]
    state = json.loads(STATE.read_text(encoding="utf-8")) if STATE.exists() else {}
    dw = DW()
    theme = pick_theme(dw, a.theme)
    team_id = resolve_team(dw, a.team)
    folder = find_or_make_folder(dw, a.folder, team_id, state)
    placement = {k: v for k, v in {"folderId": folder, "organizationId": team_id, "theme": theme}.items() if v}
    print(f"placement: team={a.team} ({team_id}), folder={folder}, theme={theme}")
    basemaps = {}
    png_ok = True
    for c in charts:
        key = c.get("state_key") or f"{c['n']:02d}_{c['slug']}"
        cid = state.get(key)
        if cid:
            try:
                dw.req("GET", f"/charts/{cid}")
            except RuntimeError:
                cid = None
        if not cid:
            cid = dw.req("POST", "/charts", json={"title": c["title"], "type": c["type"], **placement})["id"]
            state[key] = cid
            STATE.write_text(json.dumps(state, indent=1), encoding="utf-8")
        dw.upload(cid, (OUT / c["csv"]).read_text(encoding="utf-8"))
        bm = None
        if c["type"] == "d3-maps-choropleth":
            hint = c.get("basemap_hint", "counties")
            if hint not in basemaps:
                basemaps[hint] = pick_basemap(dw, hint)
            bm = basemaps[hint]
        dw.req("PATCH", f"/charts/{cid}", json={"title": c["title"], **placement, "metadata": metadata_for(c, bm)})
        back = dw.req("GET", f"/charts/{cid}")
        vis = back.get("metadata", {}).get("visualize", {})
        kept = [k for k in metadata_for(c, bm).get("visualize", {}) if k in vis]
        where = (f"folder={back.get('folderId')} team={back.get('organizationId')} theme={back.get('theme')}")
        print(f"{key}: {cid}  {where}  visualize keys stored: {len(kept)}")
        url = ""
        if a.publish:
            dw.req("POST", f"/charts/{cid}/publish")
            back = dw.req("GET", f"/charts/{cid}")
            url = back.get("publicUrl", "")
            state.setdefault("_public", {})[key] = url
            STATE.write_text(json.dumps(state, indent=1), encoding="utf-8")
        if png_ok:  # PNG preview for review (needs the token's export scope; stop after the first refusal)
            try:
                png = dw.req("GET", f"/charts/{cid}/export/png", params={"width": 700, "plain": "false"})
                if isinstance(png, (bytes, bytearray)) and png[:4] == b"\x89PNG":
                    (OUT / "png").mkdir(exist_ok=True)
                    (OUT / "png" / f"{key}.png").write_bytes(png)
            except Exception as e:  # noqa: BLE001
                png_ok = False
                print(f"  (no PNG previews: {str(e)[:120]})")
    write_links(state)


SERIES = [("charts.json", "AIZ methodology explainer (step by step)"),
          ("charts_rankings.json", "Rankings and statistics of the underlying measures")]


def write_links(state: dict) -> None:
    """links.md for every chart in every spec that has been built, not just the ones in this run."""
    lines = ["# AIZ Landscape Assessment – Datawrapper charts", "",
             'All charts are in the NEIS team folder "AIZ Landscape Assessment – methodology explainer".', ""]
    for spec, heading in SERIES:
        if not (OUT / spec).exists():
            continue
        lines += [f"## {heading}", "", "| # | Chart | Edit | Published |", "|---|---|---|---|"]
        for c in json.loads((OUT / spec).read_text(encoding="utf-8")):
            key = c.get("state_key") or f"{c['n']:02d}_{c['slug']}"
            cid = state.get(key)
            if not cid:
                continue
            kind = "map" if "maps" in c["type"] else "table" if c["type"] == "tables" else "chart"
            pub = state.get("_public", {}).get(key) or "not published"
            lines.append(f"| {key.split('_')[0]} | {c['title']} | "
                         f"[edit](https://app.datawrapper.de/{kind}/{cid}/visualize) | {pub} |")
        lines.append("")
    (OUT / "links.md").write_text("\n".join(lines), encoding="utf-8")
    print(f"wrote {OUT / 'links.md'}")

if __name__ == "__main__":
    main()
