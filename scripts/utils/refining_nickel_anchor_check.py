# Batteries Refining Catch Up anchor check (2026-12-01): recompute each economy's 2022-24 world export share of the
# Batteries Refining basket with and without nickel metal (HS 7502.10, 7504.00) and flag export-share anchors
# that fire only with it. Usage: python -I scripts/utils/refining_nickel_anchor_check.py <worktree> <raw_dir> <strategic_position_tbl.csv> <out.csv>
# (reads <worktree>/data/reference/energy_hs6_master.csv and <raw_dir>/comtrade_benchmark_annual.csv).
import csv, collections, sys
csv.field_size_limit(10**9)
WT = sys.argv[1]; RAW = sys.argv[2]; TBL = sys.argv[3]; OUT = sys.argv[4]
master = [x for x in csv.DictReader(open(f"{WT}/data/reference/energy_hs6_master.csv", encoding="utf-8"))
          if x["tech"] == "Batteries" and x["stage"] == "Refining" and x["excluded"].upper() != "TRUE"]
codes = {x["hs6"] for x in master}
variants = {"full": set(), "drop_750210": {"750210"}, "drop_ni_metal": {"750210", "750400"}}
exp = collections.defaultdict(float)   # (iso, year, code)
for x in csv.DictReader(open(f"{RAW}/comtrade_benchmark_annual.csv", encoding="utf-8")):
    if x["flow_code"] == "X" and x["partner_code"] == "0" and x["cmd_code"] in codes and x["ref_year"] in ("2022", "2023", "2024"):
        exp[(x["reporter_iso"], x["ref_year"], x["cmd_code"])] += float(x["primary_value"] or 0)
def shares(drop):
    by = collections.defaultdict(float); world = collections.defaultdict(float)
    for (iso, y, c), v in exp.items():
        if c in drop: continue
        by[(iso, y)] += v; world[y] += v
    out = collections.defaultdict(list)
    for (iso, y), v in by.items(): out[iso].append(v / world[y])
    return {k: sum(v) / len(v) for k, v in out.items()}
S = {k: shares(v) for k, v in variants.items()}
ni_share = {}
tot = collections.defaultdict(float); ni = collections.defaultdict(float)
for (iso, y, c), v in exp.items():
    tot[iso] += v
    if c in ("750210", "750400"): ni[iso] += v
for iso in tot: ni_share[iso] = ni[iso] / tot[iso] if tot[iso] else 0
rows = []
for x in csv.DictReader(open(TBL, encoding="utf-8")):
    if x["tech"] != "Batteries" or x["supply_chain"] != "Refining": continue
    iso = x["iso3"]; at = x.get("catch_up_anchor_type", "") or ""
    rows.append(dict(iso3=iso, choice=x["strategic_choice"], anchors=at,
                     pw_export_share=x.get("pw_export_share", ""), full=S["full"].get(iso, 0),
                     drop_750210=S["drop_750210"].get(iso, 0), drop_ni_metal=S["drop_ni_metal"].get(iso, 0),
                     ni_metal_share_of_cell_exports=ni_share.get(iso, 0), cp_pct=x["competitive_position_percentile"]))
w = csv.DictWriter(open(OUT, "w", newline="", encoding="utf-8"), fieldnames=list(rows[0].keys())); w.writeheader(); w.writerows(rows)
print("choices:", collections.Counter(r["choice"] for r in rows))
flag = [r for r in rows if "direct_export_share" in r["anchors"] and r["drop_ni_metal"] < 0.005]
print("\nCells whose export-share anchor fires only with nickel metal counted:")
for r in sorted(flag, key=lambda r: -r["full"]):
    sole = r["anchors"] == "direct_export_share" or all(a in ("direct_export_share",) for a in r["anchors"].split(";"))
    print(f'  {r["iso3"]} {r["choice"]:12s} anchors={r["anchors"]:60s} share {r["full"]*100:.2f}% -> {r["drop_ni_metal"]*100:.2f}% (ni metal {r["ni_metal_share_of_cell_exports"]*100:.0f}% of exports) sole_anchor={sole}')
print("\nTop nickel-metal-heavy exporters in this cell:")
for iso in sorted(ni_share, key=lambda i: -S["full"].get(i, 0))[:25]:
    if ni_share[iso] > 0.3:
        print(f'  {iso}: share {S["full"].get(iso,0)*100:.2f}% ni-metal {ni_share[iso]*100:.0f}% -> {S["drop_ni_metal"].get(iso,0)*100:.2f}%')
