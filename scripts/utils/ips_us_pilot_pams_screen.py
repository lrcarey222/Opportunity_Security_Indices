"""US pilot: screen the IEA PAMS candidates (in-force US policies tagged to Batteries / Solar / Electric Grid Deployment, or
matching a deployment-gateway keyword) into programme records of data/reference/industrial_policy/us_pilot/records.yml or
exclusions with a reason. Every candidate ends up folded or excluded; anything left prints as UNASSIGNED.

Input: the CSV written by scripts/utils/ips_us_pilot_pams_extract.R. Output: data/reference/industrial_policy/us_pilot/
pams_screen.csv (policy_id, decision, record_id, reason).

Usage: python scripts/utils/ips_us_pilot_pams_screen.py <candidates.csv> <pams_screen.csv>
"""
import csv, sys, collections

rows = list(csv.DictReader(open(sys.argv[1], encoding="utf-8")))
R, X = {}, {}
def fold(rec, ids):
    for i in ids: R[str(i)] = rec
def excl(reason, ids):
    for i in ids: X[str(i)] = reason

# Folded into records that already exist (same instrument; PAMS adds its description as context)
fold("US-48E45Y-SOLAR", [7385, 7365, 2065, 5318, 7387, 9763, 1169])
fold("US-48E-STORAGE", [7386])
fold("US-45X-BATT", [7384])
fold("US-48C-ALLOCATIONS", [7383])
fold("US-DPA-DETERMINATIONS", [7339])
fold("US-BIL-BATTERY-GRANTS", [10177, 8320])
fold("US-DOE-STORAGE-RDD", [9765, 11395, 6177, 6696, 11379, 470, 6694, 11446])
fold("US-GRIP", [6934])
# New records from PAMS
fold("US-FED-ENERGY-PERMITTING", [8344, 8350, 8371, 3327])
fold("US-FED-TRANSMISSION-SITING", [7407, 724])
fold("US-IRA-TRANSMISSION-PLANNING", [7408])
fold("US-FED-TRANSMISSION-LOANS", [6418])
fold("US-FERC-INTERCONNECTION", [2867])
fold("US-PURPA", [648])
fold("US-STATE-RPS", [556, 2105, 2098, 2136, 2137, 2067, 7825])
fold("US-RGGI", [52])
fold("US-CA-SGIP", [2192])
fold("US-RURAL-TRIBAL-ENERGY-FINANCE", [7389, 859, 1385, 1601, 7527, 2041])
fold("US-SOLSMART", [6416])
fold("US-DOE-SETO-RDD", [3790, 6011, 6267, 7086, 2862])
fold("US-DOE-GRID-RDD", [11466, 6935, 9767])
fold("US-MINERALS-PERMITTING", [11126, 7178, 7209])
fold("US-ENERGY-ACT-2020-MINERALS", [7317])
fold("US-NJ-SOLAR-DECOMMISSIONING", [10120])
fold("US-DOE-BATTERY-WORKFORCE", [8241])

excl("Keyword false positive: carbon capture and storage, CO2 storage or injection", [11393, 7692, 5381, 6230, 7688, 5382, 6697, 2865, 6231, 7066, 7070, 7072, 7073, 7063])
excl("Keyword false positive: oil, gas or air-quality permits and rules", [5224, 5226, 5228, 5229, 5238, 5239, 5240, 5587, 6298, 7169, 7839, 6223, 6460, 9620])
excl("Building energy code; not a solar or storage deployment instrument", [4383, 4387, 4338, 4352, 4384, 4330, 4351, 4381, 4395, 4400, 4402, 4409, 4369, 4376, 4390, 4404, 4391, 4405, 4379, 4394, 1413, 5294, 5299])
excl("Energy-efficiency obligation; not grid, solar or storage deployment", [914, 980, 832, 1262, 372, 1147, 5075, 1171])
excl("Trade agreement, international partnership or list; partnerships are scored by the partnership framework", [6979, 8627, 8631, 8635, 8634, 8637, 8625, 8628, 8632, 8624, 8630, 8629, 8597, 6337, 7348, 12454, 11020])
excl("Review, report, plan or action list implemented through instruments recorded elsewhere", [6160, 8349, 6544, 7835])
excl("Not in force: expired, repealed, superseded or never enacted (American Jobs Plan, Clean Power Plan, Section 201 extension, Renew300, ARRA, California Solar Initiative, Hardrock Leasing bill, budget proposal)",
     [6251, 554, 8813, 3787, 3794, 329, 1450, 1319, 834, 2099, 7203, 7179, 2112, 2594])
excl("Residential clean energy credit (25D and predecessor): terminated for expenditures after 2025 by P.L. 119-21 (verify)", [7375, 2605])
excl("Electric vehicles or charging; not a pilot cell", [7016, 9771, 6998, 7379, 3795])
excl("Other technology (hydrogen, biofuels, bioenergy, aviation, diesel, hydropower, offshore wind, industrial CHP, semiconductors, rare earths)",
     [7228, 7371, 5855, 2520, 6805, 8250, 955, 3791, 7008, 3326, 1090, 8963, 11779, 7553])
excl("Generic R&D, education or private programme not specific to the cell", [6095, 6180, 6695, 12, 6829])
excl("Programme-level loan office entry; project loans are recorded in the DOE loan records", [11440, 1029])
excl("Umbrella statute; its instruments are recorded separately", [957, 609, 10244])
excl("General tariff schedule revision; not a targeted measure", [8902])
excl("General investment screening; not specific to the cell", [9113])
excl("Voluntary recognition programme or description of a business model, not an instrument", [3325, 8210])
excl("Covered electronic devices exclude lithium-ion batteries", [10180])

out, unassigned, n = [], [], collections.Counter()
for r in rows:
    i = r["policy_id"]
    if i in R:
        out.append({"policy_id": i, "decision": "programme", "record_id": R[i], "reason": ""}); n[R[i]] += 1
    elif i in X:
        out.append({"policy_id": i, "decision": "excluded", "record_id": "", "reason": X[i]})
    else:
        out.append({"policy_id": i, "decision": "unassigned", "record_id": "", "reason": "not screened"}); unassigned.append(r)
with open(sys.argv[2], "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=["policy_id", "decision", "record_id", "reason"], lineterminator="\n"); w.writeheader()
    w.writerows(sorted(out, key=lambda x: int(x["policy_id"])))
print(dict(collections.Counter(o["decision"] for o in out)))
for k in sorted(n): print(f"{k:34s} {n[k]}")
for r in unassigned: print("UNASSIGNED", r["policy_id"], r["year"], r["title"][:90])
stale = set(R) | set(X)
missing = stale - {r["policy_id"] for r in rows}
if missing: print("listed but not a candidate:", sorted(missing, key=int))
