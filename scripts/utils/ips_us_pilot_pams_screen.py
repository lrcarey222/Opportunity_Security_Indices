"""US run: screen the IEA PAMS candidates (in-force US policies tagged to the Deployment cell of any of the 11 headline
technologies, or matching a deployment-gateway keyword; 296 candidates, 192 of them from the Batteries / Solar / Grid pilot) into programme records of data/reference/industrial_policy/us_pilot/records.yml or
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
fold("US-RURAL-TRIBAL-ENERGY-FINANCE", [7389, 859, 1385, 1601, 7527, 2041, 7392])
fold("US-SOLSMART", [6416])
fold("US-DOE-SETO-RDD", [3790, 6011, 6267, 7086, 2862])
fold("US-DOE-GRID-RDD", [11466, 6935, 9767])
fold("US-MINERALS-PERMITTING", [11126, 7178, 7209])
fold("US-ENERGY-ACT-2020-MINERALS", [7317])
fold("US-NJ-SOLAR-DECOMMISSIONING", [10120])
fold("US-DOE-BATTERY-WORKFORCE", [8241])
# ---- the eight technologies added for the all-technology run
fold("US-NEVI-CFI", [7016, 9771, 6998, 7229, 9770, 11884])
fold("US-DOE-VTO-RDD", [1390, 6313, 730])
fold("US-DOE-SUPERTRUCK3", [6307])
fold("US-FUEL-ECONOMY-LABEL", [71, 659])
fold("US-DOE-WIND-RDD", [2097, 2071])
fold("US-DOE-GEN3-SMR", [11392])
fold("US-EXIM-NUCLEAR", [11484])
fold("US-DOE-NUCLEAR-RDD", [6495, 6568])
fold("US-DOE-GTO-RDD", [2725, 6161, 7017, 6417, 6316])
fold("US-H2HUBS", [6993, 11982])
fold("US-DOE-LPO-H2", [7228])
fold("US-DOE-H2-RDD", [2407, 6650, 6649, 7185, 11595, 6500, 11512, 6393, 3793, 8250, 11779])
fold("US-STATE-H2", [11816, 12109, 12133])
fold("US-45Q", [7366])
fold("US-EPA-OOOOB-METHANE", [8436])
fold("US-STATE-METHANE-RULES", [7173, 7176, 5224, 5238, 5587, 5228, 5229, 7368])
fold("US-DOE-COAL-BYPRODUCT-MINERALS", [8318])
fold("US-ARC-POWER", [8247])

excl("Keyword false positive: carbon capture and storage, CO2 storage or injection", [11393, 7692, 5381, 6230, 7688, 5382, 6697, 2865, 6231, 7066, 7070, 7072, 7073, 7063])
excl("Oil, gas or air-quality rule not aimed at a constraint in the gas or oil profiles (general air permits, well and pipeline safety, local drilling control, "
     "gas-demand targets, voluntary methane partnership)", [5226, 5239, 5240, 6298, 7169, 7839, 6223, 6460, 6367])
excl("Building energy code; not a deployment instrument for these cells", [4397, 4383, 4387, 4338, 4352, 4384, 4330, 4351, 4381, 4395, 4400, 4402, 4409, 4369, 4376, 4390, 4404, 4391, 4405, 4379, 4394, 1413, 5294, 5299])
excl("Energy-efficiency obligation or utility efficiency programme; demand-side, not a supply-chain or deployment instrument for these cells",
     [914, 980, 832, 1262, 372, 1147, 5075, 1171, 4715, 737, 553, 811, 1367, 422, 903, 346, 677, 172, 612, 1327, 302, 519, 932, 7170])
excl("Trade agreement, international partnership, declaration or list; partnerships are scored by the partnership framework",
     [8352, 8480, 8522, 7236, 7767, 7953, 2314, 2315, 8550, 2940, 9541, 6979, 8627, 8631, 8635, 8634, 8637, 8625, 8628, 8632, 8624, 8630, 8629, 8597, 6337, 7348, 12454, 11020])
excl("Review, report, plan or action list implemented through instruments recorded elsewhere", [6160, 8349, 6544, 7835])
excl("Revoked: Interagency Working Group on Coal and Power Plant Communities (EO 14008 revoked Jan 2025; verify)", [8146])
excl("Withdrawn: 30 GW offshore wind target and leasing push (Presidential memorandum of 20 Jan 2025 withdrew the OCS from wind leasing; verify)", [6291])
excl("Power-plant GHG standards (CAA 111, 2024): EPA proposed repeal in Jun 2025; status in 2026 not verified (verify)", [11812, 9620])
excl("Vehicle GHG and fuel-efficiency standards: EPA proposed rescinding the endangerment finding and vehicle standards in 2025; status in 2026 not verified (verify)", [4718])
excl("Clean vehicle credit (30D): terminated for vehicles acquired after 30 Sep 2025 by P.L. 119-21 (verify)", [7379])
excl("Alternative fuel refuelling property credit (30C): terminated for property placed in service after 30 Jun 2026 by P.L. 119-21 (verify)", [7382])
excl("Advanced coal project credit (48A): allocation rounds closed; no new allocations (verify)", [5380])
excl("Cancelled or ended programme (FutureGen 2015, EV Everywhere challenge, FTA Clean Fuels grants repealed 2012, American Jobs Plan proposals; verify)",
     [1006, 3795, 1266, 6252])
excl("Bill not enacted (Hydrogen for Trucks Act; verify)", [11588])
excl("Clean energy demonstrations on mine land; not a constraint of the coal chain", [9766])
excl("Low-carbon materials procurement (Buy Clean) and outreach programmes; not specific to these cells", [11818, 7414])
excl("General air-quality transport funding (CMAQ); charging is one eligible use among many", [9773])
excl("State GHG reporting rule; information for regulators, not a cell instrument", [7226, 6458])
excl("Request for information; the resulting award is recorded under US-DOE-REE-GRANTS (NIPO 108922)", [7553])
excl("Not in force: expired, repealed, superseded or never enacted (American Jobs Plan, Clean Power Plan, Section 201 extension, Renew300, ARRA, California Solar Initiative, Hardrock Leasing bill, budget proposal)",
     [6251, 554, 8813, 3787, 3794, 329, 1450, 1319, 834, 2099, 7203, 7179, 2112, 2594])
excl("Residential clean energy credit (25D and predecessor): terminated for expenditures after 2025 by P.L. 119-21 (verify)", [7375, 2605])
excl("Other technology (biofuels, bioenergy, aviation, diesel, hydropower, offshore-wind siting guidance, industrial CHP, semiconductors)",
     [7371, 5855, 2520, 6805, 955, 3791, 3326, 1090, 8963, 2096])
excl("Generic R&D, education, voluntary or private programme not specific to the cell (incl. ENERGY STAR, SmartWay, Climate Savers, Save Energy Now, "
     "industrial assessment centres, state energy programmes)", [6095, 6180, 6695, 12, 6829, 209, 6178, 130, 444, 1463, 44, 1466, 147, 721, 1415, 1404, 93, 318, 1265])
excl("Programme-level loan office entry; project loans are recorded in the DOE loan records", [11440, 1029])
excl("Umbrella statute or budget; its instruments are recorded separately", [957, 609, 10244, 7008, 6538, 7045])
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
