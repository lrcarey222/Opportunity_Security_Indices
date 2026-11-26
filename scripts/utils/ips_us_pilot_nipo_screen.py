"""US pilot: screen the US GTA NIPO measures linked to Batteries / Solar / Electric Grid cells (in force, counted; 326 in the
October 2026 extract) into programme records of data/reference/industrial_policy/us_pilot/records.yml or exclusions with a
reason. Every entry ends up folded or excluded; anything left is printed as UNASSIGNED and must be resolved here.

Input: the CSV written by scripts/utils/ips_us_pilot_nipo_extract.R. Output: data/reference/industrial_policy/us_pilot/
nipo_screen.csv (entry_id, decision, record_id, reason). It also prints each record's summed NIPO subsidy values, which the
records quote (programme-level appropriation entries such as the IIJA total are excluded from those sums by hand).

Usage: python scripts/utils/ips_us_pilot_nipo_screen.py <titles.csv> <nipo_screen.csv>
"""
import csv, sys, re, collections

rows = list(csv.DictReader(open(sys.argv[1], encoding="utf-8", errors="replace")))
R = {}
def assign(rec, ids):
    for i in ids: R[str(i)] = rec

assign("US-FEOC-45X-BATT", [146590])
assign("US-FEOC-SOLAR", [146505])
assign("US-BIL-BATTERY-GRANTS", [100780, 116221, 111372, 111375, 111380, 111381, 111384, 111385, 111386, 111387, 111388, 111393, 111395, 111396,
                                 111397, 111399, 111400, 111401, 111402, 111403, 111404, 139711, 139712, 139713, 139714, 139718, 139719, 139720,
                                 139721, 139722, 139723, 139724, 139725, 139726, 139727, 139728, 139729, 139730, 139731, 139732, 139733])
assign("US-DOE-2026-BATTERY-MATERIALS-GRANTS", [158938, 158940, 158941, 158942, 158943, 158944])
assign("US-DOE-LOANS-BATT", [120710, 113990, 120709, 141120, 134431, 116206, 113989, 142778, 142775, 122979, 142731])
assign("US-48C-ALLOCATIONS", [136243, 136227, 135936, 136225, 136245, 136231])
assign("US-DPA-T3-MATERIALS", [122886, 121275, 122889, 120844, 137217, 120848])
assign("US-USG-EQUITY-MINERALS", [157163, 159312, 151436])
assign("US-BIS-BLACKMASS-EXPORTS", [158276])
assign("US-232-ALUMINIUM", [146541, 146542, 146545, 83511])
assign("US-ADCVD-ALUMINIUM-FOIL", [106106, 105631, 105690, 106047, 109576])
assign("US-ADCVD-EMD", [106002])
assign("US-STATE-BATTERY-INCENTIVES", [116288, 116289, 116290, 116291, 120652, 120460, 120462, 116247, 116248, 114100, 114096, 116268, 116269,
                                       134219, 117714, 119965, 119966, 116731, 120440, 140513, 121568, 129872, 129838, 129871, 131769, 116800,
                                       116806, 150544])
assign("US-DOE-STORAGE-RDD", [138077, 138071, 133182, 131655, 133351, 122068, 137864, 140255, 123118, 104078])
assign("US-DOE-MFG-GRANTS-OTHER", [130411, 130419, 130421, 140251, 134733, 139747])
assign("US-ARPAE-HVDC", [140518])
assign("US-DPA-DETERMINATIONS", [104179, 104180, 104182, 104183, 104184, 104185, 154667, 154668, 154669, 154686, 154688, 154689])
assign("US-232-POLYSILICON", [])
assign("US-ADCVD-SOLAR", [136753, 136754, 105948, 105575, 148485, 148486])
assign("US-ADCVD-SILICON-METAL", [145318, 145319, 158954, 105958, 105996, 105852, 105853])
assign("US-FORCED-LABOUR-EXCLUSIONS", [158691])
assign("US-DOE-LPO-SOLAR", [142777, 129101])
assign("US-STATE-SOLAR-INCENTIVES", [137501, 137503, 119997, 119999, 131028])
assign("US-HEMLOCK-POLYSILICON", [141673, 140986])
assign("US-BUY-AMERICAN-PV", [19363, 73854])
assign("US-FCC-COVERED-INVERTERS", [157952])
assign("US-DOE-IDP-GRID-MATERIALS", [134717, 134719])
assign("US-ADCVD-LPT-KOREA", [105951])
assign("US-ADCVD-AL-WIRE-CABLE", [157665, 106056, 105655])
assign("US-STATE-COPPER-MINE", [137443])

X = {}
def excl(reason, ids):
    for i in ids: X[str(i)] = reason
excl("Section 201 safeguard expired in Feb 2026 (CSOL-04); NIPO in-force flag is stale", [90120])
excl("Steelmaking graphite electrodes, not battery anode material (HS code shared)", [105704, 105716, 153823])
excl("Graphite active anode material case ended without orders: USITC negative (CBAT-02)", [144853, 144854])
excl("Wind towers: not a Batteries / Solar / Grid product (HS code shared)", [106072, 105668])
excl("Unrelated product sharing an HS code (countertops, abrasives, steel grating, door parts, trailers, concrete strand, barium chloride, alloy sheet, PTFE, pipe fittings, gazebos)",
     [106068, 106064, 105646, 105666, 144084, 144390, 105854, 105550, 105658, 106059, 141061, 141062, 152150, 156506, 152151, 105727, 105728, 105859,
      105680, 105878, 109992, 106054, 105638, 105640, 105653, 120176, 13956])
excl("Old MFN reclassification, GSP change or general tariff schedule; not a targeted measure in force", [19199, 110742, 69643])
excl("EV drivetrain or vehicle measure, not battery cells or packs", [138402, 138404, 138410, 104307, 104308, 104313, 122744, 136232, 116792, 116803])
excl("Subnational incentive from 2009-2017 to a named firm; likely lapsed and not verified in force", [19713, 19715, 19717, 19718, 19743, 72869, 72886,
     72887, 57771, 19688, 19721, 19735, 62006, 72261, 56722, 56724, 56725, 58246, 14103])
excl("Bulk-power system prohibition (EO 13920, 2020): reported suspended in 2021; NIPO in-force status not verified", [79395])
excl("Not a pilot technology (electrolysers, fuel cells, fusion, drones, wind turbine parts, optical glass, rad-hard electronics, defence aluminium)",
     [104187, 104188, 104189, 154490, 151797, 151800, 146766, 158606, 158608, 116305, 13948, 139478, 100575, 100622, 100623, 117069, 117070, 117071,
      138484, 159617, 151609, 149967, 149968, 140253, 119890])
excl("Instrument unclear (2017 designation of products as critical to national defence)", [60409])

semi = re.compile(r"CHIPS|semiconductor|Semiconductor|quantum|Intel|TSMC|GlobalFoundr|Micron|SK Hynix|Natcast|microelectronics|Huawei|SMIC|Qualcomm|"
                  r"Lattice|Applied Materials|Polar Semiconductor|Bosch|Powerex|Infinera|Rocket Lab|Coherent|BAE Syst|GlobalWafers|SK Siltron|I-Pulse|Oregon CHIPS|Texas CHIPS|"
                  r"export controls on semiconductor|high-technology goods|Commerce Department awards Applied|Department of Commerce awards USD 77|Bae Syst")
out, sums, unassigned = [], collections.defaultdict(float), []
for r in rows:
    i = r["Entry ID"]
    if i in R:
        out.append({"entry_id": i, "decision": "programme", "record_id": R[i], "reason": ""})
        try: sums[R[i]] += float(r["Size of Subsidy (USD Million)"])
        except ValueError: pass
    elif i in X:
        out.append({"entry_id": i, "decision": "excluded", "record_id": "", "reason": X[i]})
    elif semi.search(r["Title"]):
        out.append({"entry_id": i, "decision": "excluded", "record_id": "", "reason": "Semiconductor, CHIPS, quantum or microelectronics measure linked through semiconductor HS codes, not PV"})
    else:
        unassigned.append(r)
        out.append({"entry_id": i, "decision": "unassigned", "record_id": "", "reason": "not screened"})
with open(sys.argv[2], "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=["entry_id", "decision", "record_id", "reason"], lineterminator="\n"); w.writeheader()
    w.writerows(sorted(out, key=lambda x: int(x["entry_id"])))
c = collections.Counter(o["decision"] for o in out); print(dict(c))
for k in sorted(sums): print(f"{k:40s} USD {sums[k]:,.1f}m from {sum(1 for v in R.values() if v == k)} entries")
for r in unassigned: print("UNASSIGNED", r["Entry ID"], r["GTA Intervention Type"], r["Title"][:110])
