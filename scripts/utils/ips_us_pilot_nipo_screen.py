"""US run: screen the US GTA NIPO measures linked to cells of the 11 headline technologies (in force, counted; 513 in the
October 2026 extract: 326 for the Batteries / Solar / Electric Grid pilot, 187 more for the other eight) into programme records of data/reference/industrial_policy/us_pilot/records.yml or exclusions with a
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
assign("US-48C-ALLOCATIONS", [136243, 136227, 135936, 136225, 136245, 136231, 136228, 136241, 136261, 136232])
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
assign("US-DPA-DETERMINATIONS", [104179, 104180, 104182, 104183, 104184, 104185, 154667, 154668, 154669, 154686, 154688, 154689,
                                 104187, 104188, 104189])
assign("US-232-POLYSILICON", [])
assign("US-ADCVD-SOLAR", [136753, 136754, 105948, 105575, 148485, 148486, 106016, 156735, 105604])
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
# ---- the eight technologies added for the all-technology run (Electric Vehicles, Wind, Nuclear, Gas, Oil, Coal, Geothermal,
# Green Hydrogen). Battery-chain records above also map to Electric Vehicles cells; see records.yml.
assign("US-DOE-EV-MFG-GRANTS", [122744, 138402, 138403, 138404, 138405, 138406, 138407, 138408, 138409, 138410])
assign("US-DOE-SUPERTRUCK3", [104307, 104308, 104313, 104310])
assign("US-DOE-LOANS-EV", [142779, 119890])
assign("US-STATE-EV-INCENTIVES", [129869, 129757, 116804, 116792, 116803, 116294, 116295, 121219, 116779, 119985, 103480, 103479, 139863, 121570])
assign("US-AUTO-232", [144099, 146567, 144796, 154193, 150033])
assign("US-OBBBA-AUTO-LOAN-INTEREST", [146582])
assign("US-FTA-LOW-NO", [150987, 150971, 150952])
assign("US-DOD-REE-MAGNETS", [104353, 101392, 123074, 157448, 73049, 73050, 73051, 73052, 73053])
assign("US-REE-MAGNET-FINANCE", [150369, 150370, 150371, 153167, 153168, 132009, 156268])
assign("US-DOW-SERRA-VERDE-OFFTAKE", [159042, 159045])
assign("US-DOE-REE-GRANTS", [120139, 108922, 155768, 151099, 116237])
assign("US-DFARS-MAGNET-RESTRICTION", [71757])
assign("US-ADCVD-WIND-TOWERS", [106070, 106004, 105848, 105685, 111267, 105578, 146484, 106072, 105668])
assign("US-DOE-WIND-RDD", [130410, 116305])
assign("US-RUSSIA-URANIUM-BAN", [105965, 116598])
assign("US-DOE-LEU-HALEU", [111768, 151930, 151946, 151947, 151948])
assign("US-DOE-NUCLEAR-RDD", [138466, 154898])
assign("US-DOE-GEN3-SMR", [155813])
assign("US-ADCVD-OCTG-PIPE", [141398, 141399, 105815, 106102, 111269, 111330, 105791, 146445, 106005, 105856, 105975, 105863, 106021, 105941,
                              105871, 105869, 106061, 105687, 112045, 105593, 105694, 105551, 105586, 105544, 105608, 105649, 105533, 105534,
                              154869])
assign("US-DPA-FOSSIL-2026", [154679, 154680, 154681, 154682, 154684, 154685, 154673])
assign("US-STATE-LNG-INCENTIVES", [99790, 70790, 70817, 78480, 78481])
assign("US-IRA-METHANE", [122987])
assign("US-ADCVD-FOUNDRY-COKE", [105955])
assign("US-45X-MET-COAL", [146605])
assign("US-DOE-H2-RDD", [121455])

X = {}
def excl(reason, ids):
    for i in ids: X[str(i)] = reason
excl("Section 201 safeguard expired in Feb 2026 (CSOL-04); NIPO in-force flag is stale", [90120])
excl("Steelmaking graphite electrodes, not battery anode material (HS code shared)", [105704, 105716, 153823])
excl("Graphite active anode material case ended without orders: USITC negative (CBAT-02)", [144853, 144854])
excl("Unrelated product sharing an HS code (countertops, abrasives, steel grating, door parts, trailers, concrete strand, barium chloride, alloy sheet, PTFE, pipe fittings, gazebos, gas cylinders, brass sheet, artist canvas)",
     [119992, 120020, 105837, 105940, 105933, 106068, 106064, 105646, 105666, 144084, 144390, 105854, 105550, 105658, 106059, 141061, 141062, 152150, 156506, 152151, 105727, 105728, 105859,
      105680, 105878, 109992, 106054, 105638, 105640, 105653, 120176, 13956])
excl("Old MFN reclassification, GSP change or general tariff schedule; not a targeted measure in force", [19199, 110742, 69643, 102072])
excl("Subnational incentive from 2009-2017 to a named plant or firm; likely lapsed and not verified in force", [19713, 19715, 19717, 19718, 19743, 72869, 72886,
     72887, 57771, 19688, 19721, 19735, 62006, 72261, 56722, 56724, 56725, 58246, 14103,
     20080, 12913, 15093, 15095, 19740, 19726, 58865, 19895, 19693, 19692, 19694, 61539, 19724, 19701, 19751, 13405, 19742, 12910, 18642, 19897,
     19689, 19687, 19696, 19703, 19736, 19747, 19702])
excl("Bulk-power system prohibition (EO 13920, 2020): reported suspended in 2021; NIPO in-force status not verified", [79395])
excl("Not one of the 11 technologies, linked through shared HS codes (fuel cells, fusion, drones, optical glass, rad-hard and defence electronics, circuit boards, "
     "industrial drives and motors, defence aluminium, munitions, gallium and scandium, ore characterisation, carbon storage, sustainable aviation fuel, "
     "renewable natural gas, aero-engines, linear generators, specialty materials)",
     [136244, 154490, 151797, 151800, 146766, 158606, 158608, 13948, 139478, 100575, 100622, 100623, 117069, 117070, 117071,
      138484, 159617, 151609, 149967, 149968, 140253, 154126, 150989, 148197, 152698, 120157, 120159, 139135, 139137, 132226, 100763, 141462,
      106662, 133726, 140256, 109040])
excl("General auto-manufacturing tax credit (Missouri, 2019); not specific to electric vehicles", [73129])
excl("Beneficiary (Canoo) filed for bankruptcy in Jan 2025; incentive not in effect (verify)", [104400])
excl("Low-speed personal transport vehicles (golf carts and similar); outside the road-vehicle EV profile", [138447, 138449])
excl("Sanctions on the Iranian oil trade; a foreign-policy measure, not support for the US oil chain", [109426, 109422])
excl("2012 CFIUS block of one wind-farm purchase near a naval facility; a siting decision, not a wind policy", [11182])
excl("Old or general Buy-American provision (appropriations riders, transit, Secret Service vehicles, merchant marine); not verified in force as a targeted measure",
     [18795, 19599, 58440, 58437, 19593])
excl("Clean vehicle credit (30D): terminated for vehicles acquired after 30 Sep 2025 by P.L. 119-21 (verify)", [130010])
excl("P.L. 119-21 provision outside these cells, linked through HS codes (45Z clean-fuel credit; steel procurement rule)", [146607, 146609])
excl("Umbrella statute entry (IRA) linked through fuel HS codes; its instruments are recorded separately", [113850])
excl("Instrument unclear (2017 designation of products as critical to national defence)", [60409])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
assign("US-ADCVD-OCTG-PIPE", [147907, 147908, 154867, 161558])
assign("US-ADCVD-ALUMINIUM-FOIL", [160577])
assign("US-ADCVD-SILICON-METAL", [154548, 105686])
assign("US-USG-EQUITY-MINERALS", [152666, 152669, 158421])
assign("US-FCC-COVERED-INVERTERS", [157953])
assign("US-STATE-EV-INCENTIVES", [137481])
assign("US-STATE-BATTERY-INCENTIVES", [140984, 160698])
assign("US-ENERGY-ACT-2020-MINERALS", [140977, 134609, 122067])
assign("US-DOE-GRID-RDD", [142853])
assign("US-DOE-REE-GRANTS", [152702])
assign("US-DOE-NUCLEAR-RDD", [160733])
assign("US-DOE-GEN3-SMR", [151142])
assign("US-DOE-IDP-GRID-MATERIALS", [162151, 162152])
assign("US-DOE-GTO-RDD", [101241])
assign("US-232-POLYSILICON", [160211, 160212])
assign("US-DPA-FOSSIL-2026", [154674, 154672])
assign("US-STATE-COPPER-MINE", [137840])
excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [137728, 137724, 129756, 129758, 131091, 100369])
excl("Unrelated product sharing an HS code (flexible fridge magnets, steel cylinders, van trailers) or steelmaking graphite electrodes",
     [106010, 105599, 105982, 105675, 161861, 153822])
excl("Investment screening, drones or IT manufacturing; not these cells", [84981, 151799, 151922, 142399])
excl("Carbon storage (CarbonSAFE) or sustainable aviation fuel grants; not one of the 11 technologies",
     [120164, 133746, 133753, 133754, 133760, 130494, 139146, 139144, 139138, 139136])
excl("Old tariff reclassification, AGOA change, binational bank loans, biogas, shipbuilding, coal export insurance or unclear state and DOE loans (verify)",
     [139461, 70334, 133125, 139472, 137743, 158640, 133725, 117158, 162704])
excl("Subnational incentive from before 2017 to a named plant or firm; likely lapsed and not verified in force", [19741, 13484, 19738])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
assign("US-232-POLYSILICON", [146770, 158358, 158362, 158360])
excl("Old tariff reclassification, AGOA change, binational bank loans, biogas, shipbuilding, coal export insurance or unclear state and DOE loans (verify)",
     [163797, 163796, 163580, 163565, 163755])
excl("EXIM export finance for a single exporter linked through broad HS codes (fuel-cell plants, eVTOL, mining machinery, cryogenic and engine equipment, tanks); not these cells' instruments", [163781, 163570, 163569, 163575, 163800, 163806, 163574, 163559, 163557, 163556])
excl("AD/CVD on prestressed concrete steel wire strand (construction steel), linked to grid components through a shared HS code", [105858, 105553])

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
