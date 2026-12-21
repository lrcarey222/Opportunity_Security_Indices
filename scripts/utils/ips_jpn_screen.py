"""Japan set: screen the Japan GTA NIPO measures (counted, in force, linked to cells of the 11 headline technologies; 90 in the
October 2026 extract) and the IEA PAMS candidates for Japan (76) into programme records of
data/reference/industrial_policy/jpn/records.yml or exclusions with a reason. Anything left prints as UNASSIGNED.

Inputs: the CSVs written by scripts/utils/ips_us_pilot_nipo_extract.R (OPSI_IPS_ISO3=JPN) and
scripts/utils/ips_us_pilot_pams_extract.R (OPSI_IPS_PAMS_COUNTRY=Japan), with OPSI_IPS_TECHS set to the 11 technologies.
Outputs: data/reference/industrial_policy/jpn/{nipo_screen.csv,pams_screen.csv}.

Usage: python scripts/utils/ips_jpn_screen.py <nipo_titles.csv> <pams_candidates.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("JPN-ECONSEC-BATTERY", [139484, 139486, 139487, 139983, 122904, 122906, 121317, 158187, 122903, 122908, 122909, 122989, 122893, 142815])
nipo.fold("JPN-ECONSEC-MINERALS", [142832, 147895, 142833, 158452, 142860, 142862, 145146, 145147])
nipo.fold("JPN-ADCVD-EMD", [18648])
nipo.fold("JPN-NUCLEAR-FUEL", [142831])
nipo.fold("JPN-STRATEGIC-BUFFER-LNG", [142888, 142889])
nipo.fold("JPN-OIL-STOCKPILE", [153902, 154581])
nipo.fold("JPN-GI-PEROVSKITE", [115237, 153429, 153413, 153449, 158284])
nipo.fold("JPN-GI-OFFSHORE-WIND", [115157])
nipo.fold("JPN-GI-AUTO", [115154])
nipo.fold("JPN-GI-HYDROGEN", [153410])
nipo.fold("JPN-JBIC-NEXI-ENERGY-EXPORTS", [134850, 134864])
nipo.excl("Semiconductor, power-semiconductor, wafer, equipment or electronics measure linked through shared HS codes (TSMC/JASM, Rapidus, Kioxia, Micron, "
          "SUMCO, ROHM/Toshiba, Renesas, Canon, Resonac, Toray, JX)", [117717, 115007, 131432, 122997, 119886, 122999, 123010, 123002, 133545, 133548,
          114378, 129275, 104710, 142802, 142806, 115069, 130135, 144186, 117626, 134663, 115155, 147899, 142825, 142827])
nipo.excl("Machine tools, industrial robots and gears; not one of the 11 technologies", [123023, 123024, 123026, 131431])
nipo.excl("JBIC or DBJ loan for a Japanese firm's overseas operation or unrelated product; supports outward investment, not the domestic cell",
          [143870, 153218, 134754, 136867, 146335, 155285, 156180, 154381, 149698, 151504, 144206, 138191, 133799, 132224, 133790, 100106, 160053,
           129406, 115901, 106349, 143546])
nipo.excl("Budget listing; its programmes are recorded separately", [152302])
nipo.excl("Not one of the 11 technologies (next-generation ships, CO2-to-plastics)", [153406, 153443])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("JPN-GI-AUTO", [115101])
nipo.fold("JPN-GI-OFFSHORE-WIND", [153428, 153452])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [143928, 142834, 144469, 148874, 152834, 141014, 136073, 154232, 153355, 135403, 150250, 134849, 100853, 150401, 153720,
          153721, 150859, 158617, 138298, 138299, 138300, 154492, 100854, 115186, 116575, 158659])
nipo.excl("Budget listing; its programmes are recorded separately", [153479])
nipo.excl("Semiconductor or emerging-technology export control, investment screening, aircraft or waste recycling; not these cells",
          [153636, 141089, 88047, 153458, 161410])
nipo.excl("Old tariff change, consumer fuel-price subsidy or general export credit line and ship export", [68465, 68466, 101914, 144412, 144554, 119554])

pams = Screen()
pams.fold("JPN-ECONSEC-BATTERY", [9330])
pams.fold("JPN-GX-RE-SUPPLY-CHAIN", [9522])
pams.fold("JPN-GX-POWER-SUPPLY-ACT", [9536])
pams.fold("JPN-H2-CFD", [11428, 11949])
pams.fold("JPN-H2-HUB-INFRA", [11645])
pams.fold("JPN-LTDA", [11672, 11855])
pams.fold("JPN-JOGMEC-MINERALS", [10140, 5734])
pams.fold("JPN-GI-HYDROGEN", [6390])
pams.fold("JPN-GI-OFFSHORE-WIND", [9531])
pams.fold("JPN-GI-PEROVSKITE", [9532])
pams.fold("JPN-GI-AUTO", [9539])
pams.fold("JPN-OFFSHORE-WIND-ACT", [4056])
pams.fold("JPN-EV-CHARGING", [11137, 1831])
pams.fold("JPN-ECO-CAR-TAX", [1286, 6586])
pams.fold("JPN-FIT-FIP", [2996, 6550])
pams.fold("JPN-OIL-STOCKPILE", [10638])
pams.excl("Umbrella policy, fund or budget; its instruments are recorded separately (GX policy, FY2024 budget, Green Innovation Fund)", [8011, 9542, 6205])
pams.excl("Carbon capture and storage; not one of the 11 technologies", [8059, 9535])
pams.excl("Strategy, plan or roadmap implemented through instruments recorded elsewhere", [12232, 6091, 8125, 6791, 4643, 3427, 1072, 5389, 5735, 5022, 1766,
          1919, 2570, 1056, 11621])
pams.excl("Trade agreement, international partnership or declaration; partnerships are scored by the partnership framework",
          [10327, 8522, 7767, 6874, 7348, 6285, 6790, 6702, 8558, 8909, 8559, 8906])
pams.excl("Energy-efficiency or energy-management measure; demand-side, not a supply-chain or deployment instrument for these cells",
          [4469, 8166, 64, 601, 177, 579, 891, 246, 1460, 1251, 931, 967, 389])
pams.excl("Consumer fuel-price subsidy paid through wholesalers; the gasoline subsidy ended with the provisional tax rate at end-2025 (verify)", [7516])
pams.excl("Gas utility regulation; not aimed at a constraint in the gas profiles", [10943])
pams.excl("Old, superseded or ended programme (RPS law replaced by the FIT in 2012, 1997 new-energy law, 2003 operator support, 1995 wind field tests, "
          "green investment tax)", [2370, 2472, 3436, 2372, 2369, 167])
pams.excl("Prefectural pilot exchange; a trial, not an instrument", [12364])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("JPN-ECONSEC-BATTERY", [163281, 163279])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [162724, 163102, 162728])

if __name__ == "__main__":
    nipo.run(sys.argv[1], "Entry ID", sys.argv[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(sys.argv[2], "policy_id", sys.argv[3] + "/pams_screen.csv", "policy_id", title_col="title")
