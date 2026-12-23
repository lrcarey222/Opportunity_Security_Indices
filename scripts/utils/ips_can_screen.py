"""Canada set: screen the Canada GTA NIPO measures (counted, in force, linked to cells of the 11 headline technologies;
164 in the October 2026 extract) and the IEA PAMS candidates for Canada (131) into programme records of
data/reference/industrial_policy/can/records.yml or exclusions with a reason. Anything left prints as UNASSIGNED.

Inputs: the CSVs written by scripts/utils/ips_us_pilot_nipo_extract.R (OPSI_IPS_ISO3=CAN) and
scripts/utils/ips_us_pilot_pams_extract.R (OPSI_IPS_PAMS_COUNTRY=Canada), with OPSI_IPS_TECHS set to the 11 technologies.
Outputs: data/reference/industrial_policy/can/{nipo_screen.csv,pams_screen.csv}.

Usage: python scripts/utils/ips_can_screen.py <nipo_titles.csv> <pams_candidates.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("CAN-ADCVD-OCTG-PIPE", [13702, 20521, 16522, 88301, 18628, 18827, 19304, 57374, 17168, 85432, 16523, 57910])
nipo.fold("CAN-ADCVD-TRANSFORMERS", [85429, 16340])
nipo.fold("CAN-ADCVD-WIND-TOWERS", [117746, 144816])
nipo.fold("CAN-ADCVD-SILICON-METAL", [16974, 145924])
nipo.fold("CAN-ADCVD-CABLES", [153554, 153555])
nipo.fold("CAN-BATTERY-PRODUCTION-SUBSIDIES", [119955, 119957, 121322, 121323, 130325, 130323])
nipo.fold("CAN-SIF-EV-SUPPLY-CHAIN", [120315, 155018, 149263, 158098, 112539, 154639, 109937, 142725, 134132, 142858, 142859, 107061, 107060,
                                      103090, 103091, 103096, 103097, 100808, 114388])
nipo.fold("CAN-CANADA-GROWTH-FUND", [154405, 154406, 145270, 145152, 153239, 152023, 155451])
nipo.fold("CAN-CIB", [153787, 146363, 143540])
nipo.fold("CAN-CRITICAL-MINERALS-PROGRAMS", [150342, 141565, 142811, 143574, 153389, 143673])
nipo.fold("CAN-QUEBEC-BATTERY-MINERALS", [120516, 140864])
nipo.fold("CAN-ALUMINIUM-SUPPORT", [120529, 155996])
nipo.fold("CAN-GRID-EQUIPMENT-SUPPORT", [139467, 139436])
nipo.fold("CAN-STEEL-PIPE-SUPPORT", [155887, 155798])
nipo.fold("CAN-EDC-OIL-GAS", [112996, 113000, 113047, 113038, 122453, 112866, 112943])
nipo.fold("CAN-PIPELINE-SUPPORT", [122411, 112952])
nipo.fold("CAN-METHANE", [151094])
nipo.fold("CAN-CLEANBC-INDUSTRY-FUND", [108694, 148808, 148809, 148810, 148811, 134173, 134251])
nipo.fold("CAN-LNG-SUPPORT", [148064, 64858])
nipo.fold("CAN-ALBERTA-TIER", [154019])
nipo.fold("CAN-PROVINCIAL-H2", [129745, 129746])
nipo.fold("CAN-AUTO-REMISSION", [150111, 150112])
nipo.fold("CAN-ZETF", [122414, 122426])
nipo.excl("Northvolt filed for bankruptcy (2025) and the Quebec plant was abandoned; Umicore paused its Ontario plant (2024); Lion Electric "
          "entered insolvency (2024) (verify)", [129122, 129125, 129126, 129128, 129508, 129514, 121507, 121516])
nipo.excl("EDC finance for Canadian investors' assets abroad or foreign export deals; supports outward investment, not the domestic cell",
          [122514, 122516, 122556, 113271, 122447, 122511, 122526, 122563, 122478, 122493, 122551, 122550, 122498, 122490, 122538, 122559, 113706,
           113695, 113430, 113630, 122488, 122537, 113551, 122489, 113548, 122513, 122546, 113515, 113428, 113531, 122529, 122456, 112980, 122422])
nipo.excl("Building and structural products sharing HS codes (wall modules, steel grating, steel racks)", [16484, 15549, 85431, 154650, 154651])
nipo.excl("Not one of the 11 technologies (aerospace, robotics, semiconductors and photonics, windows, renewable diesel, synthetic fuels, "
          "renewable natural gas, petrochemicals, carbon capture)", [157782, 152286, 152287, 101854, 101852, 150040, 149637, 155209, 142730, 158971,
          62713, 70395, 15201, 15200, 138380, 138431])
nipo.excl("Naval and coast-guard shipbuilding procurement", [15845, 20441, 143732])
nipo.excl("Ontario FIT domestic-content rule, ended after the 2013 WTO ruling", [19832])
nipo.excl("Investment-review conditions on one acquisition (Glencore-Teck coal)", [138267, 138266])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("CAN-CIB", [131502])
nipo.fold("CAN-CRITICAL-MINERALS-PROGRAMS", [150340])
nipo.fold("CAN-LNG-SUPPORT", [144069, 162686])
nipo.fold("CAN-SIF-EV-SUPPLY-CHAIN", [162688, 162687, 161352])
nipo.fold("CAN-CANADA-GROWTH-FUND", [145096, 145097])
nipo.fold("CAN-ALUMINIUM-SUPPORT", [161726, 161727])
nipo.fold("CAN-SMR-SUPPORT", [103208])
nipo.fold("CAN-NUCLEAR-EXPORT-FINANCE", [123126])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [122474, 113310, 122491, 113474, 113568, 113424, 113612])
nipo.excl("Investment screening, divestment or dissolution order; not a support instrument", [143751, 111594, 136768])
nipo.excl("Outside these cells (shipbuilding and shipyards, renewable fuels, quantum, broadcast video, oil-sands tailings remediation, provincial climate fund)",
          [147904, 147905, 133709, 136476, 159718, 149192, 159352, 120508, 146127, 150001])
nipo.excl("Retaliatory tariff on US automobiles; trade dispute, not a cell instrument", [144315])

pams = Screen()
pams.fold("CAN-CLEAN-TECH-ITC", [9637])
pams.fold("CAN-CTM-ITC", [7963])
pams.fold("CAN-SUSTAINABLE-JOBS", [11159])
pams.fold("CAN-ONTARIO-BILL5", [11342])
pams.fold("CAN-CRITICAL-MINERALS-PROGRAMS", [7257])
pams.fold("CAN-PROVINCIAL-H2", [11580, 11784])
pams.fold("CAN-BC-MAJOR-PROJECTS", [12085])
pams.fold("CAN-SMR-SUPPORT", [11164, 5964, 11452])
pams.fold("CAN-CANADA-GROWTH-FUND", [7965])
pams.fold("CAN-ZEV-MANDATES", [1976])
pams.fold("CAN-ZETF", [11799])
pams.fold("CAN-CIB", [11578, 5863, 11783, 5977, 5867])
pams.fold("CAN-SIF-EV-SUPPLY-CHAIN", [6461, 5862])
pams.fold("CAN-ALUMINIUM-SUPPORT", [6543])
pams.fold("CAN-ALBERTA-TIER", [7165])
pams.fold("CAN-ZEVIP", [11550, 11796, 4825, 1817, 4823, 5960, 6187, 5030])
pams.fold("CAN-METHANE", [5046, 5154, 5283, 5487, 7160, 8917])
pams.fold("CAN-QUEBEC-BATTERY-MINERALS", [5962])
pams.fold("CAN-PIPELINE-SUPPORT", [5963])
pams.fold("CAN-CLEANBC-INDUSTRY-FUND", [8590])
pams.fold("CAN-COAL-PHASEOUT", [5395])
pams.fold("CAN-PROVINCIAL-RPS", [3565, 2903, 2904, 3564])
pams.fold("CAN-NRCAN-RDD", [6666, 5874])
pams.fold("CAN-IZEV", [5013, 3891])
pams.fold("CAN-CARBON-PRICING", [3893])
pams.fold("CAN-CCA-CLEAN-ENERGY", [2045, 622])
pams.excl("Strategy, plan, roadmap or budget implemented through instruments recorded elsewhere", [8331, 12165, 12370, 12164, 10176, 5997, 8200,
          3892, 23, 1409])
pams.excl("Trade agreement, international partnership or declaration; partnerships are scored by the partnership framework",
          [8415, 7348, 7767, 10000, 8558, 8597, 9875, 8568, 11161, 7847])
pams.excl("Energy-efficiency, building, appliance or heating measure; demand-side, not a supply-chain or deployment instrument for these cells",
          [4459, 6323, 6541, 11076, 5420, 5917, 6049, 6190, 4458, 546, 3896, 855, 535, 415, 1456, 1505, 4871, 8, 6655, 4600, 4603, 4873, 4870, 680,
           7711, 1503, 540, 3897])
pams.excl("Carbon capture and storage; not one of the 11 technologies", [7691, 5396, 8280])
pams.excl("Reporting rule or general drilling, safety or mining regulation", [5044, 5141, 5047, 8287])
pams.excl("General, small, ended or dissolved programme (Low Carbon Economy Fund streams, Indigenous Leadership Fund, Halifax transit, "
          "rural and remote diesel replacement, SDTC (dissolved 2025), women in cleantech, Saskatchewan generation partners, Impact Canada, BC ICE "
          "Fund, Green Municipal Fund, Ontario FIT (closed 2017), smart meters, codes and standards, Green Levy, old programmes; verify)",
          [9529, 9374, 6722, 5870, 8268, 5918, 7096, 7159, 11387, 11587, 530, 2789, 6525, 4824, 1855, 1337, 1786, 3886, 1792, 1133, 1179, 6287, 5961,
           6463])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("CAN-CIB", [163399])
nipo.excl("Federal and Ontario support for Ford's Oakville Assembly Complex, retooled for Super Duty pickups since 2024; not EV production (verify)", [162940, 162941])

if __name__ == "__main__":
    nipo.run(sys.argv[1], "Entry ID", sys.argv[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(sys.argv[2], "policy_id", sys.argv[3] + "/pams_screen.csv", "policy_id", title_col="title")
