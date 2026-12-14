"""Korea set: screen the Korea GTA NIPO measures (counted, in force, linked to cells of the 11 headline technologies; 58 in the
October 2026 extract) and the IEA PAMS candidates for Korea (83) into programme records of
data/reference/industrial_policy/kor/records.yml or exclusions with a reason. Anything left prints as UNASSIGNED.

Inputs: the CSVs written by scripts/utils/ips_us_pilot_nipo_extract.R (OPSI_IPS_ISO3=KOR) and
scripts/utils/ips_us_pilot_pams_extract.R (OPSI_IPS_PAMS_COUNTRY=Korea), with OPSI_IPS_TECHS set to the 11 technologies.
Outputs: data/reference/industrial_policy/kor/{nipo_screen.csv,pams_screen.csv}.

Usage: python scripts/utils/ips_kor_screen.py <nipo_titles.csv> <pams_candidates.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("KOR-STRATEGIC-TECH-TAX-CREDIT", [144135, 144137])
nipo.fold("KOR-NATIONAL-GROWTH-FUND", [159431, 159433, 154980, 156898])
nipo.fold("KOR-BATTERY-RDD", [132227])
nipo.fold("KOR-BATTERY-POLICY-FINANCE", [117625, 107562])
nipo.fold("KOR-MINERALS-SUPPLY", [108510])
nipo.fold("KOR-POLICY-BANK-CABLES", [153994, 153995])
nipo.fold("KOR-FUTURE-ENERGY-FUND", [135459])
nipo.fold("KOR-KNOC-UPSTREAM", [154577, 154588])
nipo.fold("KOR-NUCLEAR-ECOSYSTEM", [129997])
nipo.fold("KOR-EXPORT-FINANCE", [146464, 121947, 121950, 138314, 137470, 137471, 137472, 154309, 156265, 99672, 158882, 117563])
nipo.fold("KOR-FUEL-EXPORT-RESTRICTIONS", [153810, 154127])
nipo.excl("Finance for Korean firms' overseas plants or the outward US investment fund; supports outward investment, not the domestic cell",
          [153898, 153897, 153896, 108578, 109230, 158987, 144159, 117509, 117508, 140177, 130126, 113928, 122136])
nipo.excl("Semiconductor, AI, display or electronics measure linked through shared HS codes", [136740, 136736, 144560, 144558, 151336, 148903, 136735,
          135469])
nipo.excl("General tariff schedule or rate change; not a targeted measure", [152096, 111135, 68286, 68390])
nipo.excl("Tax relief on imported fuels; consumer price relief, not a cell instrument", [19108])
nipo.excl("Purpose not specific to a cell (industrial carbon-reduction R&D; carbon-neutral transition loan to an energy holding company)", [119418, 108872])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("KOR-EXPORT-FINANCE", [156807])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [161827, 158742, 156862, 151066, 116387, 113927, 117564, 148069, 153894, 153895])
nipo.excl("Semiconductor, AI, shipbuilding or aviation-fuel measure; not these cells", [152386, 161643, 138036, 155469, 160185, 148157, 148217])
nipo.excl("General tariff, consumer fuel-price compensation or regional SME guarantee; not a targeted measure", [158045, 151928, 15349, 108451, 107175])

pams = Screen()
pams.fold("KOR-BATTERY-POLICY-FINANCE", [10629])
pams.fold("KOR-MINERALS-SUPPLY", [8325, 6692])
pams.fold("KOR-EV-PURCHASE-SUBSIDY", [9309, 4107])
pams.fold("KOR-EV-TAX", [1957])
pams.fold("KOR-ECO-VEHICLE-MANDATE", [6381])
pams.fold("KOR-EV-CHARGING", [1830, 1859])
pams.fold("KOR-H2-BIDDING-MARKET", [11673, 11978, 12090, 11656])
pams.fold("KOR-H2-HUBS", [11862, 9350, 7148])
pams.fold("KOR-RPS", [2742, 11100])
pams.fold("KOR-WIND-SOLAR-AUCTIONS", [9112])
pams.fold("KOR-NET-METERING", [4060])
pams.fold("KOR-PUBLIC-BUILDING-RE", [2933])
pams.fold("KOR-RE-CERTIFICATION", [2612])
pams.fold("KOR-BASIC-PLAN-NUCLEAR", [12257, 12343, 12228, 6117])
pams.fold("KOR-EXPORT-FINANCE", [8612, 8969])
pams.fold("KOR-COAL-PHASEDOWN", [6099])
pams.fold("KOR-MINE-REHAB", [8312])
pams.fold("KOR-BATTERY-RECYCLING", [10181])
pams.fold("KOR-TECH-PROTECTION-ACT", [9114])
pams.fold("KOR-OIL-STOCKPILE", [10225])
pams.excl("Strategy, plan, roadmap or vision implemented through instruments recorded elsewhere", [9308, 12208, 12193, 6006, 6237, 4061, 6793, 6937, 9818,
          6894, 5320, 6235, 6236])
pams.excl("Trade agreement, international partnership or declaration; partnerships are scored by the partnership framework",
          [8353, 8522, 7348, 8577, 6617, 8574, 8573, 8572, 8564, 8568, 8569, 8571, 8567, 8566, 8631, 8565, 8563, 8562, 8849, 8545])
pams.excl("Energy-efficiency, labelling or demand-side measure; not a supply-chain or deployment instrument for these cells",
          [73, 373, 4928, 4925, 531, 1402, 4622, 49, 269, 1108])
pams.excl("Electricity tariff freeze; consumer price policy, not a cell instrument", [7637])
pams.excl("Umbrella renewable-energy statute; its instruments (RPS, certification) are recorded separately", [2741])
pams.excl("Old, ended or small programme (2009 import-tax cut, 2011 tax incentives, 1996 residential subsidy, ESS incentive weights ended 2020, "
          "rural RE100 demonstration; verify)", [2720, 2650, 2934, 9351, 9349])

if __name__ == "__main__":
    nipo.run(sys.argv[1], "Entry ID", sys.argv[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(sys.argv[2], "policy_id", sys.argv[3] + "/pams_screen.csv", "policy_id", title_col="title")
