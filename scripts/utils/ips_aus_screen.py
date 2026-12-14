"""Australia set: screen the Australia GTA NIPO measures (counted, in force, linked to cells of the 11 headline technologies;
185 in the October 2026 extract) and the IEA PAMS candidates for Australia (130) into programme records of
data/reference/industrial_policy/aus/records.yml or exclusions with a reason. Anything left prints as UNASSIGNED.

Inputs: the CSVs written by scripts/utils/ips_us_pilot_nipo_extract.R (OPSI_IPS_ISO3=AUS) and
scripts/utils/ips_us_pilot_pams_extract.R (OPSI_IPS_PAMS_COUNTRY=Australia), with OPSI_IPS_TECHS set to the 11 technologies.
Outputs: data/reference/industrial_policy/aus/{nipo_screen.csv,pams_screen.csv}.

Usage: python scripts/utils/ips_aus_screen.py <nipo_titles.csv> <pams_candidates.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

CEFC = [120746, 133219, 133139, 133574, 157044, 157043, 138870, 61206, 61210, 61526, 61605, 61203, 61201, 61609, 61207, 62314, 62554, 62233,
        62282, 61204, 72183, 69438, 72757, 78638, 61222, 61224, 61230, 70715, 72020, 71669, 61607, 61202, 61218, 61200, 61205, 61232, 77845]

nipo = Screen()
nipo.fold("AUS-ADCVD-SILICON-METAL", [18042, 18089])
nipo.fold("AUS-ADCVD-CABLES", [62414, 62416])
nipo.fold("AUS-SOLAR-SUNSHOT", [134540, 145463])
nipo.fold("AUS-ARENA-RDD", [105478, 157121, 150574, 100847, 137504, 143281, 154761, 121182])
nipo.fold("AUS-ARENA-STORAGE", [132189, 134261, 150114])
nipo.fold("AUS-CEFC", CEFC)
nipo.fold("AUS-REWIRING-THE-NATION", [120626])
nipo.fold("AUS-NRFC", [148426, 152296, 151159])
nipo.fold("AUS-CRITICAL-MINERALS-FINANCE", [134441, 134539, 116449, 152102, 145878, 135535, 138468])
nipo.fold("AUS-CRITICAL-MINERALS-GRANTS", [139224, 102561, 102771, 103065, 108767, 108768])
nipo.fold("AUS-WA-LITHIUM-SUPPORT", [141141, 141142])
nipo.fold("AUS-ALUMINIUM-SUPPORT", [153919, 153926, 158573, 143284])
nipo.fold("AUS-QLD-MANUFACTURING", [138578, 144426, 139811, 141676, 121730])
nipo.fold("AUS-REFINERY-PRODUCTION-PAYMENT", [88416])
nipo.fold("AUS-FUEL-SECURITY-FACILITY", [155032, 155832, 155833, 155834, 155835, 157086, 157908, 157910, 158429, 158808, 158841])
nipo.fold("AUS-POWERING-THE-REGIONS", [139026])
nipo.fold("AUS-HOME-BATTERIES", [68736])
nipo.excl_title("Tariff Concession Order: removes duty where no Australian substitute is made; a liberalising measure, not support for the cell",
                r"Tariff Concession Order")
nipo.excl("Building or structural steel and aluminium products sharing HS codes (extrusions, hollow sections, framing, studs, racking, wire rope)",
          [59031, 150029, 140926, 146551, 59033, 15005, 78564, 78565, 16168, 56878, 140927, 146552, 58576, 57343, 57535])
nipo.excl("Not one of the 11 technologies (quantum computing; renewable diesel)", [153918, 156562])
nipo.excl("General skilled-migration change; not a cell instrument", [60585])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("AUS-NRFC", [152444, 142408])
nipo.fold("AUS-REFINERY-PRODUCTION-PAYMENT", [131162, 143213, 143301, 106152])
nipo.fold("AUS-ARENA-RDD", [152726, 120671])
nipo.fold("AUS-DRIVING-THE-NATION", [140515, 117610])
nipo.fold("AUS-BATTERY-BREAKTHROUGH", [156965])
nipo.fold("AUS-CRITICAL-MINERALS-GRANTS", [120447, 103059, 116043])
nipo.fold("AUS-CEFC", [151350, 109370, 139233])
nipo.fold("AUS-CRITICAL-MINERALS-FINANCE", [129774, 102421, 101358, 101372, 141186, 134408, 134409, 138681, 138682, 138683, 115146, 101004])
nipo.fold("AUS-COPPER-SMELTER-SUPPORT", [149938, 150055])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [153621, 116448])
nipo.excl("Investment screening or divestment order; not a support instrument", [141555, 141550, 155499, 139738])
nipo.excl("Outside these cells or not specific (mobile reception, aviation, alternative-fuel and aviation-fuel duties, CEFC property and environmental-services finance)",
          [152390, 121114, 17848, 16268, 62029, 62362])
nipo.excl("Transformer duty mostly terminated in the same entry, or an export guarantee whose beneficiary is unclear (verify)", [17996, 146611])

pams = Screen()
pams.fold("AUS-NVES", [8989])
pams.fold("AUS-FMIA-INNOVATION-FUND", [11121, 9501])
pams.fold("AUS-BATTERY-BREAKTHROUGH", [10193])
pams.fold("AUS-DRIVING-THE-NATION", [11400, 7943, 10605, 1969])
pams.fold("AUS-EV-FBT-EXEMPTION", [7942])
pams.fold("AUS-GUARANTEE-OF-ORIGIN", [11222, 11568, 11688])
pams.fold("AUS-STATE-H2", [11687, 5701, 11709, 12214])
pams.fold("AUS-HYDROGEN-HEADSTART", [12217, 6710])
pams.fold("AUS-CIS", [10095])
pams.fold("AUS-COMMUNITY-ENERGY", [7936, 7937])
pams.fold("AUS-HOME-BATTERIES", [5686, 5687])
pams.fold("AUS-GAS-SUPPLY-INTERVENTIONS", [6748])
pams.fold("AUS-KURRI-KURRI", [6997, 11701])
pams.fold("AUS-CLEAN-ENERGY-WORKFORCE", [8254, 8259])
pams.fold("AUS-DER-STANDARDS", [6103])
pams.fold("AUS-STATE-ENERGY-AGREEMENTS", [6312, 6579, 6002])
pams.fold("AUS-NEM-MARKET-RULES", [6573])
pams.fold("AUS-OFFSHORE-WIND-ACT", [6584])
pams.fold("AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER", [6578])
pams.fold("AUS-SAFEGUARD-MECHANISM", [5689, 1713])
pams.fold("AUS-RET", [2561, 2387, 3558])
pams.fold("AUS-STATE-RENEWABLE-AUCTIONS", [5685, 5688])
pams.fold("AUS-ARENA-RDD", [2952, 3557, 11382, 11536, 3319, 6563, 6552])
pams.fold("AUS-CEFC", [6171, 5901, 2956])
pams.fold("AUS-CRITICAL-MINERALS-GRANTS", [8377])
pams.excl("Umbrella act, budget or package; its instruments are recorded separately (Future Made in Australia Act, Powering Australia, budgets)",
          [10198, 9498, 6965, 7935])
pams.excl("Strategy, plan or roadmap implemented through instruments recorded elsewhere", [11214, 5693, 5702, 6413, 8311, 2428])
pams.excl("Trade agreement, international partnership or declaration; partnerships are scored by the partnership framework",
          [12454, 8522, 8306, 6308, 6818, 6701, 9131, 9132, 9133, 8558, 8567, 9126, 8539, 8624, 9125, 9895])
pams.excl("Tariff removal on batteries and panels; a liberalising measure, not support for the cell", [10005, 10007])
pams.excl("Energy-efficiency, building or appliance measure; demand-side, not a supply-chain or deployment instrument for these cells",
          [8497, 7938, 7736, 6345, 4514, 594, 4513, 1635, 69, 119, 733, 1363, 4462, 4862, 5307, 800, 4293, 4472, 804, 1436, 4778, 6577])
pams.excl("Carbon capture or coal R&D; not one of the 11 technologies", [7697, 5393])
pams.excl("Reporting rule or general petroleum, gas or mining regulation (safety, conduct, tenure)", [5055, 5056, 5072, 5070, 5082, 5063, 5060,
          5069, 5074, 8298, 7715, 8294])
pams.excl("Old, ended or small programme (2012 scaling-up programme, closed state feed-in tariffs, Daintree microgrid, low-income trials, "
          "EnergyCard, remote reliability fund, fleet and ACT budget items, fuel label, waste export bans)",
          [2995, 2760, 2761, 7060, 6576, 5690, 2161, 6574, 4086, 4069, 396, 10131, 1954])

if __name__ == "__main__":
    nipo.run(sys.argv[1], "Entry ID", sys.argv[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(sys.argv[2], "policy_id", sys.argv[3] + "/pams_screen.csv", "policy_id", title_col="title")
