"""Brazil set: screen the Brazil GTA NIPO measures (172 linked to the 11 technologies in the October 2026 extract) and the
IEA PAMS candidates for Brazil (66) into programme records of data/reference/industrial_policy/bra/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_bra_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("BRA-ADCVD-PIPES", [15532, 18084, 15643, 16586])
nipo.fold("BRA-ADCVD-GRID-INPUTS", [14215, 62423])
nipo.fold("BRA-BNDES-RENEWABLES-LC", [101043, 101035, 83574, 69385, 86138, 82311, 83555, 79719, 80389, 85110, 86059, 78251, 20088, 86054, 78719, 69287,
                                      111444, 78250, 69387, 117483, 116798, 132321, 115568, 115569, 115571, 139299, 139300, 109340, 19082])
nipo.fold("BRA-TARIFFS-CLEANTECH", [145605, 145606, 140878, 138506, 155584, 156316, 19896, 121522, 121523])
nipo.fold("BRA-MOVER", [147936, 147939, 143951, 151896, 150345, 133180, 145925, 140441, 133859])
nipo.fold("BRA-FINEP-ENERGY-INNOVATION", [107593, 131187, 131186, 120254, 120253])
nipo.fold("BRA-CRITICAL-MINERALS-FINANCE", [136925, 159798, 150841, 101663])
nipo.fold("BRA-BNDES-BATTERY-MFG", [153725, 152523])
nipo.fold("BRA-EBUS-PROCUREMENT", [141203, 141158, 136449])
nipo.fold("BRA-NUCLEAR-FUEL-CYCLE", [143653])
nipo.fold("BRA-PADIS", [118817])
nipo.fold("BRA-BNDES-EXIM", [149259])
nipo.excl_title("General tariff mechanism (ex-tarifario lists, auto parts not made locally, capital goods, IT and telecom goods) lowering duties on "
                "goods not produced in Brazil; not targeted at these technologies",
                r"[Ee]x-[Tt]ar|auto.?parts|capital goods|IT and [Tt]elecom|[Aa]uto parts")
nipo.excl("Tariff change on steel, chemicals or other products sharing HS codes; not targeted at these technologies",
          [129185, 133316, 62195, 153189, 153600, 156946, 155002, 152099, 150719, 154184, 69147, 81000, 17131, 17868, 19026])
nipo.excl("Anti-dumping on a product outside these cells (vehicle CNG cylinders) or a suspension of duties", [80502, 82886])
nipo.excl("Telecom, IT, semiconductor or AI firm finance; not these cells", [115504, 120255, 134149, 100933, 154746, 133849, 117481, 158962])
nipo.excl("Firm finance outside these cells (steel, holding company, e-bikes, motorcycles, airlines, used-oil re-refining, biofuels centre, "
          "digital transformation, diesel bus exports)", [150851, 151675, 116354, 69236, 151025, 148960, 158848, 139830, 147832, 153920, 150344])
nipo.excl("General public-procurement margin of preference; not targeted", [16380])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("BRA-BNDES-RENEWABLES-LC", [128652, 128674, 128664, 128658, 128662, 128708, 128716, 128720, 128660, 128706, 128714, 128718, 128654, 128668,
                                      128670, 128666, 128656, 128672, 128830, 129014, 117484])
nipo.fold("BRA-TRANSMISSION-AUCTIONS", [128738, 128758, 128754])
nipo.fold("BRA-PETROBRAS-STATE", [60238])
nipo.fold("BRA-TARIFFS-CLEANTECH", [103157, 146811])
nipo.fold("BRA-MOVER", [161311])
nipo.fold("BRA-REPETRO", [69665, 58872])
nipo.excl("Outside these cells or general (auto glass, auto parts, tankers, offshore and fleet vessels, aviation fuel, biomethane, farm machinery, semiconductors, "
          "a terminated ferrite-magnet duty)", [13591, 15350, 17830, 136778, 162271, 103217, 162178, 151027, 160366, 161215, 153529])
nipo.excl("Loans to power-market accounts, traders or unidentified holdings (CCEE, EDP Trading, Rdve); not cell instruments", [123319, 128704, 123318])
nipo.excl("Export tax on crude and diesel; a fiscal measure working against the cell", [153535])

pams = Screen()
pams.fold("BRA-BNDES-RENEWABLES-LC", [8044, 8046, 7021])
pams.fold("BRA-TARIFFS-CLEANTECH", [8596])
pams.fold("BRA-PATEN", [10899])
pams.fold("BRA-HYDROGEN-LAW", [12362, 11589])
pams.fold("BRA-ANGRA3", [9177, 9303, 6717])
pams.fold("BRA-DG-NET-METERING", [6844, 3431, 6846])
pams.fold("BRA-COAL-JUST-TRANSITION", [6845])
pams.fold("BRA-GAS-MARKET-OPENING", [6360])
pams.fold("BRA-STRATEGIC-MINERALS-POLICY", [7316, 7633])
pams.fold("BRA-EV-CHARGING-RULES", [4407])
pams.fold("BRA-BATTERY-TAKEBACK", [7235])
pams.fold("BRA-ENERGY-AUCTIONS", [2798, 3429, 2299])
pams.fold("BRA-FUNDO-CLIMA", [9486, 6658])
pams.fold("BRA-REIDI", [9468])
pams.excl("Strategy, plan, proposal or umbrella programme implemented through instruments recorded elsewhere",
          [10905, 10622, 9302, 11371, 8269, 2918, 5432, 1758, 10336])
pams.excl("Trade agreement", [8540, 8592, 8586, 8591, 8594, 8560, 8595, 8585])
pams.excl("Energy-efficiency, access, biofuels, social or old measure", [9740, 7584, 6152, 2601, 6158, 4408, 1742, 1747, 1626, 8265, 6521, 10186, 4463,
          394, 6659, 6661, 9790, 1383, 1757, 6266])
pams.excl("General environmental licensing or power-sector reform; not targeted", [5433, 5419, 5431, 6155])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("BRA-ADCVD-PIPES", [150672])
nipo.fold("BRA-FUNDO-CLIMA", [163201, 163202])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
