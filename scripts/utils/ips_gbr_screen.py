"""UK set: screen the UK GTA NIPO measures (counted, in force, linked to cells of the 11 headline technologies; 98 in the
October 2026 extract) and the IEA PAMS candidates for the UK (91) into programme records of
data/reference/industrial_policy/gbr/records.yml or exclusions with a reason.

Usage: python scripts/utils/ips_gbr_screen.py <nipo_titles.csv> <pams_candidates.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("UK-ADCVD-SOLAR-BATTERY-INPUTS", [147945, 147948, 146887])
nipo.fold("UK-DRIVE35-ATF", [146890, 121272, 145824, 145822, 148727, 132956, 122872, 148524, 130042, 130043, 130044, 151653, 150297, 104472,
                             115972, 115973, 115974])
nipo.fold("UK-UKEF-AUTO", [149541, 103339, 149022, 121035, 121033])
nipo.fold("UK-NATIONAL-WEALTH-FUND", [159976, 122994, 149655, 149657, 139778])
nipo.fold("UK-LDES", [151051, 159070, 129707, 129935])
nipo.fold("UK-WIND-GRID-MFG", [136927, 112116, 112117, 131185, 134116, 153454])
nipo.fold("UK-NUCLEAR-FUEL", [131849, 138427])
nipo.fold("UK-SMR-PROGRAMME", [155729])
nipo.fold("UK-CRITICAL-MINERALS", [119932])
nipo.fold("UK-H2-SUPPORT", [112401])
nipo.fold("UK-UKEF-ENERGY-EXPORTS", [121110, 148664, 145938, 138855])
nipo.excl("Trade remedy on a product outside the 11 technologies sharing HS codes (steel ropes, aluminium extrusions, biodiesel, hot-rolled "
          "steel, e-bikes)", [120148, 120147, 86530, 141823, 81137, 83776, 104750, 103118, 146894, 103145, 141811, 81153, 146896, 120156, 120158])
nipo.excl("Britishvolt entered administration (2023); project abandoned", [100858])
nipo.excl("Biomethane (Green Gas Support Scheme); renewable gas, not the fossil gas chain", [151693, 151696, 151692, 151698, 151695, 151701, 151699,
          151697, 151700, 151694, 151691])
nipo.excl("Steel public-procurement guidance and defence forgings; not specific to these cells", [72002, 136848, 122852, 122850, 122851])
nipo.excl("Not one of the 11 technologies (maritime, agri-tech, self-driving, chips, aero-engines, marine energy, emergency vehicles, "
          "construction equipment, rail, venture capital)", [153468, 154136, 122817, 154137, 104253, 137961, 138885, 121026, 153467, 104842, 106174,
          148257, 148666, 138798, 155707])
nipo.excl("UKEF support for a UK developer's projects abroad; outward investment", [148690])
nipo.excl("Import licensing of nuclear materials (safeguards); not support for the cell", [83605])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("UK-LDES", [136267])
nipo.fold("UK-NATIONAL-WEALTH-FUND", [138488])
nipo.fold("UK-DRIVE35-ATF", [146891])
nipo.fold("UK-UKEF-ENERGY-EXPORTS", [148693, 145853, 148253])
nipo.excl("UKEF support for projects abroad or exports outside these cells (ports, bridges, dams, construction equipment, foreign solar and wind farms)",
          [154116, 145930, 104852, 138817, 148680, 148678, 145776])
nipo.excl("Outside these cells (engine oils, wafer fab, aviation fuel, materials R&D, retail energy supplier bailout)", [141824, 130082, 161823, 160489, 100153])

pams = Screen()
pams.fold("UK-CFD", [3413, 6932, 3414])
pams.fold("UK-LDES", [10922, 11301, 11581])
pams.fold("UK-DRIVE35-ATF", [11115, 5413, 5924])
pams.fold("UK-EV-CHARGING", [11312, 8050, 1819, 1797, 1922, 4250, 1974, 6825, 8000, 4075, 1892, 11314])
pams.fold("UK-ZEV-MANDATE", [6247])
pams.fold("UK-H2-SUPPORT", [11943, 12226])
pams.fold("UK-VAT-RELIEF", [7676, 18])
pams.fold("UK-METHANE", [7833, 5273])
pams.fold("UK-RIIO-NETWORKS", [6010])
pams.fold("UK-OIL-GAS-LICENSING", [5847, 5846])
pams.fold("UK-FUEL-STOCKS", [10643])
pams.fold("UK-EU-EV-ROO", [10504])
pams.excl("Strategy, plan, roadmap or consultation implemented through instruments recorded elsewhere", [11323, 11989, 12140, 12142, 6246, 5921,
          5922, 5923, 5925 if False else 5926, 5927, 5928, 5929, 8261, 5384, 8471, 8468, 2784])
pams.excl("Trade agreement or international partnership", [7348, 7767, 5983, 8561, 8574, 8893, 9269, 9332, 9999, 10000])
pams.excl("Carbon capture and storage; not one of the 11 technologies", [7690, 5354, 5386, 5387, 5943])
pams.excl("Industrial decarbonisation, maritime, aviation, AI or generic R&D programme; not specific to these cells", [6410, 11712, 8525, 11613,
          6277, 6678, 9836, 5423])
pams.excl("Energy-efficiency, buildings, heat, smart-meter, permitting or safety measure; not a supply-chain or deployment instrument for these cells",
          [9096, 4719, 888, 1330, 865, 7570, 5274, 5276, 6366, 863])
pams.excl("Closed or ended scheme (Renewable Heat Incentive, Renewables Obligation closed to new capacity 2017, Low Carbon Buildings, bio-energy "
          "grants, Energy Acts 2004/2008, EV excise exemption ended April 2025; verify)", [2916, 2401, 1485, 2293, 2132, 189, 143, 1084])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("UK-NATIONAL-WEALTH-FUND", [162810])
nipo.fold("UK-UKEF-AUTO", [163401, 163402])
nipo.fold("UK-UKEF-ENERGY-EXPORTS", [163413])

if __name__ == "__main__":
    nipo.run(sys.argv[1], "Entry ID", sys.argv[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(sys.argv[2], "policy_id", sys.argv[3] + "/pams_screen.csv", "policy_id", title_col="title")
