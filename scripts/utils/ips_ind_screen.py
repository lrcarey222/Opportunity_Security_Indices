"""India set: screen the India GTA NIPO measures (175 linked to the 11 technologies in the October 2026 extract) and the
IEA PAMS candidates for India (102) into programme records of data/reference/industrial_policy/ind/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_ind_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("IND-PLI-SOLAR", [85513, 85503, 108839, 108838, 131163, 131164, 131165, 131166, 131167, 131168, 131169, 131170])
nipo.fold("IND-LOCAL-CONTENT-POWER", [77961, 13891, 20634, 20633, 148433, 156072, 98949, 14836, 55816, 55798, 141408, 149839, 141298, 155984, 154237,
                                      159186])
nipo.fold("IND-BCD-SOLAR-POWER", [120932, 111245, 152384, 100450])
nipo.fold("IND-BATTERY-INPUT-DUTY", [143027, 157414])
nipo.fold("IND-EV-PMP-TARIFFS", [70959, 70975, 84933])
nipo.fold("IND-PLI-AUTO", [151743, 151744, 151745, 151746, 151747, 151748, 151749])
nipo.fold("IND-SPMEPCI", [134270, 134348])
nipo.fold("IND-PM-EDRIVE", [119741])
nipo.fold("IND-REPM-SCHEME", [150957, 150958])
nipo.fold("IND-ECMS", [144194, 145026, 150191])
nipo.fold("IND-STATE-EV-POLICIES", [98770, 98772, 121329])
nipo.fold("IND-NIIF", [158304, 157568])
nipo.fold("IND-ADCVD-CLEAN-TECH-INPUTS", [79949, 144947, 121000, 140280, 81281, 129466, 19407, 63099, 80494])
nipo.fold("IND-ADCVD-PIPES", [158413, 101103, 20487, 63100])
nipo.fold("IND-ADCVD-MET-COKE", [13760, 149365])
nipo.fold("IND-MINERAL-EXPORT-CONTROLS", [62569, 19077, 56309, 154622])
nipo.fold("IND-COMMERCIAL-COAL-MINING", [112047])
nipo.fold("IND-EV-CHARGING", [116337])
nipo.excl_title("Semiconductor programme (India Semiconductor Mission, state semiconductor policies)", r"[Ss]emiconductor|fabs")
nipo.excl_title("Railway or metro procurement local-content preference (rail electrification and civil works); not these cells",
                r"[Rr]ailway|Metro|railway line|road over|foot-over|Kavach|traction|tunnel ventilation|interlocking|OHE")
nipo.excl("Trade remedy on a product outside the 11 technologies sharing HS codes (USB drives, fluoroelastomers, PVC, zeolite, measuring tapes)",
          [18291, 60136, 18366, 18505, 60144, 18614])
nipo.excl("Railway line and works procurement with local-content preference; not these cells", [159515, 155723])
nipo.excl("Defence procurement or import ban", [84198, 139951, 139952, 159746, 146581, 79597, 120766, 156694])
nipo.excl("Electronics phased manufacturing, laptops, tablets or general customs changes; not these cells", [101130, 101139, 101140, 57675, 60737, 100474,
          84033, 19129, 18419, 121014, 138668, 138713, 101208, 115825, 152490, 100438])
nipo.excl("Budget allocation entry; its schemes are recorded separately", [152544, 138053, 143045, 152537, 121252, 143043, 135545])
nipo.excl("Not one of the 11 technologies or a general measure (biofuels, input-output norms, fuel surcharge, dredges, small hydro, coal-import "
          "monitoring, general export incentives, line of credit abroad)", [103829, 103828, 134758, 133649, 133648, 100442, 16882, 153704, 84167, 133161,
          133164, 102030])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("IND-ADCVD-CLEAN-TECH-INPUTS", [18292])
nipo.fold("IND-BATTERY-WASTE-RULES", [162511])
nipo.fold("IND-BESS-VGF", [162302, 162303, 122820])
nipo.fold("IND-NCMM", [162301, 148937, 148938])
nipo.fold("IND-PM-EDRIVE", [161573, 161575])
nipo.fold("IND-LOCAL-CONTENT-POWER", [160903, 161963, 162009, 148636, 156161, 162028, 161609, 155619, 141407, 152337, 159205, 161567, 148434, 148632,
                                      161946, 161947])
nipo.fold("IND-ADCVD-MET-COKE", [122836])
nipo.excl("Budget allocation entry; its schemes are recorded separately", [117018, 138060, 129853, 135507, 143125])
nipo.excl("Refined-fuel export duty, domestic-sale rule, fuel price compensation or petroleum customs change; fiscal or price measures",
          [162857, 162860, 104809, 109569, 156221, 62522, 63227, 111582])
nipo.excl("Line of credit to another country or finance abroad", [101201, 103388, 101200, 103386, 104247])
nipo.excl("Railway, defence, shipbuilding, hydropower, water, road, space or diesel-supply procurement; not these cells",
          [149530, 149531, 149532, 149534, 149535, 161622, 161580, 161725, 161420, 161695, 131810, 161918, 161902, 131436, 161241, 162003, 159545, 161765])
nipo.excl("Oil-sector procurement preference for casing pipe (verify; no oil-equipment record)", [160853])

pams = Screen()
pams.fold("IND-PM-EDRIVE", [10886, 4562, 6132, 5919])
pams.fold("IND-SIGHT-ELECTROLYSER", [11760, 11794])
pams.fold("IND-SIGHT-H2-PRODUCTION", [11749, 11792, 12346, 11772, 12022])
pams.fold("IND-H2-REFINERY-TENDERS", [11908])
pams.fold("IND-ISTS-WAIVER", [9341, 11804, 6723])
pams.fold("IND-BESS-VGF", [9342])
pams.fold("IND-GREEN-ENERGY-CORRIDOR", [7877])
pams.fold("IND-RDSS", [6130])
pams.fold("IND-BCD-SOLAR-POWER", [6167])
pams.fold("IND-COMMERCIAL-COAL-MINING", [6125])
pams.fold("IND-PLI-ACC", [6131])
pams.fold("IND-EV-CHARGING", [5023, 7749, 5371, 1804])
pams.fold("IND-PM-KUSUM", [7894])
pams.fold("IND-RE-AUCTIONS", [3988, 3920, 2808])
pams.fold("IND-HELP-OALP", [7802])
pams.fold("IND-STATE-RE-POLICIES", [3400, 3401, 3767, 3703, 3704, 3705, 3753, 3757, 3760, 3748, 3750, 3762, 3766, 3755, 3756, 3968, 3715, 2717, 3403])
pams.fold("IND-RPO", [2655])
pams.fold("IND-BATTERY-WASTE-RULES", [12038])
pams.excl("Strategy, plan, umbrella act or study implemented through instruments recorded elsewhere", [6183, 8130, 8243, 6128, 6724, 1614, 7752, 8127,
          1918, 790, 2638, 3747, 1254, 2494, 3415])
pams.excl("Trade agreement or international partnership", [12231, 8830, 8563, 2533])
pams.excl("Energy-efficiency, labelling or lighting programme", [4589, 4580, 4913, 991, 118, 1062, 521, 8277, 1143, 4561, 4576, 461, 126])
pams.excl("Old, small or general measure (discom liquidity and UDAY reforms, mini-grids, solar cities, early incentives, mine safety rules, regulator "
          "act, thermal emission norms with extended deadlines, biogas, skills council, gender project, environment rules)",
          [6129, 845, 3754, 3904, 1606, 2923, 1801, 5520, 10285, 5522, 9613, 3752, 8231, 8176, 5519, 2783, 2546, 2560, 2559])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
