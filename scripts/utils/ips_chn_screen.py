"""China set: screen the China GTA NIPO measures (425 linked to the 11 technologies in the October 2026 extract; 308 of them are
annual "government subsidies for listed company X" entries taken from company reports) and the IEA PAMS candidates for the
People's Republic of China (127) into programme records of data/reference/industrial_policy/chn/records.yml or exclusions
with a reason. Listed-company subsidies are grouped by the company's main business (title regexes below).

Usage: python scripts/utils/ips_chn_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

LC = r"listed company .*?(?:"
BATTERY = (r"Aima|BYD|Byd|Easpring|Btr New|Chengxin|Eve Energy|Ganfeng|Gem Co|Gotion|Tinci|Henan Yicheng|Hunan Yuneng|Jiangsu Dingsheng|Nanya New|"
           r"Ronbay|Shanshan|Nuode|Putailai|Sichuan Yahua|Sinomine|Sunwoda|Xtc New|Narada|Beiqi Foton|CMOC|China Northern Rare Earth|Shenghe|"
           r"Jl Mag|Zhong Ke San Huan|Xiamen Tungsten|Sinosteel New|Founder Motor|Broad-Ocean|Inovance|Enpower|Bozhon)")
SOLAR = (r"CSI Solar|Flat Glass|Hongyuan Green|Hoshine|Ja Solar|Jinko|Jolywood|LONGi|Aiko Solar|Tcl Zhonghuan|Trina|Triumph New|Gaoce|Akcome|"
         r"Sungrow|GoodWe|SolaX)")
GRID = r"China XD|Sieyuan|TBEA|Chint|Tgood|Zhongtian|QiFan|Hengdian|Sanxing Medical|Hongfa|Wolong)"
WIND = r"Goldwind|Ming Yang|Sany Renewable|Landai|Weili Transmission|Haili Wind)"
METALS = r"Aluminum Corporation|Shunbo|Tianshan Aluminum|Tongling|Shenhuo|Zijin|Western Mining)"
COAL = (r"China Coal Energy|Shenhua|Gansu Energy|Panjiang|Henan Dayou|Huaibei|Jizhong|Shaanxi Coal|Hua Yang|Shanxi Coking|Lu'An|ZJMI|"
        r"Yankuang)")
OILGAS = r"China Petroleum & Chemical|Petrochina|Cnooc|Guanghui|Guoxin Energy)"
NUCLEAR = r"Cgn Power|CGN Power|Hangzhou Turbine)"

nipo = Screen()
nipo.fold_title("CHN-SUBSIDIES-BATTERY-EV", LC + BATTERY)
nipo.fold_title("CHN-SUBSIDIES-SOLAR", LC + SOLAR)
nipo.fold_title("CHN-SUBSIDIES-GRID-EQUIPMENT", LC + GRID)
nipo.fold_title("CHN-SUBSIDIES-WIND", LC + WIND)
nipo.fold_title("CHN-SUBSIDIES-METALS", LC + METALS)
nipo.fold_title("CHN-SUBSIDIES-COAL", LC + COAL)
nipo.fold_title("CHN-SUBSIDIES-OIL-GAS", LC + OILGAS)
nipo.fold_title("CHN-SUBSIDIES-NUCLEAR-POWER-EQUIPMENT", LC + NUCLEAR)
nipo.excl_title("Listed-company subsidy to a firm outside these cells (appliances, semiconductors and electronics, PCBs, auto electronics and "
                "parts, steel structures and pipes, shipbuilding, petrochemicals, lubricants, hydraulics, HVAC, mixed utility)",
                r"listed company")
nipo.fold("CHN-SUBSIDIES-SOLAR", [144518])
nipo.fold("CHN-TRADE-REMEDIES", [16490, 16933, 20489, 151848, 18839])
nipo.fold("CHN-CRITICAL-MINERAL-EXPORT-CONTROLS", [138959, 120834, 129576, 144320, 146784, 151777, 117660])
nipo.fold("CHN-NEV-SUPPORT", [156726, 156727, 146235, 146244, 146245, 152229, 152225, 152226, 133303, 129198, 152232, 152233, 136868])
nipo.fold("CHN-RARE-EARTH-CONSOLIDATION", [17343])
nipo.fold("CHN-UPSTREAM-SUPPORT", [152919, 72397, 72401, 72398, 72251, 72250])
nipo.fold("CHN-COAL-SUPPORT", [103638, 103637, 19241])
nipo.fold("CHN-HYDROGEN-SUPPORT", [141145])
nipo.fold("CHN-RECYCLING-VAT-REBATE", [71583, 71581])
nipo.excl_title("Semiconductor, integrated-circuit, AI, robotics, 5G, space or low-altitude programme; not these cells",
                r"[Ss]emiconductor|[Ii]ntegrated [Cc]ircuit|Circuit Industry|chipmaker|Artificial Intelligence|robot|5G|commercial space|"
                r"low-altitude|Micron|Piotech|Cybersecurity|chipmakers")
nipo.excl("Export or import catalogue, licensing list, processing-trade ban or rare-earth export tax from before 2017 (superseded)",
          [72101, 70022, 60432, 60437, 60440, 60441, 59087, 59084, 59083, 16118, 15939, 15740, 16265, 73787, 60371, 60482, 60378, 60377, 60487])
nipo.excl("General tariff plan, consumption tax or waste-import rule; not targeted", [134186, 132259, 151679, 58159, 58170, 58808, 60495, 98570, 60712,
          77754, 56498, 19879, 58649, 13727, 56545, 58651, 58653])
nipo.excl("General or regional industrial fund or aid not specific to these cells", [155108, 156106, 130484, 155797, 129184, 131987, 136118, 135951,
          133668])
nipo.excl("Finance for assets abroad or ship exports (Sinosure); excluded", [148122, 134206])
nipo.excl("Outside these cells or minor (water cannons, EV export licensing, Tesla plates, LNG resale suspension, crude purchase loan)",
          [130016, 149503, 73531, 111327, 148783])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("CHN-NEW-ENERGY-STORAGE", [145496])
nipo.fold("CHN-UPSTREAM-SUPPORT", [56440, 152918])
nipo.fold("CHN-POLICY-BANK-CREDIT", [162390])
nipo.excl("Proposed export-catalogue revision, refined-fuel export suspension, old importer lists or fuel and lignite duties; not support instruments",
          [161344, 15835, 153309, 61969, 61970, 17590, 14495, 19876])
nipo.excl("AI, fisheries, steel, methanol fuel or general regional and industrial aid; not these cells", [145209, 138634, 160241, 131926, 149626, 162357, 162388])
nipo.excl("Finance for assets or ship exports abroad (Sinosure); excluded", [129529])

pams = Screen()
pams.fold("CHN-NEV-PURCHASE-TAX", [8487, 9760, 4159, 7744, 4810, 1920, 5021, 1777])
pams.fold("CHN-DUAL-CREDIT", [6897])
pams.fold("CHN-EV-CHARGING", [10001, 10002, 5024, 7746, 5020])
pams.fold("CHN-NEW-ENERGY-STORAGE", [10937, 6688])
pams.fold("CHN-HYDROGEN-SUPPORT", [11892, 11970, 9175, 12006, 12014, 12103, 10936, 12312, 11953, 12373])
pams.fold("CHN-RE-LAW-PRICING", [1886, 2874, 3235, 3299, 2880, 10062, 6690, 9166, 10875, 3809, 2875, 6691])
pams.fold("CHN-GRID-CONNECTION-RULES", [3346, 3608, 3334, 3343, 3245, 3243, 3611, 3247, 3984])
pams.fold("CHN-NUCLEAR-APPROVALS", [7032])
pams.fold("CHN-COAL-SUPPORT", [6816, 12340])
pams.fold("CHN-BATTERY-RECYCLING", [10133, 10185])
pams.fold("CHN-STRATEGIC-RESERVES", [10191])
pams.excl("Strategy, plan, opinion, white paper, NDC or declaration implemented through instruments recorded elsewhere",
          [7799, 12342, 10860, 11445, 11663, 8480, 6905, 11618, 6145, 6689, 6750, 6752, 6858, 6979, 9799, 6127, 6134, 6147, 8128, 3985, 1154, 3808,
           10139, 4801, 7743, 103, 482])
pams.excl("Old or superseded deployment notice (2008-2018 solar and wind notices, demonstration cities, equipment entry standards, removal of local "
          "content, investment warnings)", [3599, 3601, 3602, 3603, 3604, 3330, 3337, 3341, 3238, 3810, 3980, 2873, 2882, 2632, 2881, 2871, 3598])
pams.excl("Energy-efficiency, emissions, air-quality or labelling standard", [12394, 10863, 10199, 9604, 4465, 4808, 4880, 5533, 4605, 4878, 10870, 78,
          4464, 82, 752, 1341, 427, 1283, 223])
pams.excl("Trade agreement, tariff adjustment or consumption tax", [8571, 9019, 9289, 8542, 8946, 10012])
pams.excl("Coal overcapacity cuts, mining-right fees, appliance vouchers or mineral-law rules", [7771, 8249, 8289, 10048, 5532])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
