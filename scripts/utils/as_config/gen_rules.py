"""config/aus_subsidies/program_rules.csv and tech_rules.csv for the Australian subsidy ledger
(docs/aus-subsidy-ledger-methodology.md). Edit this file, not the CSVs.

Usage: python -I scripts/utils/as_config/gen_rules.py config/aus_subsidies

program_rules: what the programme is (archetype, default cells, force_cells, policy record), first match on GrantConnect
GO ID / programme / agency / recipient / activity. tech_rules: what the award is about (cells, CEEPR scope group), first
match on text (activity + purpose + programme) and recipient. Regexes are Perl, case-insensitive.

Cell conventions follow the US federal spending tracker and the Industrial Policy Strength records:
  rare earths: mining -> Electric Vehicles|Extraction + Wind|Extraction; separation, metal, magnet -> ...|Refining
  (magnets -> ...|Components); battery minerals: mining -> Batteries|Extraction, lithium / nickel / cobalt chemicals
  -> Batteries|Refining; active materials (anode graphite, pCAM / cathode) -> Batteries|Refining; foils, separators,
  electrolyte -> Batteries|Components; cells and packs -> Batteries|Assembly; recycling -> Recovery 0.5 / Refining 0.5;
  aluminium and alumina -> Electric Grid|Refining (conductor metal, as in AUS-ALUMINIUM-SUPPORT).
CEEPR scope (cim_group): battery = electrode active materials, cells, modules, packs, recycling to active material (not
mining or general mineral processing such as lithium hydroxide); ev = vehicle manufacturing; rare_earth = mine to
magnet; wind = nacelles and blades.
"""
import csv, os, sys

d = sys.argv[1]
P, T = [], []

def prog(go="", program="", recipient="", activity="", agency="", archetype="capital_grant", cells="", force="",
         policy="", label="", conf="medium", note=""):
    P.append([go, program, recipient, activity, agency, archetype, cells, force, policy, label, conf, note])

def tech(text="", recipient="", cells="", cim="", policy="", conf="medium", note=""):
    T.append([text, recipient, cells, cim, policy, conf, note])

RE_REF = "Electric Vehicles|Refining:0.5;Wind|Refining:0.5"
RE_EXT = "Electric Vehicles|Extraction:0.5;Wind|Extraction:0.5"
RESEARCH = r"UNIVERSIT|CSIRO|COMMONWEALTH SCIENTIFIC|ANSTO|AUSTRALIAN NUCLEAR SCIENCE|\bCRC\b|COOPERATIVE RESEARCH|INSTITUTE OF TECHNOLOGY"

# ---------------------------------------------------------------- programme rules
# R&D programmes and research recipients first (CEEPR excludes R&D; the ledger keeps it as rd_grant_mission).
prog(program=r"Cooperative Research Centre|CRC[ -]?P|\bCRC\b", archetype="rd_grant_mission", label="Cooperative Research Centres", conf="high")
prog(activity=r"Cooperative Research Centre|^CRC|CRC Projects|CRC-P", archetype="rd_grant_mission", label="Cooperative Research Centres", conf="high")
prog(recipient=RESEARCH, archetype="rd_grant_mission", label="Research institutions", conf="high")
prog(program=r"Research|Science and Technology Diplomacy|Collaboration Fund|Indo-Pacific|Partnership|International Engagement|HyGATE|Incubator|End-of-Life",
     archetype="rd_grant_mission", label="Research grants", conf="medium")
# ARENA programmes (ARENA project list).
prog(program=r"Solar Sunshot", archetype="capital_grant", cells="Solar|Components:0.5;Solar|Assembly:0.5", force="TRUE", policy="AUS-SOLAR-SUNSHOT",
     label="Solar Sunshot (ARENA)", conf="high",
     note="Manufacturing Facility Boost grants count at award; production-incentive contracts would count at payments.")
prog(program=r"Battery Breakthrough", archetype="capital_grant", policy="AUS-BATTERY-BREAKTHROUGH", label="Battery Breakthrough (ARENA)", conf="high")
prog(program=r"Industrial Energy Transformation Studies|National Industrial Transformation", archetype="demonstration_funding", cells="Industrial decarbonisation|All",
     label="ARENA industrial transformation", conf="medium")
prog(program=r"Sustainable Aviation Fuel", archetype="demonstration_funding", cells="Bioenergy and fuels|All", force="TRUE", label="SAF Funding Initiative", conf="high")
prog(program=r"Advancing Renewables|Emerging Renewables|Large.scale Solar", archetype="demonstration_funding", policy="AUS-ARENA-RDD",
     label="ARENA Advancing Renewables Program", conf="medium", note="Demonstrations, pilots and first-of-a-kind deployments.")
prog(program=r"Entrepreneurs.? Programme|Accelerating Commercialisation|Industry Growth Program|Innovation Connections|Growth Grant|Business Research",
     archetype="demonstration_funding", label="Business innovation grants", conf="medium",
     note="Commercialisation of firm technologies; pilot plants count in CEEPR only when meant for commercial products, so cim_group is kept but these are small.")
# Manufacturing and critical minerals.
prog(program=r"Critical Minerals Development|Critical Minerals Accelerator", archetype="capital_grant", policy="AUS-CRITICAL-MINERALS-GRANTS",
     label="Critical Minerals Development Program / Accelerator Initiative", conf="high")
prog(program=r"Modern Manufacturing|Supply Chain Resilience|Manufacturing Modernisation|Advanced Manufacturing", archetype="capital_grant",
     label="Modern Manufacturing Initiative and other manufacturing grants", conf="high",
     note="Policy record set by the technology rule (critical minerals grants map to AUS-CRITICAL-MINERALS-GRANTS there).")
prog(program=r"Powering Australia|Industry Growth Centre", archetype="supplier_development_cluster", label="Powering Australia Industry Growth Centre", conf="medium")
prog(activity=r"workforce|skills|training", archetype="workforce_skills", label="Workforce and skills", conf="medium")
# Energy programmes.
prog(agency=r"Australian Renewable Energy Agency", archetype="capital_grant", label="ARENA", conf="medium",
     note="ARENA awards published on GrantConnect (2025 onward); the ARENA project list adds earlier ones.")
prog(program=r"Hydrogen Hub|Regional Hydrogen|Clean Hydrogen Industrial Hub", archetype="enabling_infrastructure", cells="Green Hydrogen|Deployment",
     force="TRUE", label="Regional Hydrogen Hubs", conf="high")
prog(activity=r"Hydrogen Hub|H2 Hub", archetype="enabling_infrastructure", cells="Green Hydrogen|Deployment", force="TRUE", label="Regional Hydrogen Hubs", conf="high")
prog(program=r"Powering the Regions|Safeguard Transformation|Critical Inputs to Clean Energy", archetype="capital_grant", cells="Industrial decarbonisation|All",
     policy="AUS-POWERING-THE-REGIONS", label="Powering the Regions Fund", conf="high",
     note="Default industrial decarbonisation; technology rules pick out coal-mine methane, alumina and battery minerals.")
prog(program=r"Carbon Capture|CCUS|Carbon Capture Technologies", archetype="demonstration_funding", cells="Industrial decarbonisation|All",
     label="Carbon capture programmes", conf="high")
prog(program=r"Community Energy Upgrade", archetype="capital_grant", cells="Buildings efficiency|Deployment:0.5;Solar|Deployment:0.3;Batteries|Deployment:0.2",
     force="TRUE", label="Community Energy Upgrades Fund", conf="medium")
prog(program=r"Community Batter", archetype="capital_grant", cells="Batteries|Deployment", force="TRUE", policy="AUS-COMMUNITY-ENERGY",
     label="Community Batteries for Household Solar", conf="high")
prog(program=r"Energy Efficiency", archetype="capital_grant", cells="Buildings efficiency|Deployment", force="TRUE", label="Energy Efficiency Grants", conf="medium")
prog(program=r"Microgrid|Remote Communities Reliability|Regional and Remote", archetype="capital_grant",
     cells="Solar|Deployment:0.4;Batteries|Deployment:0.3;Electric Grid|Deployment:0.3", force="TRUE", label="Regional microgrids", conf="medium")
prog(program=r"Accelerated Connections|Transmission|Rewiring", archetype="enabling_infrastructure", cells="Electric Grid|Deployment", force="TRUE",
     policy="AUS-REWIRING-THE-NATION", label="Grid connection and transmission", conf="medium")
prog(program=r"Driving the Nation|Electric Vehicle Charging|Future Fuels Fund", archetype="capital_grant", cells="Electric Vehicles|Deployment",
     policy="AUS-DRIVING-THE-NATION", label="Driving the Nation", conf="medium")
prog(program=r"Supporting Reliable Energy Infrastructure|Underwriting New Generation", archetype="demonstration_funding", label="Supporting Reliable Energy Infrastructure", conf="medium")
# Fossil fuels.
prog(activity=r"Refinery Production Payment", archetype="production_incentive", cells="Oil|Refining", force="TRUE", policy="AUS-REFINERY-PRODUCTION-PAYMENT",
     label="Temporary Refinery Production Payment", conf="high")
prog(program=r"Diesel Storage", archetype="strategic_stockpile", cells="Oil|Deployment", force="TRUE", policy="AUS-FUEL-SECURITY-FACILITY",
     label="Boosting Australia's Diesel Storage", conf="high")
prog(activity=r"Diesel Storage|Fuel Storage|Import Terminal", archetype="strategic_stockpile", cells="Oil|Deployment", force="TRUE", policy="AUS-FUEL-SECURITY-FACILITY",
     label="Boosting Australia's Diesel Storage", conf="high")
prog(go=r"^GO4572$", archetype="strategic_stockpile", cells="Oil|Deployment", force="TRUE", policy="AUS-FUEL-SECURITY-FACILITY", label="Boosting Australia's Diesel Storage", conf="high")
prog(program=r"Refinery Upgrade|Fuel Security|Future Fuels and|Refinery", archetype="capital_grant", cells="Oil|Refining", force="TRUE",
     policy="AUS-REFINERY-PRODUCTION-PAYMENT", label="Fuel security: refinery upgrades and payments", conf="high")
# Transport infrastructure (rail, roads, airports) is out of scope even when the award text mentions emissions or steel.
prog(recipient=r"AUSTRALIAN RAIL TRACK|INLAND RAIL", archetype="out_of_scope", cells="Out of scope|All", force="TRUE", label="Transport infrastructure", conf="high")
prog(program=r"Inland Rail|Rail Freight|Roads? (of|to|Safety)|Highway|Airport|Aerodrome|Aviation|Bridges Renewal|Freight", archetype="out_of_scope", cells="Out of scope|All",
     force="TRUE", label="Transport infrastructure", conf="medium")
prog(program=r"Beetaloo|Cooperative Drilling", archetype="capital_grant", cells="Gas|Extraction", force="TRUE", policy="AUS-GAS-SUPPLY-INTERVENTIONS",
     label="Beetaloo Cooperative Drilling Program", conf="high")
prog(program=r"Onshore Gas|Gas Acceleration|New Onshore Gas Supply", archetype="capital_grant", cells="Gas|Extraction", force="TRUE",
     policy="AUS-GAS-SUPPLY-INTERVENTIONS", label="Gas Acceleration Program", conf="high")
prog(program=r"Gas Industry Social|GISERA", archetype="rd_grant_mission", cells="Gas|Extraction", force="TRUE", label="GISERA", conf="high")
# Grant opportunities identified from their awards (GO IDs; used where the award has no detail page yet).
prog(go=r"^GO(6310|6380)$", archetype="capital_grant", cells="Industrial decarbonisation|All", policy="AUS-POWERING-THE-REGIONS", label="Powering the Regions Fund", conf="high")
prog(go=r"^GO(6539|7511)$", archetype="capital_grant", cells="Buildings efficiency|Deployment:0.5;Solar|Deployment:0.3;Batteries|Deployment:0.2", force="TRUE",
     label="Community Energy Upgrades Fund", conf="medium")
prog(go=r"^GO4630$", archetype="capital_grant", cells="Gas|Extraction", force="TRUE", policy="AUS-GAS-SUPPLY-INTERVENTIONS", label="Beetaloo Cooperative Drilling Program", conf="high")
prog(go=r"^GO7582$", archetype="enabling_infrastructure", cells="Electric Grid|Deployment", force="TRUE", label="Accelerated Connections Fund", conf="high")
prog(go=r"^GO(4869|6793)$", archetype="capital_grant", cells="Oil|Refining", force="TRUE", policy="AUS-REFINERY-PRODUCTION-PAYMENT", label="Fuel security: refinery upgrades", conf="high")
prog(go=r"^GO4572$", archetype="strategic_stockpile", cells="Oil|Deployment", force="TRUE", policy="AUS-FUEL-SECURITY-FACILITY", label="Boosting Australia's Diesel Storage", conf="high")
prog(go=r"^GO(4810|4804|5967)$", archetype="enabling_infrastructure", cells="Green Hydrogen|Deployment", force="TRUE", label="Regional Hydrogen Hubs", conf="high")
prog(go=r"^GO(4483|2936|4950)$", archetype="capital_grant", cells="Solar|Deployment:0.4;Batteries|Deployment:0.3;Electric Grid|Deployment:0.3", force="TRUE",
     label="Regional microgrids", conf="medium")
prog(go=r"^GO5882$", archetype="capital_grant", cells="Batteries|Deployment", force="TRUE", policy="AUS-COMMUNITY-ENERGY", label="Community Batteries for Household Solar", conf="high")
prog(go=r"^GO6643$", archetype="capital_grant", cells="Buildings efficiency|Deployment", force="TRUE", label="Energy Efficiency Grants", conf="medium")
prog(go=r"^GO(4579|6343)$", archetype="demonstration_funding", cells="Industrial decarbonisation|All", label="Carbon capture programmes", conf="medium")
prog(go=r"^GO(6048|6047|3141|6502|4504|4946|7232|6854|6357|6437|7520|7781|6210|6080)$", archetype="out_of_scope", cells="Out of scope|All", force="TRUE",
     label="Community and regional infrastructure", conf="medium", note="Building Better Regions, Growing Regions and similar: energy equipment is incidental.")
# Programmes where energy equipment is incidental to community or regional infrastructure.
prog(program=r"Building Better Regions|Growing Regions|Community Development|Priority Community Infrastructure|Stronger Communities|"
     r"Local Roads|Regional Airports|Remote Airstrip|Aerodrome|Black Summer|Bushfire|Disaster|Tourism|Sport|Safer Communities|Heritage|"
     r"Murray.Darling|Natural Heritage|Reef|Environment Restoration|Urban Rivers|Landcare|Regional Development|Drought|Recovery",
     archetype="out_of_scope", cells="Out of scope|All", force="TRUE", label="Community and regional infrastructure", conf="medium",
     note="Solar panels or electrification inside a community facility upgrade are not targeted energy support.")

# ---------------------------------------------------------------- technology rules
# Exclusions that keyword rules would otherwise catch.
tech(text=r"Battery Point|Magnetic Island|geomagnetic|magnetic (through|survey|resonance)|X.ray|bio.?active", cells="Out of scope|All", conf="high",
     note="Place names and non-energy uses of battery / magnet / cathode words.")
tech(text=r"(detect|sensing|sensor|survey|mapping|exploration|prospectiv).{0,60}(rare.?earth|critical mineral|mineral)", cells="Critical minerals (other)|Extraction",
     conf="medium", note="Exploration and sensing technology, not production.")
# Rare earths (CEEPR group rare_earth).
tech(text=r"permanent magnet|NdFeB|rare.?earth magnet|magnet (manufactur|production|plant|metal|alloy)", cells="Electric Vehicles|Components:0.5;Wind|Components:0.5",
     cim="rare_earth", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="high")
tech(text=r"rare.?earth|(?-i:\bREEs?\b|\bNdPr\b)|heavy rare|ionic clay", cells=RE_REF, cim="rare_earth", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="high",
     note="Separation, refining and pilot plants; mining-only projects are rare (most Australian grants fund processing).")
tech(recipient=r"ARAFURA (RARE|NOLANS|RESOURCES)|LYNAS|NORTHERN MINERALS|AUSTRALIAN STRATEGIC MATERIALS|ILUKA|VHM LIMITED|HASTINGS TECHNOLOGY|AUSTRALIAN RARE EARTHS",
     cells=RE_REF, cim="rare_earth", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="high")
# Named non-battery critical minerals before the EV rules (project text often says "for electric vehicles").
tech(text=r"tungsten|tantalum|antimony|gallium|germanium|scandium|niobium|magnesium", cells="Critical minerals (other)|Refining",
     policy="AUS-CRITICAL-MINERALS-GRANTS", conf="medium")
# Electric vehicles before batteries (battery-electric vehicles are vehicles); chargers are deployment.
tech(text=r"charg(ing|er)|EV infrastructure|electric highway", cells="Electric Vehicles|Deployment", policy="AUS-DRIVING-THE-NATION", conf="medium")
tech(text=r"(electric|hydrogen|zero.emission).{0,40}(aircraft|aviation|eVTOL|vessel|ferry|boat|maritime)|eVTOL", cells="Transport (non-EV)|All", conf="medium",
     note="Electric and hydrogen aircraft and vessels: outside the EV cells.")
tech(text=r"(manufactur|production line|assembl|build|commerciali[sz]).{0,60}(battery.electric|electric|zero.emission).{0,40}(vehicle|truck|bus|loader|locomotive|trailer|mining equipment|hoist)|"
          r"(battery.electric|electric|zero.emission).{0,40}(vehicle|truck|bus|loader|locomotive|trailer|mining equipment|hoist).{0,40}(manufactur|production|assembl)",
     cells="Electric Vehicles|Assembly", cim="ev", conf="medium", note="Electric vehicle manufacturing, including heavy mining vehicles.")
tech(text=r"(battery.electric|electric|zero.emission).{0,40}(vehicle|truck|bus|fleet|loader|locomotive|trailer|underground)|e.?trailer",
     cells="Electric Vehicles|Deployment", conf="medium", note="Fleet trials and deployment of electric vehicles.")
tech(text=r"electric vehicle.{0,40}(market|wheel|component)|EV component", cells="Electric Vehicles|Components", conf="low",
     note="Components (wheels, parts): outside CEEPR's vehicle-assembly scope.")
# Solar recycling, then manufacturing, before battery cells ("solar cell manufacture").
tech(text=r"(solar|PV).{0,30}(recycl|reuse|recovery|waste)|(recycl|recovery).{0,30}(solar|PV)", cells="Solar|Recovery", conf="high")
tech(text=r"polysilicon|silicon metal|high purity quartz|quartz sand", cells="Solar|Refining", conf="medium")
tech(text=r"solar.{0,30}(foundry|manufactur|panel manufactur|module|cells?\b|wafer|ingot|array manufactur)|perovskite|printed solar|photovoltaic manufactur|silicon solar",
     cells="Solar|Components:0.5;Solar|Assembly:0.5", policy="AUS-SOLAR-SUNSHOT", conf="medium")
# Batteries (CEEPR group battery for lithium-ion active materials, cells, packs, recycling).
tech(text=r"recycl.{0,40}(batter|lithium|li-ion)|(batter|lithium|li-ion).{0,40}recycl|metal recovery for li", cells="Batteries|Recovery:0.5;Batteries|Refining:0.5",
     cim="battery", conf="high")
tech(text=r"pCAM|cathode.?pre.?cursor|(cathode|anode).{0,60}(batter|lithium|li-ion|material)|(batter|lithium|li-ion).{0,60}(cathode|anode)|spherical graphite|"
     r"battery.?(ready|grade)?.?graphite|graphite.{0,40}(batter|anode)|(electrode|cathode|anode|battery) active material|nano.?graphitic",
     cells="Batteries|Refining", cim="battery", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="high")
tech(text=r"vanadium.{0,60}(batter|electrolyte|redox|flow)|(batter|electrolyte).{0,40}vanadium", cells="Batteries|Refining:0.6;Batteries|Assembly:0.4",
     cim="battery_flow", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="medium",
     note="Vanadium electrolyte and flow batteries (Australian Vanadium, VECCO, CMG): reported apart from CEEPR's lithium-ion battery scope.")
tech(text=r"lithium foil|separator|battery electrolyte", cells="Batteries|Components", cim="battery", conf="medium")
tech(text=r"(li-ion|lithium.ion|lithium.sulph?fur|\bLi-S\b|sodium.ion|battery cells?|battery packs?|battery modules?).{0,60}(manufactur|production|assembl)|battery manufactur|battery cell manufactur",
     cells="Batteries|Assembly", cim="battery", policy="AUS-BATTERY-BREAKTHROUGH", conf="medium")
tech(text=r"lithium|spodumene|nickel|cobalt|manganese|vanadium|graphite|battery minerals|battery material",
     cells="Batteries|Refining", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="medium",
     note="Battery-mineral chemicals (lithium hydroxide, nickel and cobalt sulphate, HPMSM): general mineral processing, outside CEEPR's battery scope.")
# Solar thermal, wind, hydrogen, pumped hydro (before the generic storage rule).
tech(text=r"Pumped Hydro|pumped storage", cells="Hydropower|Deployment", conf="high")
tech(text=r"concentrated solar|\bCSP\b|solar thermal", cells="Solar|Deployment", conf="high")
tech(text=r"wind turbine blade.{0,20}recycl|recycl.{0,30}wind", cells="Wind|Recovery", conf="high")
tech(text=r"offshore wind|wind turbine|wind farm|wind energy|wind power", cells="Wind|Deployment", conf="medium")
tech(text=r"electroly[sz]er", cells="Green Hydrogen|Assembly", conf="high", note="Electrolyser manufacturing (Fortescue Gladstone, Hysata, Endua).")
tech(text=r"hydrogen|ammonia|\bH2\b|methanol", cells="Green Hydrogen|Deployment", conf="medium")
tech(text=r"batter(y|ies)|energy storage|\bBESS\b|compressed air", cells="Batteries|Deployment", conf="low", note="Storage deployment (batteries, compressed air).")
tech(text=r"vehicle.to.grid|\bV2G\b|bidirectional", cells="Electric Vehicles|Deployment", conf="medium")
tech(recipient=r"PILBARA MINERALS|LIONTOWN|CORE LITHIUM|ALBEMARLE|TIANQI|COVALENT|QUEENSLAND PACIFIC METALS|IGO LIMITED|MINERAL RESOURCES", cells="Batteries|Refining",
     policy="AUS-CRITICAL-MINERALS-GRANTS", conf="medium", note="Battery-mineral producers; general mineral processing unless a cathode / anode rule matched first.")
tech(recipient=r"ALLEGRO ENERGY|GELION|ENERGY RENAISSANCE|REDFLOW|ESI ASIA", cells="Batteries|Assembly", cim="battery", conf="medium", note="Australian battery makers.")
tech(recipient=r"WILSON TRANSFORMER", cells="Electric Grid|Assembly", conf="high")
tech(recipient=r"ELEXSYS", cells="Electric Grid|Assembly", conf="low")
# Grid and other minerals.
tech(text=r"transformer|switchgear|transmission tower|cable manufactur", cells="Electric Grid|Assembly", conf="medium")
tech(recipient=r"CUSTRING|COPPERSTRING", cells="Electric Grid|Deployment", conf="high", note="CopperString 2.0 transmission line.")
tech(text=r"microgrid|mini.?grid|transmission|grid connection|interconnect", cells="Electric Grid|Deployment", conf="medium")
tech(text=r"\bzinc\b|lead smelt|nyrstar", cells="Critical minerals (other)|Refining", conf="low", note="Zinc and lead smelters (Nyrstar: also antimony and germanium).")
tech(recipient=r"^5B$|5B AUSTRALIA", cells="Solar|Assembly", policy="AUS-SOLAR-SUNSHOT", conf="high", note="5B prefabricated solar arrays.")
tech(text=r"alumina|aluminium|smelter|bauxite|\bQAL\b", recipient=r"", cells="Electric Grid|Refining", policy="AUS-ALUMINIUM-SUPPORT", conf="medium")
tech(recipient=r"ALCOA|BOYNE SMELTERS|TOMAGO|BELL BAY ALUMINIUM|QUEENSLAND ALUMINA", cells="Electric Grid|Refining", policy="AUS-ALUMINIUM-SUPPORT", conf="high")
tech(text=r"high purity alumina|\bHPA\b", cells="Batteries|Components:0.3;Critical minerals (other)|Refining:0.7", policy="AUS-CRITICAL-MINERALS-GRANTS", conf="low",
     note="HPA goes to LED substrates and battery separator coatings.")
tech(text=r"copper", cells="Electric Grid|Refining:0.5;Electric Grid|Extraction:0.5", conf="low")
tech(text=r"tungsten|tantalum|antimony|gallium|germanium|scandium|niobium|magnesium|critical mineral", cells="Critical minerals (other)|Refining",
     policy="AUS-CRITICAL-MINERALS-GRANTS", conf="medium")
tech(text=r"zinc|lead smelt|nyrstar", recipient=r"", cells="Critical minerals (other)|Refining", conf="low")
# Fossil fuels and industry.
tech(text=r"ventilation air methane|coal mine methane|\bcoal\b", cells="Coal|Extraction", policy="AUS-POWERING-THE-REGIONS", conf="medium")
tech(text=r"\bLNG\b|natural gas|gas (field|supply|processing|project|pipeline)|\bgas\b", cells="Gas|Extraction", conf="low")
tech(text=r"refinery|gasoline|diesel|jet fuel|desulfuri", cells="Oil|Refining", conf="medium")
tech(text=r"sustainable aviation fuel|\bSAF\b|biofuel|biomass|bioenergy|energy from waste|biogas|renewable diesel", cells="Bioenergy and fuels|All", conf="medium")
tech(text=r"cement|lime|clinker|steel|fertili[sz]er|nitric acid|glass furnace|paper mill|carbon capture|\bCCU\b|\bCCS\b|decarboni[sz]|emissions? reduction",
     cells="Industrial decarbonisation|All", conf="low")
tech(text=r"energy efficien|electrification|heat pump", cells="Buildings efficiency|Deployment", conf="low")
# ARENA technology labels (in the purpose field) as fallbacks.
tech(text=r"Distributed energy resources|Demand response|System security|virtual power plant|\bVPP\b|grid integration", cells="Electric Grid|Deployment", conf="medium")
tech(text=r"Hydropower|Pumped Hydro", cells="Hydropower|Deployment", conf="high")
tech(text=r"Geothermal", cells="Geothermal|Deployment", conf="high")
tech(text=r"Renewables for industry", cells="Industrial decarbonisation|All", conf="medium")
tech(text=r"Renewables in buildings", cells="Buildings efficiency|Deployment", conf="medium")
tech(text=r"Electric vehicles", cells="Electric Vehicles|Deployment", conf="medium")
tech(text=r"Ocean energy|Off grid|Hybrid technologies", cells="Cross-cutting energy|All", conf="low")
tech(text=r"solar|photovolt|\bPV\b|renewable", cells="Solar|Deployment", conf="low")

with open(os.path.join(d, "program_rules.csv"), "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["priority", "go_id_regex", "program_regex", "recipient_regex", "activity_regex", "agency_regex", "archetype", "cells", "force_cells",
                "policy_id", "program_label", "confidence", "note"])
    for i, r in enumerate(P, 1): w.writerow([i] + r)
with open(os.path.join(d, "tech_rules.csv"), "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["priority", "text_regex", "recipient_regex", "cells", "cim_group", "policy_id", "confidence", "note"])
    for i, r in enumerate(T, 1): w.writerow([i] + r)
print(len(P), "programme rules;", len(T), "technology rules")
